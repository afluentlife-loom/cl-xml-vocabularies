// quic/test/interop/client.swift — the Mac's own QUIC (Network.framework)
// connecting to a selvedge-quic server: the second implementation Q3's
// handshake is held against.
//
//   swiftc -O client.swift -o client && ./client 127.0.0.1 4433 [echo TEXT]
//
// It offers ALPN "selvedge", accepts the server's self-signed certificate
// (the womb has no CA), and prints each state the connection reaches. It
// exits 0 once the connection is ready (the handshake complete), 1 if it
// fails, 2 on a timeout.

import Foundation
import Network

let host = CommandLine.arguments.count > 1 ? CommandLine.arguments[1] : "127.0.0.1"
let port = CommandLine.arguments.count > 2 ? UInt16(CommandLine.arguments[2])! : 4433

// With a third argument, ECHO TEXT: once ready, send TEXT on the
// connection's stream and end it, read until the server ends it, and exit 0
// only if what came back is TEXT (printed as "ECHO ...").
// ECHO-BYTES N does the same with N octets made here (octet i is i*31 mod
// 251), too many for an argument, and prints "ECHOED N OK" when every one
// came back.
let echoText = CommandLine.arguments.count > 4 && CommandLine.arguments[3] == "echo"
    ? CommandLine.arguments[4] : nil
let echoBytes = CommandLine.arguments.count > 4 && CommandLine.arguments[3] == "echo-bytes"
    ? Int(CommandLine.arguments[4]) : nil

// DATAGRAM TEXT makes the connection a datagram flow (RFC 9221): TEXT is
// sent as one datagram, and the first datagram back is printed as
// "DATAGRAM ...", exit 0 if it is TEXT.
let datagramText = CommandLine.arguments.count > 4 && CommandLine.arguments[3] == "datagram"
    ? CommandLine.arguments[4] : nil

// KEEP SECONDS: once ready, write on the connection's stream every quarter
// second for SECONDS, then print "KEPT" and exit 0; if the connection fails
// first (a stateless reset from a restarted server, RFC 9000 §10.3), print
// "FAILED ... after T s", T since it was ready, and exit 1.
let keepSeconds = CommandLine.arguments.count > 4 && CommandLine.arguments[3] == "keep"
    ? Double(CommandLine.arguments[4]) : nil
var readyAt: Date?

// SELVEDGE SECONDS MESSAGE...: speak selvedge-remote's protocol over the
// connection's stream: each MESSAGE (a JSON object) sent, its UTF-8 length
// first as a QUIC variable-length integer; each message that comes back
// printed as "MESSAGE ..." for SECONDS, then exit 0.
let selvedgeMessages: (Double, [String])? = CommandLine.arguments.count > 4 && CommandLine.arguments[3] == "selvedge"
    ? (Double(CommandLine.arguments[4]) ?? 2, Array(CommandLine.arguments.dropFirst(5))) : nil

func varint(_ n: Int) -> Data {
    switch n {
    case ..<64: return Data([UInt8(n)])
    case ..<16384: return Data([UInt8(0x40 | (n >> 8)), UInt8(n & 0xff)])
    case ..<(1 << 30): return Data([UInt8(0x80 | (n >> 24)), UInt8((n >> 16) & 0xff), UInt8((n >> 8) & 0xff), UInt8(n & 0xff)])
    default:
        // spelt out: Swift 6.2's type checker gives up on this as one expression
        var octets = [UInt8](repeating: 0, count: 8)
        for i in 0..<8 {
            let shift: Int = 8 * (7 - i)
            octets[i] = UInt8((n >> shift) & 0xff)
        }
        octets[0] |= 0xc0
        return Data(octets)
    }
}

func speakSelvedge(seconds: Double, messages: [String]) {
    for message in messages {
        let octets = message.data(using: .utf8)!
        connection.send(content: varint(octets.count) + octets, isComplete: false, completion: .contentProcessed { error in
            if let error { print("SEND FAILED \(error)"); exit(1) }
        })
    }
    readSelvedge()
    DispatchQueue.main.asyncAfter(deadline: .now() + seconds) {
        connection.cancel()
        DispatchQueue.main.asyncAfter(deadline: .now() + 0.3) { exit(0) }
    }
}

func readSelvedge() {
    connection.receive(minimumIncompleteLength: 1, maximumLength: 1 << 20) { data, _, isComplete, error in
        if let data { received.append(data) }
        while let first = received.first {
            let lengthOctets = 1 << Int(first >> 6)
            guard received.count >= lengthOctets else { break }
            var length = Int(first & 0x3f)
            for i in 1..<lengthOctets { length = (length << 8) | Int(received[received.startIndex + i]) }
            guard received.count >= lengthOctets + length else { break }
            let body = received.subdata(in: (received.startIndex + lengthOctets)..<(received.startIndex + lengthOctets + length))
            print("MESSAGE \(String(decoding: body, as: UTF8.self))")
            fflush(stdout)
            received = Data(received.dropFirst(lengthOctets + length))
        }
        if error == nil && !isComplete { readSelvedge() }
    }
}

let quic = NWProtocolQUIC.Options(alpn: ["selvedge"])
if datagramText != nil {
    quic.isDatagram = true
    quic.maxDatagramFrameSize = 65535
}
// The womb's test servers present a self-signed certificate, so any is
// accepted; with SELVEDGE_QUIC_VERIFY set, the server's certificate is
// checked as the system checks any server's.
if ProcessInfo.processInfo.environment["SELVEDGE_QUIC_VERIFY"] == nil {
    sec_protocol_options_set_verify_block(quic.securityProtocolOptions, { _, _, complete in
        complete(true)
    }, DispatchQueue.main)
}

let connection = NWConnection(host: NWEndpoint.Host(host), port: NWEndpoint.Port(rawValue: port)!,
                              using: NWParameters(quic: quic))
connection.stateUpdateHandler = { state in
    print("state: \(state)")
    switch state {
    case .ready:
        print("READY")
        readyAt = Date()
        if let seconds = keepSeconds {
            keep(until: Date().addingTimeInterval(seconds))
        } else if let text = echoText {
            echo(text)
        } else if let count = echoBytes {
            echoOctets(count)
        } else if let (seconds, messages) = selvedgeMessages {
            speakSelvedge(seconds: seconds, messages: messages)
        } else if let text = datagramText {
            connection.send(content: text.data(using: .utf8), completion: .contentProcessed { error in
                if let error { print("SEND FAILED \(error)"); exit(1) }
            })
            connection.receiveMessage { data, _, _, error in
                if let error { print("RECEIVE FAILED \(error)"); exit(1) }
                let back = data.map { String(decoding: $0, as: UTF8.self) } ?? ""
                print("DATAGRAM \(back)")
                connection.cancel()
                DispatchQueue.main.asyncAfter(deadline: .now() + 0.5) { exit(back == text ? 0 : 1) }
            }
        } else {
            connection.cancel()
            DispatchQueue.main.asyncAfter(deadline: .now() + 0.5) { exit(0) }
        }
    case .failed(let error):
        let after = readyAt.map { String(format: " after %.2f s", Date().timeIntervalSince($0)) } ?? ""
        print("FAILED \(error)\(after)")
        exit(1)
    default:
        break
    }
}
var received = Data()

func keep(until end: Date) {
    guard Date() < end else { print("KEPT"); connection.cancel(); exit(0) }
    connection.send(content: "tick".data(using: .utf8), isComplete: false, completion: .contentProcessed { _ in })
    DispatchQueue.main.asyncAfter(deadline: .now() + 0.25) { keep(until: end) }
}

func echo(_ text: String) {
    connection.send(content: text.data(using: .utf8), contentContext: .finalMessage, isComplete: true,
                    completion: .contentProcessed { error in
        if let error { print("SEND FAILED \(error)"); exit(1) }
    })
    receive(text)
}

func receive(_ text: String) {
    connection.receive(minimumIncompleteLength: 1, maximumLength: 65536) { data, _, isComplete, error in
        if let data { received.append(data) }
        if let error { print("RECEIVE FAILED \(error)"); exit(1) }
        if isComplete {
            let back = String(decoding: received, as: UTF8.self)
            print("ECHO \(back)")
            connection.cancel()
            DispatchQueue.main.asyncAfter(deadline: .now() + 0.5) { exit(back == text ? 0 : 1) }
        } else {
            receive(text)
        }
    }
}

func echoOctets(_ count: Int) {
    let octets = Data((0..<count).map { UInt8(($0 * 31) % 251) })
    connection.send(content: octets, contentContext: .finalMessage, isComplete: true,
                    completion: .contentProcessed { error in
        if let error { print("SEND FAILED \(error)"); exit(1) }
    })
    receiveOctets(octets)
}

func receiveOctets(_ octets: Data) {
    connection.receive(minimumIncompleteLength: 1, maximumLength: 1 << 20) { data, _, isComplete, error in
        if let data { received.append(data) }
        if let error { print("RECEIVE FAILED \(error)"); exit(1) }
        if isComplete {
            print(received == octets ? "ECHOED \(octets.count) OK" : "ECHOED \(received.count) of \(octets.count), DIFFERENT")
            connection.cancel()
            DispatchQueue.main.asyncAfter(deadline: .now() + 0.5) { exit(received == octets ? 0 : 1) }
        } else {
            receiveOctets(octets)
        }
    }
}

connection.start(queue: .main)
DispatchQueue.main.asyncAfter(deadline: .now() + max(10, (keepSeconds ?? 0) + 5)) {
    print("TIMEOUT")
    exit(2)
}
dispatchMain()
