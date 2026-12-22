// http2/test/interop/client.swift — the Mac's own HTTP/2 (URLSession)
// against a selvedge-http2 server over TLS: the second implementation H4
// is held against, beside curl.
//
//   swiftc -O client.swift -o client && ./client https://127.0.0.1:8443
//
// It accepts the server's self-signed certificate (the womb has no CA),
// then: a GET of /hello; a POST of 300,000 octets to /up; a GET of /big;
// and ten GETs at once. For each it prints a line: the method, path,
// status, the protocol URLSession's metrics name ("h2"), and the body's
// length (for /hello and /up, the body itself). It exits 0 when all came
// back, 1 on a failure, 2 on a timeout.

import Foundation

let base = CommandLine.arguments.count > 1 ? CommandLine.arguments[1] : "https://127.0.0.1:8443"

final class Trusting: NSObject, URLSessionTaskDelegate {
    var protocols: [Int: String] = [:]
    let lock = NSLock()

    func urlSession(_ session: URLSession, didReceive challenge: URLAuthenticationChallenge,
                    completionHandler: @escaping (URLSession.AuthChallengeDisposition, URLCredential?) -> Void) {
        if let trust = challenge.protectionSpace.serverTrust {
            completionHandler(.useCredential, URLCredential(trust: trust))
        } else {
            completionHandler(.performDefaultHandling, nil)
        }
    }

    func urlSession(_ session: URLSession, task: URLSessionTask, didFinishCollecting metrics: URLSessionTaskMetrics) {
        lock.lock()
        protocols[task.taskIdentifier] = metrics.transactionMetrics.last?.networkProtocolName ?? "?"
        lock.unlock()
    }
}

let delegate = Trusting()
let session = URLSession(configuration: .ephemeral, delegate: delegate, delegateQueue: nil)
var failed = false
let group = DispatchGroup()
let printLock = NSLock()

func fetch(_ method: String, _ path: String, body: Data? = nil, show: Bool = false) {
    var request = URLRequest(url: URL(string: base + path)!)
    request.httpMethod = method
    request.httpBody = body
    group.enter()
    var task: URLSessionDataTask!
    task = session.dataTask(with: request) { data, response, error in
        // the metrics come just after; give them a moment
        Thread.sleep(forTimeInterval: 0.05)
        printLock.lock()
        if let error = error {
            print("\(method) \(path) FAILED \(error.localizedDescription)")
            failed = true
        } else {
            let status = (response as? HTTPURLResponse)?.statusCode ?? 0
            delegate.lock.lock()
            let proto = delegate.protocols[task.taskIdentifier] ?? "?"
            delegate.lock.unlock()
            let text = show ? String(decoding: data ?? Data(), as: UTF8.self) : "\(data?.count ?? 0)"
            print("\(method) \(path) \(status) \(proto) \(text)")
            if status != 200 { failed = true }
        }
        printLock.unlock()
        group.leave()
    }
    task.resume()
}

fetch("GET", "/hello", show: true)
_ = group.wait(timeout: .now() + 10)
fetch("POST", "/up", body: Data(repeating: 3, count: 300_000), show: true)
_ = group.wait(timeout: .now() + 10)
fetch("GET", "/big")
_ = group.wait(timeout: .now() + 10)
for i in 0..<10 { fetch("GET", "/many/\(i)") }
if group.wait(timeout: .now() + 20) == .timedOut {
    print("TIMEOUT")
    exit(2)
}
exit(failed ? 1 : 0)
