import Foundation

protocol Shaped {
    func area() -> Double
}

struct Counter {
    var count = 0
    let name: String

    init(name: String) { self.name = name }

    func bump() { count += 1 }
    func bump(by n: Int) { count += n }
    func describe() -> Int { count }
    func describe() -> String { "\(count)" }

    struct Inner {
        var depth = 0
        func bump() { depth += 1 }
    }

    enum Mode {
        case fast
        case slow(factor: Int)
    }

    subscript(i: Int) -> Int { count + i }
}

extension Counter {
    func reset() { count = 0 }
}

extension Counter: Shaped {
    func area() -> Double { Double(count) }
}

extension Counter.Inner {
    func reset() { depth = 0 }
}

func describe() -> String { "free" }

var topLevel = 1

infix operator <~> : AdditionPrecedence

func outer() {
    let helper = 1
    do { let helper = 2; _ = helper }
    _ = helper
}
