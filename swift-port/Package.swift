// swift-tools-version: 5.9
//
// XPath — Swift port of cl-xml-vocabularies/eval.
//
// This is an exploratory port. The CL implementation (in the parent
// directory) is the reference; the Swift port mirrors its IR shape
// and evaluator structure so we can measure how much carries over
// directly vs requires Swift-idiomatic rewriting.

import PackageDescription

let package = Package(
    name: "XPath",
    products: [
        .library(name: "XPath", targets: ["XPath"]),
    ],
    targets: [
        .target(name: "XPath", path: "Sources/XPath"),
        .testTarget(name: "XPathTests",
                    dependencies: ["XPath"],
                    path: "Tests/XPathTests"),
    ]
)
