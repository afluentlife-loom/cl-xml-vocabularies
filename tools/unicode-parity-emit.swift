// Emits tools/unicode-parity.lisp's comparison format from the Swift port's
// UnicodeDatabase and UnicodeNormalizer, for the code points of a CL file.
import Foundation
let args = CommandLine.arguments
let db = args[1] == "9.0.0" ? UnicodeDatabase(UnicodeTables_9_0_0.self) : UnicodeDatabase.shipped
let input = try! String(contentsOfFile: args[2])
func hex(_ v: UInt32) -> String { String(v, radix: 16, uppercase: true) }
func forms(_ s: String, _ f: UnicodeNormalizer.Form) -> String {
    UnicodeNormalizer.normalize(s, f, db).unicodeScalars.map { hex($0.value) }.joined(separator: " ")
}
print("# exclusions " + db.listedExclusions.sorted().map(hex).joined(separator: " "))
for line in input.split(separator: "\n") where !line.hasPrefix("#") {
    let cp = UInt32(line.split(separator: "\t")[0], radix: 16)!
    let gc = db.generalCategory(cp)
    let block = db.block(containing: cp) ?? "-"
    let ccc = db.combiningClass(cp)
    var dec = "-"
    if let d = db.decomposition(cp) { dec = (d.compatibility ? "k:" : "c:") + d.scalars.map(hex).joined(separator: " ") }
    var nf = ["?", "?", "?", "?"]
    if let sc = Unicode.Scalar(cp) {
        let s = String(Character(sc))
        nf = [forms(s, .nfc), forms(s, .nfd), forms(s, .nfkc), forms(s, .nfkd)]
    }
    print(([String(format: "%04X", cp), gc, block, String(ccc), dec] + nf).joined(separator: "\t"))
}
