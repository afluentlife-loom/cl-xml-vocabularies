;;;; data/host-differences.sexp — every behaviour difference between Lisp
;;;; implementations (or platforms) that porting cl-xml-vocabularies or heddle has
;;;; exposed (decisions 2375, 2377; David 2026-12-10: "we should also keep a list
;;;; of these so that if I decide to do more work upstream (improving sbcl for
;;;; example) we can easily generate our lessons").
;;;;
;;;; A difference is a CONTROL (2377): two answers to one question, one of which may
;;;; be wrong. Neither host is the oracle; the arbiter is the specification named in
;;;; :arbiter. An entry stays :open until :more-correct is established and every host
;;;; gives that answer.
;;;;
;;;; Each entry:
;;;;   :id           a short stable name
;;;;   :project      "cl-xml-vocabularies" or "heddle"
;;;;   :question     what the code asked of its host
;;;;   :answers      ((HOST ANSWER) ...) — HOST e.g. "SBCL 2.6.9 arm64", "CCL 1.14 x86-64"
;;;;   :arbiter      the specification that decides it (never a host)
;;;;   :more-correct which answer, by the arbiter, or :undecided
;;;;   :kind         :our-reliance  — our code leaned on a host going beyond the standard
;;;;                 :our-bug       — a defect of ours the port exposed (latent on the first host)
;;;;                 :host-quality  — both conforming, one host's answer is worse (speed, diagnostics)
;;;;                 :host-defect   — a host answers against its own or the standard's contract
;;;;   :resolution   what we did, or :open
;;;;   :commits      ((PROJECT SHA) ...)
;;;;   :decisions    register rows
;;;;   :upstream     NIL, or (:implementation NAME :lesson STRING) — a candidate lesson for
;;;;                 that implementation's maintainers. Contacting upstream is David's alone.
;;;;   :found-by     the plan that found it

((:id "duplicate-conc-name"
  :project "heddle"
  :question "Two defstructs (OCTET-SET, OCTET-SKIP) both declare (:conc-name os-), so both define OS-LO / OS-HI."
  :answers (("SBCL 2.6.9" "a \"redefining HEDDLE::OS-LO\" warning at load; the later struct owns the accessor, earlier callers work only because they were compiled against their own struct")
            ("CCL 1.14 arm64" "COMPILE-FAILED-WARNING: a duplicate definition"))
  :arbiter "ANSI CL defstruct (a conc-name accessor is a function definition; redefinition is the latest)"
  :more-correct "CCL — the clash is a defect, and refusing it surfaces it"
  :kind :our-bug
  :resolution "OCTET-SKIP's accessors renamed OSK-; no redefinition on either host"
  :commits (("heddle" "96d309d"))
  :decisions (2373)
  :upstream (:implementation "SBCL" :lesson "A defstruct accessor that redefines another structure's accessor is only a redefinition warning among many at load; it hid a latent bug for as long as it existed. Candidate: a distinct, louder diagnostic for an accessor taken over from a different structure.")
  :found-by "plan-1007, plan-1009")

 (:id "declarations-as-assertions"
  :project "heddle"
  :question "Does a type declaration at a function's entry signal TYPE-ERROR for a wrong argument?"
  :answers (("SBCL 2.6.9" "yes, at the default safety: declarations are checked")
            ("CCL 1.14 arm64" "no: a float bound is accepted; an index past the end signals another condition class"))
  :arbiter "ANSI CL, declarations: the consequences of a violated type declaration are undefined; only CHECK-TYPE / explicit checks promise TYPE-ERROR"
  :more-correct "neither is wrong; our contract (TYPE-ERROR) needs an explicit check"
  :kind :our-reliance
  :resolution "the range entry checks its bounds in standard code (%check-range / %range-error); +0.5 ns per direct call on SBCL"
  :commits (("heddle" "7786143"))
  :decisions (2373)
  :upstream nil
  :found-by "plan-1007, plan-1009")

 (:id "code-char-surrogates"
  :project "heddle"
  :question "Does CODE-CHAR answer a character for every code below CHAR-CODE-LIMIT, including U+D800-U+DFFF?"
  :answers (("SBCL 2.6.9" "yes: surrogate characters exist")
            ("CCL 1.14" "NIL for U+D800-U+DFFF"))
  :arbiter "ANSI CL CODE-CHAR (may return NIL); Unicode (surrogate code points are not scalar values, so no character need exist)"
  :more-correct "CCL's is the more Unicode-faithful; both conform to ANSI CL"
  :kind :our-reliance
  :resolution "every CODE-CHAR site in heddle handles NIL in standard code (census in heddle docs/host-layer.md); test walks skip a code with no character"
  :commits (("heddle" "686c75b"))
  :decisions (2373)
  :upstream nil
  :found-by "plan-1007, plan-1009")

 (:id "encoded-surrogate-decoding"
  :project "heddle"
  :question "What character does heddle's UTF-8 decoder give for an encoded surrogate (ED A0 80) or an overlong sequence?"
  :answers (("SBCL 2.6.9 (before plan-1010)" "the surrogate character; it matches \\p{Cs}")
            ("CCL 1.14 (after plan-1009)" "U+FFFD"))
  :arbiter "Unicode / RFC 3629: an encoded surrogate is ill-formed UTF-8; a conforming decoder substitutes U+FFFD"
  :more-correct "U+FFFD"
  :kind :our-reliance
  :resolution "plan-1010 (decision 2375): %decoded-char gives U+FFFD for a surrogate and for a code past U+10FFFF on every host; ED A0 80 now matches U+FFFD and ., not \\p{Cs}, on both. Overlong forms, lone continuation octets and truncated sequences are still read leniently (the same on both): see host-utf8-decoding"
  :commits (("heddle" "686c75b") ("heddle" "8411196"))
  :decisions (2375)
  :upstream nil
  :found-by "plan-1009")

 (:id "sxhash-bit-vector"
  :project "heddle"
  :question "Does SXHASH of a bit-vector depend on all its bits (so an EQUAL hash table keyed by bit-vectors spreads)?"
  :answers (("SBCL 2.6.9" "yes: 7600 one-bit vectors of 7600 bits give 1023 distinct hashes; 4000 inserts 0.003 s")
            ("CCL 1.14 arm64" "no: the same vectors give 9 distinct hashes; 4000 inserts 7.742 s"))
  :arbiter "ANSI CL SXHASH (only EQUAL-consistency is required; the quality is the implementation's)"
  :more-correct "both conform; SBCL's is the better hash"
  :kind :host-quality
  :resolution "plan-1010 (decision 2374): the intern key is a string of the state's ids in ascending order, which EQUAL hashes in full everywhere. CCL TEST-COUNTED-REPEATS 406.4 s -> 1.7 s; SBCL benchmark -0.4%"
  :commits (("heddle" "1ac812f"))
  :decisions (2374)
  :upstream (:implementation "Clozure CL" :lesson "SXHASH of a bit-vector reads only its first bits, so EQUAL tables keyed by long bit-vectors degrade to one chain: a counted repeat {6899} in heddle took ~1000x SBCL's time.")
  :found-by "plan-1009 step 6")

 (:id "float-overflow-and-traps"
  :project "cl-xml-vocabularies"
  :question "What does a host float operation give on overflow or an invalid operation, and do the float traps fire?"
  :answers (("SBCL 2.6.9 arm64 / x86-64" "traps enabled: FLOATING-POINT-OVERFLOW etc. signalled; the engine caught it and answered NaN for math:exp(1000), math:pow(10, 400)")
            ("CCL 1.14 arm64" "traps masked: an IEEE infinity or NaN comes back")
            ("CCL 1.14 x86-64" "traps fire, as in SBCL (unmasked 1/0 is DIVISION-BY-ZERO)"))
  :arbiter "IEEE 754 and XPath F&O 3.1 math functions (overflow gives INF)"
  :more-correct "INF (IEEE) — the engine's NaN was wrong on every host"
  :kind :our-bug
  :resolution "one meet xn:host-float-xnum / xn:with-host-float for all eleven doors where a host float enters the XDM numbers; exp/pow overflow now INF; no W3C case moved"
  :commits (("cl-xml-vocabularies" "2915ace6d"))
  :decisions (2369)
  :upstream nil
  :found-by "internal record of 2026-12-09, internal record of 2026-12-09")

 (:id "ccl-x86-64-float-printing"
  :project "cl-xml-vocabularies"
  :question "How does the host printer write an IEEE infinity, and a NaN made under masked traps?"
  :answers (("SBCL 2.6.9" "#.DOUBLE-FLOAT-POSITIVE-INFINITY with *READ-EVAL* true, #<DOUBLE-FLOAT-POSITIVE-INFINITY> without (measured 2026-12-10)")
            ("CCL 1.14 x86-64" "infinity as 1.797693134862316E308; a NaN as \"-0\""))
  :arbiter "ANSI CL leaves infinities and NaNs outside the standard's float printing; a printer that writes infinity as the largest finite double loses the value"
  :more-correct "a representation that reads back as the same value (SBCL's); the engine no longer depends on either"
  :kind :host-defect
  :resolution "the engine writes INF / -INF / NaN itself (internal record of 2026-12-09); the host printer is never asked"
  :commits (("cl-xml-vocabularies" "2915ace6d"))
  :decisions (2369)
  :upstream (:implementation "Clozure CL" :lesson "dx86cl64 1.14 prints a double infinity as 1.797693134862316E308 and a masked-trap NaN as -0: both print as a different, finite number.")
  :found-by "plan-1006")

 (:id "host-utf8-decoding"
  :project "heddle"
  :question "What does the host's octets-to-string give for ill-formed UTF-8 (an encoded surrogate, an overlong form, a lone continuation octet, a truncated sequence, a code past U+10FFFF, a lead octet F8-FF)? heddle's default range entry and xpath-regex-scan-range decode through it (every backend but :thompson)."
  :answers (("SBCL 2.6.9" "signals for every ill-formed sequence; with (:utf-8 :replacement U+FFFD), one U+FFFD per octet (ED A0 80 -> three)")
            ("CCL 1.14 arm64" "one U+FFFD per encoded surrogate, overlong form, lone continuation or truncated sequence; signals past U+10FFFF and for F8-FF"))
  :arbiter "The Unicode Standard (UTF-8 conformance: an ill-formed sequence is never read as a character; its recommended practice substitutes U+FFFD per maximal subpart) and the WHATWG Encoding Standard (which requires that practice)"
  :more-correct "maximal-subpart substitution (SBCL's replacement mode: ED A0 80 -> three U+FFFD); neither host's default answer"
  :kind :our-reliance
  :resolution "plan-1011: heddle decodes UTF-8 itself at every site (%utf8-decode), one U+FFFD per maximal subpart, never the host's decoder; 22 ill-formed sequences read byte-identically on SBCL and CCL on every backend (TEST-ILL-FORMED-UTF8, 44 checks). The rule follows the WHATWG decoder as described; the Unicode text itself was not on disk to check (REFERENCE-LEVEL)"
  :commits (("heddle" "00c1625") ("heddle" "45c3757"))
  :decisions (2375 2377)
  :upstream nil
  :found-by "plan-1010 step 3")

 (:id "own-decoder-invalid-lead-octet"
  :project "heddle"
  :question "heddle's own decoder given a lead octet F8-FF: it reads past what it validates."
  :answers (("SBCL 2.6.9" "INVALID-ARRAY-INDEX-ERROR")
            ("CCL 1.14 arm64" "SIMPLE-ERROR"))
  :arbiter "Unicode UTF-8 conformance (F8-FF never begin a sequence)"
  :more-correct "neither: a strict decoder substitutes U+FFFD and signals nothing"
  :kind :our-bug
  :resolution "plan-1011: F5-FF (and 80-C1 as a lead) read as one U+FFFD each; no read past END; no signal on either host"
  :commits (("heddle" "00c1625"))
  :decisions (2375 2377)
  :upstream nil
  :found-by "plan-1010 step 3")

 (:id "seeded-random-generator"
  :project "heddle"
  :question "Does a seeded random state give the same sequence on every host? (the differential tests draw their inputs from host:seed-random-state)"
  :answers (("SBCL 2.6.9" "SBCL's generator: e.g. 3354 comparisons in one differential test")
            ("CCL 1.14 arm64" "CCL's generator: 3312 in the same test"))
  :arbiter "ANSI CL MAKE-RANDOM-STATE (the generator is the implementation's)"
  :more-correct "both conform; inputs differ, answers checked do not"
  :kind :host-quality
  :resolution "accepted for now: each host is checked on different random inputs (plan-1010 Q4); a portable PRNG in the tests would make them identical"
  :commits ()
  :decisions ()
  :upstream nil
  :found-by "plan-1010 step 3")

 (:id "condition-wait-timeout-mutex"
  :project "cl-xml-vocabularies"
  :question "After a condition wait times out, is the mutex held again? (host:condition-wait, the layer's waitqueue since internal record of 2026-12-10: the DOM's host pool; since internal record of 2026-12-10 also src/web's change log, whose stream waits with a heartbeat time-out)"
  :answers (("SBCL 2.6.9 arm64" "SB-THREAD:CONDITION-WAIT returns NIL WITHOUT re-acquiring the mutex (its documented contract); another thread takes it at once")
            ("CCL 1.14 arm64" "the layer's portable waitqueue (CCL has no condition variable) re-took it: another thread is blocked until the waiter's WITH-MUTEX exits"))
  :arbiter "No ANSI CL operator; POSIX pthread_cond_timedwait, the condition variable both hosts' threads are built on: the mutex is re-acquired before the call returns, a time-out included"
  :more-correct "mutex held after a time-out (POSIX; CCL's answer here)"
  :kind :host-quality
  :resolution "host:condition-wait's contract is POSIX's on every host: SBCL's backend takes the mutex again after a NIL return (unless held); threads-probe's 'condition-wait timeout re-holds mutex' was :ACQUIRED on SBCL before, :BLOCKED after, :BLOCKED on CCL throughout. internal record of 2026-12-10 web: src/web's change log (CHANGE-LOG's mutex and waitqueue, NEXT-STREAM-TEXT's wait) calls host: in place of SB-THREAD, and NEXT-STREAM-TEXT's comment that the lock may not be held after a time-out is corrected"
  :commits (("cl-xml-vocabularies" "dce34afac") ("cl-xml-vocabularies" "5de58b8de"))
  :decisions (2377 2380)
  :upstream (:implementation "SBCL" :lesson "SB-THREAD:CONDITION-WAIT with :TIMEOUT returns NIL without the mutex, unlike pthread_cond_timedwait; a caller inside WITH-MUTEX then runs its time-out branch unlocked. A :RE-ACQUIRE option, or POSIX's behaviour, would spare every caller the check.")
  :found-by "internal record of 2026-12-10 step 4")

 (:id "host-float-printer-exponent"
  :project "cl-xml-vocabularies"
  :question "How does the host printer (PRIN1/PRINC) write a float whose format is not *READ-DEFAULT-FLOAT-FORMAT*, or a large single-float? (internal record of 2026-12-09's smoke writes a CL float with PRINC when it is not an xnum)"
  :answers (("SBCL 2.6.9 arm64" "22.0d0, 1.0d21, 3.4028235e38, 1.0e-7: lower-case marker, no exponent sign")
            ("CCL 1.14 arm64" "22.0D0, 1.0D+21, 3.4028235E+38, 1.0E-7: upper-case marker, a sign on a positive exponent"))
  :arbiter "ANSI CL 22.1.3.1.3 (Printing Floats) and 2.3.1 (the reader's float syntax): the marker's case and an exponent's plus sign are both the standard's syntax, read back to the same float; XPath F&O 3.1 19.1.2.1-2 decide the engine's own strings"
  :more-correct "both conform, and both read back to the same float; for the engine's output, F&O's strings (3.4028235E38, 1.0E-7), which xn:xnum-to-string gives identically on both hosts"
  :kind :host-quality
  :resolution "no engine change: the engine writes floats itself (internal record of 2026-12-08, internal record of 2026-12-09) and gives the same strings on both hosts (internal record of 2026-12-10 differential/writer-*.txt); the difference is the smoke instrument's PRINC fallback"
  :commits ()
  :decisions (2377 2380)
  :upstream nil
  :found-by "internal record of 2026-12-10 step 3")

 (:id "sbcl-names-beyond-the-standard"
  :project "cl-xml-vocabularies"
  :question "Does the engine's source read and load in an implementation that has no SB- packages and rejects SBCL's MAKE-HASH-TABLE keywords? (the QT3 runner's closure, cl-xml-vocabularies/test)"
  :answers (("SBCL 2.6.9 arm64" "loads; 51 of 51 systems")
            ("CCL 1.14 arm64" "19 of 51 load; every system on the evaluator's path stops at src/text/owned-unicode.lisp (NO-SUCH-PACKAGE SB-UNICODE); the runner's 345-file closure has 976 lines naming SB-EXT (412), SB-INT (195), SB-POSIX (128), SB-THREAD (46), SB-UNICODE (32), SB-KERNEL (32) ... or passing :WEAKNESS/:SYNCHRONIZED (179); the evaluator's own closure 248")
            ("CCL 1.14 arm64, after internal record of 2026-12-10" "still 19 of 51, the same front (owned-unicode.lisp, SB-UNICODE). No MAKE-HASH-TABLE on either closure passes an SBCL keyword now (123 calls on the runner's closure, 78 of them the evaluator's, renamed to host:make-hash-table*). Non-comment lines naming an SB- package, outside src/host/: 887 on the runner's closure (317 files), 176 on the evaluator's (200): sb-ext 123, sb-unicode 23, sb-simd-neon 16, sb-kernel 8 ... (internal record of 2026-12-10/ccl-check/README.md)"))
  :arbiter "ANSI CL: a symbol read in a package that does not exist is a reader error (2.3.5), and MAKE-HASH-TABLE takes :TEST :SIZE :REHASH-SIZE :REHASH-THRESHOLD only (an unknown keyword is an error, 3.5.1.4)"
  :more-correct "CCL's refusal is the standard's answer; the engine leans on SBCL beyond the standard"
  :kind :our-reliance
  :resolution :open
  :commits (("cl-xml-vocabularies" "90672c546"))
  :decisions (2365 2380)
  :upstream nil
  :found-by "internal record of 2026-12-09, internal record of 2026-12-10 step 2 (a STOP: past the step's ~300 lines; internal record of 2026-12-10)")

 (:id "weak-hash-table-kinds"
  :project "cl-xml-vocabularies"
  :question "Which hash tables can be weak: on the key for a table of any test, on the value, on key-and-value, on key-or-value? (SBCL's MAKE-HASH-TABLE :WEAKNESS, CCL's :WEAK; host:make-hash-table* maps the one to the other)"
  :answers (("SBCL 2.6.9 arm64" "all four, for every test (EQ EQL EQUAL EQUALP, named or as a function): of 100 entries unreachable on the weak side, 1 is kept after three full GCs, and the table declares its weakness")
            ("CCL 1.14 arm64" ":WEAK :VALUE for every test (0 of 100 kept); :WEAK :KEY (or T) for an EQ table only (0 or 1 of 100 kept), any other test refused at creation (SIMPLE-ERROR `Only EQ hash tables can be weak'); no key-and-value or key-or-value weakness"))
  :arbiter "ANSI CL 18 names no weak hash table (MAKE-HASH-TABLE takes :TEST :SIZE :REHASH-SIZE :REHASH-THRESHOLD only): weakness is each implementation's extension, and no specification decides between them"
  :more-correct :undecided
  :kind :our-reliance
  :resolution "host:make-hash-table* (internal record of 2026-12-10 ccl-check) gives CCL's :WEAK wherever CCL has it (:VALUE on any test, :KEY on EQ) and a STRONG table otherwise: a memory cost, never a different answer. Every one of the engine's :WEAKNESS sites is :KEY on an EQ table (internal record of 2026-12-10 census), so each has CCL's equal and the gap is reached by no engine site today; src/layered (off both closures, left as it was) stays strong on CCL. internal record of 2026-12-11 (decision of 2026-12-11, heddle 7f0ff11's rule) maps every kind: :KEY is :WEAK :KEY on EQ and strong on any other test; :VALUE is :WEAK :VALUE on any test, a named one included; :KEY-AND-VALUE is :WEAK :KEY on EQ, else :WEAK :VALUE (each drops a subset of what SBCL's drops); :KEY-OR-VALUE is strong; any other kind is refused with host:unsupported, as SBCL refuses it. Before, :KEY-AND-VALUE was strong, an unknown kind was silently strong, and a named test dropped :VALUE. internal record of 2026-12-13: making a key-weak table on CCL turns CCL's ephemeral collector off, which such a table races (ccl-weak-key-table-gc-race)"
  :commits (("cl-xml-vocabularies" "e7887c453") ("cl-xml-vocabularies" "848ad2263"))
  :decisions (2366 2380 2409)
  :upstream (:implementation "Clozure CL" :lesson "Weak-key hash tables are refused for EQL, EQUAL and EQUALP tests (`Only EQ hash tables can be weak') although weak-value tables work for every test, and there is no key-and-value or key-or-value weakness. Weak keys on at least EQL tables would let a portable cache keyed by numbers and characters beside objects be weak.")
  :found-by "internal record of 2026-12-09 (design section 3), measured by internal record of 2026-12-10 ccl-check (internal record of 2026-12-10, hash-probe-sbcl.txt)")

 (:id "unsynchronized-hash-table-threads"
  :project "cl-xml-vocabularies"
  :question "May several threads write one hash table made without asking for synchronization? (4 threads x 20000 distinct keys)"
  :answers (("SBCL 2.6.9 arm64" "no: a strong table made without :SYNCHRONIZED signals `Unsafe concurrent operations on #<HASH-TABLE ...> detected'; a :SYNCHRONIZED T table, and a weak table either way, keeps all 80000")
            ("CCL 1.14 arm64" "yes: tables are shared by default (CCL::*SHARED-HASH-TABLE-DEFAULT* T, CCL::*LOCK-FREE-HASH-TABLE-DEFAULT* :SHARED) and keep all 80000; :SHARED NIL makes a thread-private table, and another thread's write is refused (`Not owner of hash table')"))
  :arbiter "ANSI CL names no threads, so neither answer is the standard's. The engine's own contract is that a table written by several threads is made :SYNCHRONIZED (99 sites, internal record of 2026-12-10 census)"
  :more-correct "neither by a specification; both honour the engine's contract. SBCL's refusal is the better diagnostic for a table that should have asked"
  :kind :host-quality
  :resolution "host:make-hash-table* drops :SYNCHRONIZED on CCL, whose default is the equal (measured, internal record of 2026-12-10 ccl-check); SBCL is unchanged. A table the engine forgot to synchronize is caught on SBCL only. internal record of 2026-12-11 (decision of 2026-12-11) makes the mapping explicit: :SYNCHRONIZED T or NIL is :SHARED T on CCL, whatever CCL::*SHARED-HASH-TABLE-DEFAULT* holds, because CCL's :SHARED NIL refuses other threads and SBCL's unsynchronized table does not"
  :commits (("cl-xml-vocabularies" "848ad2263"))
  :decisions (2366 2380 2409)
  :upstream nil
  :found-by "internal record of 2026-12-10 ccl-check (internal record of 2026-12-10, hash-probe-sbcl.txt)")

 (:id "engine-octet-codecs"
  :project "cl-xml-vocabularies"
  :question "What does the host's octets<->string conversion give the engine: for ill-formed UTF-8 and UTF-16, for a surrogate character to encode, and for the encodings the engine names? (84 SB-EXT:OCTETS-TO-STRING / STRING-TO-OCTETS calls in src/, internal record of 2026-12-10 census)"
  :answers (("SBCL 2.6.9 arm64" "signals for every ill-formed UTF-8 sequence (SB-INT:CHARACTER-DECODING-ERROR kinds); with :REPLACEMENT, one U+FFFD per maximal subpart; no :UTF-16 external format (\"Undefined external-format: :UTF-16\"); refuses to encode a surrogate character")
            ("CCL 1.14 arm64" "no :errorp mode; after a truncated sequence the following character is dropped (61 E4 B8 62 -> 61 FFFD); F4 90 80 80 and F7 BF BF BF signal TYPE-ERROR, FF a SIMPLE-ERROR; F8 88 80 80 80 reads 61 8000 FFFD 62 0 0 0; UTF-16 lone high surrogate drops the next character, an odd trailing octet is dropped silently; CODE-CHAR of a surrogate is NIL")
            ("babel (either host)" ":ERRORP NIL joins a maximal subpart with what follows (61 E1 80 C2 A9 62 -> 61 FFFD A9 62; 61 F1 80 80 E1 80 80 62 -> 61 FFFD 1000 62) and reads C0 80 as one U+FFFD; its encoders write a surrogate (ED A0 80, or D8 00)"))
  :arbiter "The Unicode Standard / WHATWG Encoding Standard (an ill-formed sequence is never a character; U+FFFD per maximal subpart); XML 1.0 charencoding (§4.3.3: ill-formed input is a fatal error); Serialization 3.1 XML_ENCODING (\"Serializers are REQUIRED to support values of UTF-8 and UTF-16\"; SERE0008 for an unencodable character)"
  :more-correct "maximal-subpart substitution, or a signal where the spec makes ill-formed input an error; no host's or babel's default answer"
  :kind :our-reliance
  :resolution "internal record of 2026-12-10: TEXT:DECODE-OCTETS / TEXT:ENCODE-STRING decode and encode UTF-8 and UTF-16 (BE, LE; unmarked read big-endian, RFC 2781) themselves, one U+FFFD per maximal subpart or OCTET-DECODING-ERROR with :ERRORP T (the XML reader's sites); surrogates are unencodable; latin-1 and ASCII are the meet's own; other encodings go to babel with its errors translated. Every src/ SB-EXT octet call routes through it. 123 cells (heddle 45c3757's 22-sequence table, UTF-16 surrogate cases, encodes) read identically on SBCL and CCL (internal record of 2026-12-10/). The rule follows the WHATWG decoder as described; the Unicode text itself was not on disk to check (REFERENCE-LEVEL)"
  :commits (("cl-xml-vocabularies" "4c9bd1fb5") ("cl-xml-vocabularies" "fe1287bdb") ("cl-xml-vocabularies" "03f8687dc"))
  :decisions (2375 2377 2380)
  :upstream (:implementation "CCL" :lesson "CCL's UTF-8 decoder drops the character after a truncated sequence (61 E4 B8 62 -> a U+FFFD), signals TYPE-ERROR for F4 90 80 80 rather than substituting, and reads F8 88 80 80 80 as U+8000 with NULs after; its UTF-16 decoder drops the character after a lone high surrogate and an odd trailing octet without a sign. One U+FFFD per maximal subpart (the WHATWG decoder) would give every caller the same answer as SBCL's :REPLACEMENT mode.")
  :found-by "internal record of 2026-12-10 steps meet and cells")

 (:id "serializer-utf-16-output"
  :project "cl-xml-vocabularies"
  :question "Serializing with encoding=\"UTF-16\" (and UTF-16LE): what octets does the engine write?"
  :answers (("SBCL 2.6.9 arm64, before internal record of 2026-12-10" "SIGNAL simple-error: Undefined external-format: :UTF-16 (the serializer passed the name to SB-EXT:STRING-TO-OCTETS)")
            ("SBCL 2.6.9 arm64 and CCL 1.14 arm64, after" "big-endian octets, no byte order mark: <a>é</a> -> 00 3C 00 61 00 3E 00 E9 ...; UTF-16LE -> 3C 00 61 00 ..."))
  :arbiter "Serialization 3.1 XML_ENCODING (\"Serializers are REQUIRED to support values of UTF-8 and UTF-16\"); the byte-order-mark parameter (\"The actual octet order used is implementation-dependent\"; XML_BYTE-ORDER-MARK does not mandate a mark for UTF-16)"
  :more-correct "octets, not an error (the after answer)"
  :kind :our-bug
  :resolution "internal record of 2026-12-10 route: %FINISH-OCTETS encodes through TEXT:ENCODE-STRING with :ERRORP T; whether byte-order-mark=yes writes FE FF is the serializer's own parameter, unchanged here"
  :commits (("cl-xml-vocabularies" "fe1287bdb"))
  :decisions (2377 2380)
  :upstream nil
  :found-by "internal record of 2026-12-10 step route (route-probe)")

 (:id "serializer-result-not-utf-8"
  :project "cl-xml-vocabularies"
  :question "PIECE-TO-XML-STRING and the XSLT builder's %OCTETS-TO-UTF8-STRING read the serializer's octets back as UTF-8: what do they give for octets that are not UTF-8 (an ISO-8859-1 result, <a>é</a> -> 3C 61 3E E9 ...)?"
  :answers (("SBCL 2.6.9 arm64, before internal record of 2026-12-10" "SIGNAL end-of-input-in-character: Illegal :UTF-8 character starting at byte position 3")
            ("SBCL 2.6.9 arm64 and CCL 1.14 arm64, after" "\"<a>\" U+FFFD \"</a>\": one U+FFFD per maximal subpart"))
  :arbiter "The Unicode Standard / WHATWG Encoding Standard (U+FFFD per maximal subpart); no XSLT or Serialization rule asks for the string of a non-UTF-8 result"
  :more-correct "the after answer, the meet's default mode (decision 2375); test-gap-serialize-stage's R2 now asserts it"
  :kind :our-reliance
  :resolution "internal record of 2026-12-10 route: both read through TEXT:DECODE-OCTETS in its default mode"
  :commits (("cl-xml-vocabularies" "fe1287bdb"))
  :decisions (2375 2377 2380)
  :upstream nil
  :found-by "internal record of 2026-12-10 step route (route-probe; engine-gap-regressions R2)")

 (:id "unicode-version-new-assignments"
  :project "cl-xml-vocabularies"
  :question "What is the general category, decimal digit value, numeric value, case mapping, case folding, Cased / Case_Ignorable, combining class and normal form of a code point that Unicode assigned after 15.0? (the evaluator's format-integer, decimal-format, xsl:number and collation questions; the owned case and normalisation doors)"
  :answers (("SBCL 2.6.9 x86-64 (sb-unicode, Unicode 15.0 measured: the latest SB-UNICODE age)" "Cn, no digit value, no numeric value, itself under every mapping: 23,622 code points unassigned (general category), 90 of them Nd digits (decimal value), 416 with a numeric value (90 Nd, 326 Nl: internal record of 2026-12-11), 76 upper, 75 lower, 76 casefold, 272 Cased, 184 Case_Ignorable, 80 combining class, 20 NFD, 105 NFKC, 125 NFKD, 20 primary composites (internal record of 2026-12-10, internal record of 2026-12-11/controls.txt, the unassigned-in-sbcl rows)")
            ("the engine's tables, every host (stock ucd-pack 18.0.0)" "the Unicode 18.0.0 UCD's values, e.g. U+10D50 GARAY CAPITAL LETTER A is Lu and folds to U+10D70; U+10D40-U+10D49 are Nd 0-9; U+12550 CUNEIFORM NUMERIC SIGN ONE N01 is 1, U+16FF5 YANGQIN SIGN SLOW THREE HALF BEATS 3/2"))
  :arbiter "The Unicode Character Database of each version (UnicodeData, CaseFolding, SpecialCasing, DerivedCoreProperties, CompositionExclusions); which version answers is the implementation's choice, and decision of 2026-12-10 makes it the engine's stock 18.0.0 on every Lisp"
  :more-correct "each answers its own version correctly; the engine answers 18.0.0 on every host, so SBCL's 15.0 no longer reaches an answer"
  :kind :our-reliance
  :resolution "internal record of 2026-12-10 (decision of 2026-12-10): every engine door and twelve of the evaluator's thirteen sb-unicode sites ask the engine's tables on every host (provider e406dd3e2, route c6ac224cb); on SBCL the evaluator's general-category and decimal-value answers MOVED to 18.0.0 at these code points. internal record of 2026-12-11 (decision of 2026-12-11): xsl:number's Numeric_Value, the thirteenth, asks the pack's numeric-value table (UnicodeData field 8; table 1f6a04609, route c4aa4776e), so its answers MOVED to 18.0.0 at the 416 too; owned-drift's :numeric-value row lists them"
  :commits (("cl-xml-vocabularies" "e406dd3e2") ("cl-xml-vocabularies" "c6ac224cb") ("cl-xml-vocabularies" "1f6a04609") ("cl-xml-vocabularies" "c4aa4776e"))
  :decisions (2377 2378 2380 2381 2402)
  :upstream nil
  :found-by "internal record of 2026-12-10 controls (text:owned-drift over every code point)")

 (:id "unicode-version-changed-properties"
  :project "cl-xml-vocabularies"
  :question "What does Unicode say of the eighteen code points assigned in 15.0 whose properties later versions changed?"
  :answers (("SBCL 2.6.9 x86-64 (Unicode 15.0)" "U+0295 Ll and Cased; U+1171E Mn and Case_Ignorable; U+019B U+0264 U+0277 U+027C U+A7D3 U+A7D5 U+AB4B U+AB4C uppercase to themselves; the eight cuneiform signs U+12038 U+12039 U+12079 U+12226 U+1222B U+1230B U+1230D U+12399 (Lo) have no numeric value")
            ("the engine's tables, every host (18.0.0)" "U+0295 Lo, not Cased; U+1171E Mc, not Case_Ignorable; the eight uppercase to their capitals added later: U+A7DC U+A7CB U+A7DD U+A7E2 U+A7D2 U+A7D4 U+AB6C U+AB6D; the eight cuneiform signs have field-8 values given after 15.0: U+12038 U+12039 U+12079 U+1230B 1, U+1222B U+12399 2, U+1230D 3, U+12226 1/2 (internal record of 2026-12-11 controls.txt, the assigned-in-both numeric-value rows)"))
  :arbiter "The Unicode Character Database, 15.0 against 18.0.0: each side reports its version's value"
  :more-correct "each is right for its version; the engine's 18.0.0 answers on every host"
  :kind :our-reliance
  :resolution "internal record of 2026-12-10: the general category of U+0295 and U+1171E moved on SBCL with the route (format-integer's grouping-separator test, xsl:number's alphanumeric test, collation's maxVariable classes); the case answers already came from the owned tables (decision of 2026-12-08 never chose the host on a measured SBCL); internal record of 2026-12-11 (decision of 2026-12-11): the cuneiform signs' numeric values moved on SBCL with xsl:number's route to the pack's numeric-value table"
  :commits (("cl-xml-vocabularies" "c6ac224cb") ("cl-xml-vocabularies" "c4aa4776e"))
  :decisions (2377 2378 2380 2381 2402)
  :upstream nil
  :found-by "internal record of 2026-12-10 controls")

 (:id "sbcl-cherokee-casefold"
  :project "cl-xml-vocabularies"
  :question "What is the full case folding of the Cherokee capitals U+13A0-U+13F5 (86 code points)?"
  :answers (("SBCL 2.6.9 x86-64 (sb-unicode:casefold)" "the small letter: U+13A0 -> U+AB70 ... U+13EF -> U+ABBF, U+13F0-U+13F5 -> U+13F8-U+13FD; and the small letters fold to the capitals (U+AB70 -> U+13A0 agrees with the engine), so SBCL's folding swaps the two cases and is not idempotent: casefold(U+13A0) is U+AB70, casefold(U+AB70) is U+13A0 (internal record of 2026-12-10 controls.txt: U+AB70 is not in the drift)")
            ("the engine's tables, every host" "itself: CaseFolding.txt has no row for U+13A0-U+13F5 and maps U+AB70-U+ABBF and U+13F8-U+13FD to them (the pack's case-fold-full: AB70 -> 13A0, 13F8 -> 13F0)"))
  :arbiter "CaseFolding.txt (Unicode 8.0 on, so in 15.0 as in 18.0.0): Cherokee folds to the capitals, the one script whose folding goes to uppercase; a code point with no row folds to itself"
  :more-correct "the engine's: SBCL's answer contradicts CaseFolding.txt of its own Unicode version; test/owned-unicode-tests.lisp records the same 86 rows as its expectation against an SBCL at 18.0 (2.6.11), so it is not the version (not measured on this host: its SBCL is 2.6.9)"
  :kind :host-defect
  :resolution "no engine change: the owned casefold already answered from CaseFolding.txt (decision of 2026-12-08 never chose the host; decision of 2026-12-10 removes the host provider altogether)"
  :commits (("cl-xml-vocabularies" "e406dd3e2"))
  :decisions (2377 2378 2380 2381)
  :upstream (:implementation "SBCL" :lesson "sb-unicode:casefold folds the Cherokee capitals U+13A0-U+13F5 to the small letters, but CaseFolding.txt (since Unicode 8.0) folds the small letters U+AB70-U+ABBF and U+13F8-U+13FD to the capitals and leaves the capitals unchanged. Measured on 2.6.9 (Unicode 15.0); cl-xml-vocabularies' owned-unicode cells expect the same on 2.6.11 (18.0). Caseless matching of a capital against its small letter then fails, since each folds to the other.")
  :found-by "internal record of 2026-12-08 (the drift verdict), internal record of 2026-12-10 controls")

 (:id "ccl-load-time-value-nil-test"
  :project "cl-xml-vocabularies"
  :question "Is a LOAD-TIME-VALUE whose value is NIL false when COMPILE-FILE compiled a bare test of it — (when v ...), (if v ...), (and v ...), on the form or on a LET or LET* variable bound to it?"
  :answers (("SBCL 2.6.9" "yes: the test is false and the guarded form is not run")
            ("CCL 1.14 x86-64" "no: the test is taken as true and the guarded form runs; (when v (funcall v)) funcalls NIL. Loaded from source it is false. A typed test, (functionp v), is right (internal record of 2026-12-12 instruments/ccl-ltv-shapes, seven shapes; internal record of 2026-12-12's ccl-ltv-repro.lisp)"))
  :arbiter "ANSI CL 3.2.2.2 and LOAD-TIME-VALUE: the form's value at load time is the value of the reference; NIL is false"
  :more-correct "SBCL's"
  :kind :host-defect
  :resolution "test/harness.lisp bytes-consed-exactly, the one site whose value is NIL on CCL and whose test guards a call, takes host:bytes-consed off SBCL (no LOAD-TIME-VALUE there); the three engine sites of the shape (src/xsd/facet-compiler.lisp, src/fn/regex.lisp x2) look up heddle names that exist, and their next test is false for NIL anyway; the ccl-smoke label's load-time-value census books every possibly-NIL LOAD-TIME-VALUE in src/, test/ and tools/, so a new one is judged"
  :commits ()
  :decisions (2433)
  :upstream (:implementation "CCL" :lesson "COMPILE-FILE (Clozure CL 1.14, darwinx8664) compiles a bare truth test of a LOAD-TIME-VALUE form, or of a variable bound to one, as if the value were non-NIL: (defun f () (let ((v (load-time-value (find-symbol \"NO-SUCH\" \"CL-USER\")))) (when v (funcall v)) :reached)) compiled and loaded signals a TYPE-ERROR calling NIL; loaded from source it returns :REACHED. (functionp v) is compiled correctly.")
  :found-by "internal record of 2026-12-12 (the shim walk's front 12), internal record of 2026-12-12")

 (:id "named-hash-table-test-in-make-hash-table"
  :project "cl-xml-vocabularies"
  :question "Does CL:MAKE-HASH-TABLE accept, as :TEST, a symbol naming a test the code defined itself (sb-ext:define-hash-table-test / host:define-hash-table-test)?"
  :answers (("SBCL 2.6.9" "yes: DEFINE-HASH-TABLE-TEST registers the name with its hash function")
            ("CCL 1.14 x86-64" "no: CCL's MAKE-HASH-TABLE takes such a test only with its :HASH-FUNCTION; host:make-hash-table* passes it, a bare MAKE-HASH-TABLE signals"))
  :arbiter "ANSI CL MAKE-HASH-TABLE: :TEST is one of EQ, EQL, EQUAL, EQUALP; a named test is an extension of each implementation"
  :more-correct "neither: our code leaned on SBCL's extension past the facade"
  :kind :our-reliance
  :resolution "src/xdm-map/protocol.lisp %builder-add makes its table through host:make-hash-table*, as every other named-test table does; on SBCL its compiler macro writes the same MAKE-HASH-TABLE call. Found by the ccl-smoke cells: every map past the small builder (8 entries) was refused on CCL"
  :commits ()
  :decisions (2409 2433)
  :upstream nil
  :found-by "internal record of 2026-12-12 (the ccl-smoke cells 54-56)")

 (:id "after-gc-hooks-when"
  :project "cl-xml-vocabularies"
  :question "When do the functions on the after-collection hook list (host:*after-gc-hooks*) run?"
  :answers (("SBCL 2.6.9" "after every collection, nursery ones included, on the finalizer thread a few milliseconds later (internal record of 2026-11-24 F2)")
            ("CCL 1.14 x86-64" "after each FULL collection only (CCL's post-GC hook; after an ephemeral one only when the image enables it, which the engine does not), from CCL's housekeeping a little later"))
  :arbiter "none: an extension each implementation defines"
  :more-correct :undecided
  :kind :host-quality
  :resolution "host:*after-gc-hooks* runs its list from one CCL post-GC hook; the host guard's recorded level is staler between full collections on CCL, and the guard still makes its own full collection before it refuses (decision of 2026-11-24), so no refusal rests on the stale reading"
  :commits ()
  :decisions (2433)
  :upstream nil
  :found-by "internal record of 2026-12-12 (probe/host-probe-ccl.log)")

 (:id "ccl-arm64-store-value"
  :project "cl-xml-vocabularies"
  :question "What is the value of (SETF (AREF V I) X), V a specialised vector, when that value is itself the new value of another specialised store — directly, as an IF arm, or as the last pair of a multi-place SETF?"
  :answers (("SBCL 2.6.9 arm64" "X")
            ("CCL 1.14 x86-64 (dx86cl64)" "X at the engine's sites (they go through host:setf-value; ccl-smoke 73 of 73 on the x86-64 Intel Mac, internal record of 2026-12-12). Standalone, the defect is x86-64's too (internal record of 2026-12-12 found it in X862-TARGET-REG-FOR-ASET; internal record of 2026-12-13 ran internal record of 2026-12-12's 65-cell matrix, each cell a fresh dx86cl64):48 cells X; a memory fault the handler cannot catch (INVALID-MEMORY-ACCESS reading #x-8) for 6 equal or widening pairs ((signed-byte 32) into (signed-byte 32), (signed-byte 16) into (signed-byte 32) and (signed-byte 16), (signed-byte 64) into (signed-byte 64), double-float into double-float); a signalled error whose own report fails (`Error reporting error') for 9 ((unsigned-byte 8) into every integer type but fixnum and T, (unsigned-byte 32) into (unsigned-byte 32), (signed-byte 64) and (unsigned-byte 64), (unsigned-byte 64) into (unsigned-byte 64)); a SILENT 0 for 2 ((signed-byte 32) and (signed-byte 16) into (signed-byte 64)). The smallest repro, (setf (aref w i) (setf (aref v i) (id 5))) with V and W (simple-array (signed-byte 32) (*)), faults; the value through a variable, and host:setf-value's expansion written out, give 5 (internal record of 2026-12-13/)")
            ("CCL master a150bf4b arm64, built from source (internal record of 2026-12-12)" "the same wrong answers as the 1.14 release")
            ("CCL 1.14 arm64 (darm64cl)" "by element-type pair: a bogus object (#<BOGUS object @ #x5> for 5), a false TYPE-ERROR (the range check compares the value's register with itself shifted), a memory fault (double-float into double-float), or a SILENT 0 ((unsigned-byte 8) into (signed-byte 32)); at every optimize policy tried (safety 0, debug 3, speed 0). A store whose new value is a variable's is right (internal record of 2026-12-12, shapes-darm64cl.txt)"))
  :arbiter "ANSI CL SETF (5.1.2): the value of SETF is the value of its last new-value form; AREF's SETF stores it"
  :more-correct "SBCL's: the value stored"
  :kind :host-defect
  :resolution "host:setf-value, a SETF whose value the caller uses: CL:SETF on SBCL (the site's own form, SBCL's disassembly unchanged: internal record of 2026-12-12 identity), and on CCL the last place stored through its SETF expansion's store variable, which is returned. The two sites the engine's parse reached (SCAFFOLD-INTERN-NAMES' inline %NAME-PAIR-SYMBOL-ID and %INTERN-NAME-SLICE) go through it; the ccl-smoke label's store-value census books every site of the shape in src/, test/ and tools/, so a new one is judged. CCL's source was read, not changed: ARM642-TARGET-REG-FOR-ASET (compiler/ARM64/arm642.lisp) reuses the outer store's register but drops its class and mode, so the inner store's value lands unboxed; X862-TARGET-REG-FOR-ASET (compiler/X86/x862.lisp) has the same line since 2008, and the PPC and 32-bit ARM backends likely too. Adding :class vreg-class :mode vreg-mode fixed every case (an ARM64 master rebuild; an x86-64 runtime redefinition) (internal record of 2026-12-12). AN OPT-IN PATCH beside the default (internal record of 2026-12-13, decision of 2026-12-13): the system cl-xml-vocabularies/ccl-store-patch (src/host/ccl-store-patch.lisp, CCL-only, nothing depends on it), loaded in CCL before the engine compiles, recompiles ARM642- / X862-TARGET-REG-FOR-ASET from the source text the image's own source note records, with that one subform changed; refused by name unless the port, the revision (v1.14 or master a150bf4b), the lambda list and the text's length and FNV-1a hash match, and a no-op where a probe store is already right. STATUS: ARM64 tested (unpatched master and the 1.14 release: repro, shapes and the 65-pair matrix as the rebuilt master's, the repro's disassembly identical; on unpatched master ccl-smoke, ccl-qt3, ccl-qt3-full green with it on, with host:setf-value in place and with it reverted in a scratch run, where without the patch ccl-smoke is red, 67 cells); x86-64 tested on the x86-64 Intel Mac's 1.14 release (internal record of 2026-12-13): every check passes as written, and the repro, shapes, matrix and the repro's disassembly with it equal those of a copy of 1.14 rebuilt offline with the source fix (matrix 17 of 65 wrong without it, none with it); Clozure's ccl-tests fail the same 67 of 22,035 with and without it (two tests that crash 1.14 itself left out); the CCL labels are green with it, but on x86-64 also WITHOUT it with host:setf-value reverted: the engine's two sites' shapes compile right on x86-64 1.14 unpatched, so on that port the labels cannot see the defect. ON BY DEFAULT in internal record of 2026-12-13 (decisions of 2026-12-13, 2026-12-13, 2026-12-13), an OPT-IN again since internal record of 2026-12-14 (decision of 2026-12-14): /host no longer depends on cl-xml-vocabularies/ccl-store-patch, so loading the engine changes nothing in CCL's compiler; a user who wants the fix loads that system explicitly, and only then is its ';; CCL nested-store patch:' line printed (applied, not needed, or skipped and why); CCL_STORE_PATCH is retired. On a port or revision it was not tested on it is skipped, and a refusal on a tested one is a note, not an error. The CCL children capture the compiler function the patch would replace before the engine loads and print PATCH absent when it is unchanged and the patch's package is not there; every CCL label checks it, anything else red. The engine's CCL labels are green with the patch not loaded on master a150bf4b and 1.14 arm64, and every FASL of cl-xml-vocabularies/impl compiled with the patch loaded is byte-identical to the one compiled without it (internal record of 2026-12-14 runs/fasl-compare-master.txt): the patch changes no code CCL makes of the engine, so leaving it out costs nothing. ccl-smoke's two store cells (the report's shape through host:setf-value, compiled in each image) answer 5 with the patch on or off; a bare inner SETF answers 0 or signals on master and 1.14 arm64 unpatched (internal record of 2026-12-13 runs/store-cells-falsifier.txt), so on x86-64 too a revert of the workaround with the patch off would be seen. The same file is the upstream report's load-time-patch.lisp. host:setf-value stays in place under it"
  :commits ()
  :decisions (2461)
  :upstream (:implementation "CCL" :lesson "On ARM64 and x86-64 (CCL 1.14 and master a150bf4b), (setf (aref w i) (setf (aref v i) x)) with V and W specialised integer or float vectors hands the inner store's value on in the wrong representation: TARGET-REG-FOR-ASET hands the inner store the outer store's register without its class and mode, so the value is unboxed in place (ARM64: sbfx imm0 imm0 #3 #32; cmp imm0 (imm0 lsl 3)), giving by element types on ARM64 a bogus object, a false TYPE-ERROR, a memory fault or a silent wrong integer, and on x86-64 (dx86cl64 1.14, internal record of 2026-12-13's 65-cell matrix) a memory fault, a signalled error whose own report fails, or a silent 0. A value bound to a variable first is stored right.")
  :found-by "internal record of 2026-12-12 (the ccl-smoke label on the the Apple M4 Max machine gate, i438a)")

 (:id "ccl-arm64-split-lisp-stack"
  :project "cl-xml-vocabularies"
  :question "Which stack runs out first under deep Lisp recursion, and does the stack headroom check (host:current-sp less host:current-thread-offset-sap's soft limit) read it?"
  :answers (("SBCL 2.6.9" "one control stack holds every frame; the headroom is read from it, and a million-deep XPath recursion is refused XPDY0130")
            ("CCL 1.14 x86-64" "every Lisp frame on the value stack, where the frame pointer lies; internal record of 2026-12-12 reads that area, and the recursion is refused XPDY0130")
            ("CCL 1.14 arm64, before internal record of 2026-12-12" "a frame split: its return address on the control stack, where the frame pointer lies, its values on the value stack; the check read the control stack (2.3 MB of room at the top) while the VALUE stack overflowed (`Stack overflow on value stack'), so the recursion ended in STACK-OVERFLOW-CONDITION, not XPDY0130"))
  :arbiter "XPath 3.1 §2.3.1 (an implementation's limit is err:XPDY0130) and the engine's own contract (*RECURSION-STACK-RESERVE*: refuse by name before the stack runs out)"
  :more-correct "the refusal, XPDY0130, on every host"
  :kind :our-bug
  :resolution "internal record of 2026-12-12: CCL's host:current-sp, on ARM64 (#+arm64) where the frame pointer is not in the value stack, answers the control stack's soft limit plus the SMALLER of the two stacks' room, so the engine's unchanged headroom is that of whichever stack runs out first; x86-64's answer is unchanged (the frame pointer, its area the value stack). ccl-smoke cell 63 refused XPDY0130 on darm64cl"
  :commits ()
  :decisions ()
  :upstream nil
  :found-by "internal record of 2026-12-12 (ccl-smoke cell 63 on darm64cl)")

 (:id "sxhash-short-strings"
  :project "cl-xml-vocabularies"
  :question "Does SXHASH of a short string spread (so an EQUAL-like table keyed by many short strings stays flat)? (the XDM map's key hash, SAME-KEY-HASH, is SXHASH of the canonical key)"
  :answers (("SBCL 2.6.9 x86-64" "yes: 421,875 three-character strings (each character 48-122) give 421,875 distinct values; a same-key table of 16,000 of them fills in under 0.01 s")
            ("CCL 1.14 x86-64" "no: the same strings give 77,824 distinct values; 2,000 / 4,000 / 8,000 / 16,000 keys fill in 0.02 / 0.09 / 0.31 / 1.73 s, about 5.6 times a doubling; QT3's same-key-023 (a map of all 421,875) does not finish"))
  :arbiter "ANSI CL SXHASH (only EQUAL-consistency is required; the quality is the implementation's)"
  :more-correct "both conform; SBCL's is the better hash"
  :kind :host-quality
  :resolution "internal record of 2026-12-12: the map key's hash is host:equal-hash of the canonical key: SXHASH on SBCL (a compiler macro: SAME-KEY-HASH compiles as before, base against new), on CCL FNV-1a over every character of a string and every element of a short list, then mixed. CCL: the 421,875 keys take 421,875 values, as strings and as (:qname NS LOCAL) lists; 16,000 fill in 0.02 s (was 1.73 s), all 421,875 in 0.8 s; op/same-key.xml ends, 28 of 28 in 42.9 s, as SBCL's"
  :commits ()
  :decisions (2433)
  :upstream (:implementation "Clozure CL" :lesson "SXHASH of short strings collides heavily: 421,875 distinct three-character strings take 77,824 values, so a hash table keyed by them degrades towards a list (filling 16,000 keys: 1.7 s, growing ~5.6x per doubling).")
  :found-by "internal record of 2026-12-12 (probe/widen-part1.log op/same-key.xml; probe/map-doc-ccl.log, map-doc-sbcl.log)")

 (:id "wild-character-in-a-constructed-name"
  :project "cl-xml-vocabularies"
  :question "Is a pathname whose name, built from a string (ASDF:SYSTEM-RELATIVE-PATHNAME of \"data/cldr/rbnf/@*!+%.xml\"), holds a `*' wild, so that PROBE-FILE refuses it?"
  :answers (("SBCL 2.6.9 x86-64" "PROBE-FILE answers NIL (no such file): fn:format-integer(11, 'Ww', '@*!+%') falls back to English and answers 'Eleven' (QT3 format-integer-063 passes)")
            ("CCL 1.14 x86-64" "PROBE-FILE signals `Inappropriate use of wild pathname': format-integer-063 raises"))
  :arbiter "ANSI CL 19.2.2.3 (a component's wildcard characters are the implementation's) and F&O 3.1 §4.6.1 (an unknown language falls back; the call is not an error, QT3 bug 20663)"
  :more-correct "the fallback (SBCL's answer); the engine leaned on the host reading a `*' literally"
  :kind :our-reliance
  :resolution "internal record of 2026-12-12: RBNF-LOCALE answers NIL for a lang with any character but an ASCII letter or digit, `-' or `_', before it becomes a file name (F&O 3.1 §4.6.1: an invalid $lang is formatted in the default language). SBCL's answers unchanged: 13 langs and 909 cases of the map and format sets, base against new in one image (probe/sbcl-ab.log)"
  :commits ()
  :decisions (2433)
  :upstream nil
  :found-by "internal record of 2026-12-12 (probe/widen-part1.log, sets-ccl.log)")

 (:id "function-of-an-undefined-name"
  :project "cl-xml-vocabularies"
  :question "Does (mapcar #'NAME LIST) signal when NAME names no function and LIST is empty?"
  :answers (("SBCL 2.6.9 x86-64" "no: the call is made per element, and there is none")
            ("CCL 1.14 x86-64" "yes: #'NAME is resolved at once, UNDEFINED-FUNCTION"))
  :arbiter "ANSI CL 3.1.2.1.2.4 / FUNCTION: the consequences of FUNCTION of an undefined name are undefined"
  :more-correct "neither: the name was wrong (the QT3 driver's CL-XML-VOCABULARIES/FN::|doc| for fn:doc)"
  :kind :our-bug
  :resolution "internal record of 2026-12-12: the driver names fn:|doc|; fn/collection.xml agrees case for case on both"
  :commits ()
  :decisions (2433)
  :upstream nil
  :found-by "internal record of 2026-12-12 (probe/sets-ccl.log)")

 (:id "log10-by-quotient-on-another-lisp"
  :project "cl-xml-vocabularies"
  :question "What does math:log10 answer for 1.0e3, 1.0e-3 and 2 on each Lisp?"
  :answers (("SBCL 2.6.9 x86-64" "3.0e0, -3.0e0, 0.3010299956639812e0 (libm's log10 through host:%log10)")
            ("CCL 1.14 x86-64, before internal record of 2026-12-12" "2.9999999999999996e0, -2.9999999999999996e0, 0.30102999566398114e0: the engine's #-sbcl branch took CL:LOG's quotient though the CCL backend binds libm's log10"))
  :arbiter "F&O 3.1 §4.8.5 (IEEE 754-2008 log10) and its examples"
  :more-correct "libm's (SBCL's answer)"
  :kind :our-bug
  :resolution "internal record of 2026-12-12: %BASE-10-LOG asks host:%log10 on every Lisp; QT3 fo-test-math-log10-003..005 agree"
  :commits ()
  :decisions (2433)
  :upstream nil
  :found-by "internal record of 2026-12-12 (probe/widen-part2.log)")

 (:id "finalize-inheritance-of-a-structure-class"
  :project "heddle"
  :question "Does FINALIZE-INHERITANCE accept a STRUCTURE-CLASS? heddle's WITH-RANGE-CAPTURES :SLOTS-OF called it on every class before reading its slots, and the engine's xs:date reader (src/xpath-stream/typed-delivery.lisp) names DT::XPATH-DATE, a structure."
  :answers (("SBCL 2.6.9 arm64" "yes, as a no-op; CLASS-FINALIZED-P is T before and after. (On a finalized standard class it does the work again: 20,000 :SLOTS-OF expansions 136 ms, 23 ms without the call.)")
            ("CCL 1.14 arm64" "no: NO-APPLICABLE-METHOD-EXISTS; CLASS-FINALIZED-P is T and CLASS-SLOTS answers the slots by name (an :include's first). cl-xml-vocabularies/xpath-stream stopped there, the last of the 54 systems on CCL"))
  :arbiter "AMOP: FINALIZE-INHERITANCE's methods are specified for STANDARD-CLASS and FUNCALLABLE-STANDARD-CLASS (and FORWARD-REFERENCED-CLASS, an error); a STRUCTURE-CLASS is outside it, and CLASS-FINALIZED-P is the question to ask first"
  :more-correct "neither is wrong; our code relied on SBCL's extra method"
  :kind :our-reliance
  :resolution "internal record of 2026-12-12 (decision of 2026-12-12): heddle finalizes only a class CLASS-FINALIZED-P says is not yet (host:class-finalized-p), so a structure is never handed to it; TEST-SLOTS-OF, red on CCL at cc753ed (3 of 7), green on both; /xpath-stream loads on CCL, 54 of 54 (probe/census-ccl-fix.txt)"
  :commits (("heddle" "517b8a5"))
  :decisions (2435)
  :upstream nil
  :found-by "internal record of 2026-12-12 (the /xpath-stream stop), internal record of 2026-12-12 R4, internal record of 2026-12-12 (probe/struct-class-*.log)")

 (:id "ccl-thread-private-streams"
  :project "cl-xml-vocabularies"
  :question "May a thread read and close a file stream another thread opened and has read from? (The streaming parse opens its window and reads its head in the caller's thread; its producer thread reads the rest and closes it.)"
  :answers (("SBCL 2.6.9 x86-64" "yes: a byte read in the opening thread, then READ-BYTE and CLOSE in another, :READ-AND-CLOSED (internal record of 2026-12-13)")
            ("CCL 1.14 x86-64 (dx86cl64)" "no, by default: OPEN's :SHARING :PRIVATE binds the stream to the first thread that does I/O on it, and another thread's read or close signals SIMPLE-ERROR `Stream ... is private to ...'; opened and first read by the other thread it works; with :SHARING :LOCK every case works (repro-dx86cl64.txt). In the XSLT 3.0 suite the producer's error, in a thread with no handler, ended the image at the first streamed source (disable-output-escaping doe08.xml)"))
  :arbiter "ANSI CL says nothing of threads; CCL documents :SHARING on OPEN (:PRIVATE the default, :LOCK, :EXTERNAL)"
  :more-correct "neither is wrong; our code relied on SBCL's streams belonging to no thread"
  :kind :our-reliance
  :resolution "internal record of 2026-12-13: host:open-shared, OPEN for a stream another thread uses: CL:OPEN on SBCL (a compiler macro writes the site's OPEN call), OPEN :SHARING :LOCK on CCL. %WINDOW-READER (src/dom/scaffold.lisp), the streaming window's file, opens through it"
  :commits ()
  :decisions (2445)
  :upstream nil
  :found-by "internal record of 2026-12-13 (the XSLT 3.0 suite's first cold CCL run, full/ccl-first-private-stream.log)")

 (:id "ccl-no-posix-environ"
  :project "cl-xml-vocabularies"
  :question "What is the list of the process's environment variables? (fn:available-environment-variables)"
  :answers (("SBCL 2.6.9" "SB-EXT:POSIX-ENVIRON: every NAME=VALUE entry, decoded as UTF-8")
            ("CCL 1.14 x86-64 (dx86cl64)" "no such function; the engine read #+sbcl POSIX-ENVIRON, #-sbcl NIL, so fn:available-environment-variables was empty while fn:environment-variable('USER') had a value (XSLT 3.0 function-1501, function-1601). C's environ is there (FOREIGN-SYMBOL-ADDRESS \"environ\"): 38 entries, UTF-8 decoded by CCL::%GET-UTF-8-CSTRING"))
  :arbiter "F&O 3.1 §14.6.7-8: the names fn:available-environment-variables lists are those fn:environment-variable answers for"
  :more-correct "the process's names, on every host"
  :kind :our-reliance
  :resolution "internal record of 2026-12-13: host:posix-environ, SB-EXT:POSIX-ENVIRON on SBCL (a compiler macro writes the call its site wrote), C's environ decoded as UTF-8 on CCL; fn:available-environment-variables asks it, with no reader conditional"
  :commits ()
  :decisions (2445)
  :upstream nil
  :found-by "internal record of 2026-12-13 (the XSLT 3.0 suite on CCL: function-1501, function-1601)")

 (:id "ccl-getenv-latin-1"
  :project "cl-xml-vocabularies"
  :question "How does the host decode a non-ASCII environment variable's value? (uiop:getenv, fn:environment-variable)"
  :answers (("SBCL 2.6.9" "as UTF-8: PLAN1074=é£x reads \"é£x\"")
            ("CCL 1.14 x86-64 (dx86cl64)" "CCL:GETENV (uiop:getenv's on CCL) as Latin-1: the same value reads \"Ã©Â£x\"; C's environ decoded as UTF-8 reads \"é£x\" (internal record of 2026-12-13/)"))
  :arbiter "POSIX leaves an environment string's encoding to the locale; the engine's strings are Unicode, and every other text it reads it decodes as UTF-8 by default"
  :more-correct "SBCL's (UTF-8)"
  :kind :host-quality
  :resolution :open
  :commits ()
  :decisions ()
  :upstream (:implementation "Clozure CL" :lesson "CCL:GETENV decodes the value as Latin-1 (\"é£x\" in a UTF-8 environment reads \"Ã©Â£x\") while the rest of CCL's text defaults to UTF-8.")
  :found-by "internal record of 2026-12-13 (probing ccl-no-posix-environ); no W3C case reaches it")

 (:id "default-pathname-defaults"
  :project "cl-xml-vocabularies"
  :question "What is *DEFAULT-PATHNAME-DEFAULTS* when the image starts, and is a base built by merging with it absolute?"
  :answers (("SBCL 2.6.9" "the absolute directory the process started in (#P\"/private/tmp/\"); (merge-pathnames \"out/x.xml\" *default-pathname-defaults*) is absolute")
            ("CCL 1.14 x86-64 (dx86cl64)" "#P\"\" (CCL:CURRENT-DIRECTORY is the absolute one): the merge stays \"out/x.xml\". A file still opens relative to the process's directory, but a base URI built so is relative: XSLT 3.0 result-document-0102's secondary result had base URI \"out/second.xml\", not \".../out/second.xml\""))
  :arbiter "ANSI CL 19.2.2.4.3 leaves *DEFAULT-PATHNAME-DEFAULTS*'s initial value to the implementation; RFC 3986 §5.1 wants a base URI absolute"
  :more-correct "neither is wrong; our code took SBCL's value for the working directory"
  :kind :our-reliance
  :resolution "internal record of 2026-12-13: host:default-directory, the working directory as an absolute pathname: *DEFAULT-PATHNAME-DEFAULTS* on SBCL (a compiler macro writes the variable its site read), merged with CCL:CURRENT-DIRECTORY on CCL. The ten engine sites that read the variable as a base (src/xslt: %RESULT-DOCUMENT-BASE-URI, %COMPILE-STYLESHEET, %EFFECTIVE-BASE-DIRECTORY, %FN-TRANSFORM-STATIC-BASE, %STATIC-MODULE-ROOT, TRANSFORM, TRANSFORM-PREPARED, INSPECT-CONTEXTS, INVOKE-TEMPLATE-SCENARIO; src/xinclude RESOLVE-HREF-RELATIVE-TO) ask it; CANONICAL-PATH-STRING and EXPATH's WORKING-DIRECTORY already fell back to the cwd"
  :commits ()
  :decisions (2445)
  :upstream nil
  :found-by "internal record of 2026-12-13 (the XSLT 3.0 suite on CCL: result-document-0102)")

 (:id "ccl-weak-key-table-gc-race"
  :project "cl-xml-vocabularies"
  :question "Does a key-weak EQ hash table stay whole when another thread's allocation triggers a collection while this thread writes it?"
  :answers (("SBCL 2.6.9" "yes: the engine's key-weak EQ tables (every :WEAKNESS site is one) ran the whole XSLT 3.0 suite, a streaming producer thread allocating beside them")
            ("CCL 1.14 x86-64 (dx86cl64)" "no: one thread writing fresh conses into (make-hash-table :test 'eq :weak :key) while two threads only allocate signals SIMPLE-ERROR `Duplicate key: (N) in #<HASH-TABLE :TEST EQ ...>' from CCL::%LOCK-FREE-REHASH-IN-PLACE within seconds, 3 of 3 runs; with CCL's lock-free tables off, or :SHARED NIL, the same; with no other thread, or :WEAK :VALUE, or the ephemeral collector off (CCL:EGC NIL), OK; a strong table does not fail but 2,000,000 keys do not finish in 300 s (probe/weak-eq/variants*-dx86cl64.txt, repro-dx86cl64.txt). In the XSLT 3.0 suite the driver's key-weak memo met it as INVALID-MEMORY-OPERATION in CCL::EQ-HASH-FIND (si-document) and as a SIGBUS (sf-avg), at a different set each run, a streaming producer thread allocating"))
  :arbiter "CCL's own contract: a weak table drops entries whose key is otherwise unreachable and is otherwise a hash table; a collection may not leave it holding one key twice"
  :more-correct "SBCL's"
  :kind :host-defect
  :resolution "internal record of 2026-12-13: CCL's host:make-hash-table* turns CCL's EPHEMERAL collector off (CCL:EGC NIL, %EPHEMERAL-GC-OFF) when it makes its first key-weak table; the table stays key-weak. The repro with the ephemeral collector off: OK 3 of 3, and quick (probe/weak-eq/repro-dx86cl64.txt). Tried first and withdrawn: no key-weak table on CCL (:KEY strong): no fault, but the suite's sets ran eleven times slower (merge 11.6 s -> 469 s, evaluate 64 s -> 383 s; every collection rehashes a large EQ table by address), so cases timed out (full/ccl-strong-tables-stopped.log). heddle's own host:make-hash-table* (its *PROVIDED-FOLD-TABLES*) makes a key-weak table without turning the collector off; once the engine has loaded, the collector is off for it too (a heddle follow-up). internal record of 2026-12-13: the race is in the C kernel's ephemeral GC, fixed in CCL master 9c461d88 (issue #708), in no release; arm64 1.14 races too. internal record of 2026-12-13 (decision of 2026-12-13): the rule is the KERNEL's: %EPHEMERAL-GC-OFF reads the running kernel's revision (the C global kernel_vc_revision) and turns the collector off only where it is not known to carry the fix — known: a clean v1.14-137-ga150bf4b (master a150bf4b, the reference CCL) or a clean release tag after 1.14; a -dirty or unknown kernel, and 1.14, are treated as unfixed. It asks CCL:EGC-ENABLED-P, not EGC-ACTIVE-P. *KERNEL-WEAK-FIX* ($CCL_KERNEL_WEAK_FIX=1 or 0) overrides. One ';; cl-xml-vocabularies: CCL's ephemeral collector ...' line on *ERROR-OUTPUT* says which. Measured: on master every CCL label green with the collector on at the end of each child (EGC on), with the patch on and off; on 1.14 arm64 ccl-smoke green with it off. heddle's matching change is written, not applied"
  :commits ()
  :decisions (2445)
  :upstream (:implementation "Clozure CL" :lesson "On x86-64 (dx86cl64 1.14, macOS 12), a key-weak EQ hash table written by one thread while other threads allocate is corrupted: puthash's in-place rehash signals `Duplicate key', and later lookups fault (INVALID-MEMORY-OPERATION in EQ-HASH-FIND, or SIGBUS). Value-weak tables survive the same load, and so does the key-weak one with the ephemeral collector off (EGC NIL); it reproduces with lock-free tables off and with :SHARED NIL. Repro: 2,000,000 (setf (gethash (list i) table) i) beside two threads looping (make-array (random 64)).")
  :found-by "internal record of 2026-12-13 (the XSLT 3.0 suite on CCL: full/ccl-second-bus-error.log, full/ccl-rest.log; probe/weak-eq/)"))

