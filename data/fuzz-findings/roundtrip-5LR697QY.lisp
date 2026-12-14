;;;; fuzz finding — roundtrip
;;;;
;;;; Provenance: seed 53, SBCL 2.6.7, generator version 1.
;;;; A seeded random state is reproducible within an SBCL
;;;; version, not across one — so the IR below, not the
;;;; seed, is what REPLAY-LEDGER replays.
;;;; Promoted 2.6.7: replay class roundtrip -> both-refused-uncoded.
;;;; Fixed by item 4: the lexer no longer forces the wildcard :STAR after `?`, so an occurrence indicator followed by `*` parses as type-then-multiply. Both processors now refuse these two on TYPE rather than syntax, which is the agreement the scope predicted.
;;;; Held per backend 2.6.9: java (Saxon-HE for Java HE 13.0) replays both-refused; the one expectation both-refused-uncoded stays for every backend without a row.
;;;; internal record of 2026-11-21, decision of 2026-11-20(a): this backend answers the entry otherwise than the SaxonC-HE 12.9 binding (internal record of 2026-11-20 s2-fuzz-arms.txt); the row is its own answer.

(:BACKEND-EXPECTED
 ((:BACKEND :JAVA :VERSION "Saxon-HE for Java HE 13.0" :CLASS
   :BOTH-REFUSED))
 :EXPECTED-CLASS :BOTH-REFUSED-UNCODED :CLASS :ROUNDTRIP :TEXT
 "'a' castable as xs:integer? * (false() castable as xs:boolean? mod zero-or-one(-2))"
 :IR
 (:*
  (:CASTABLE (:LITERAL "a")
   (:SINGLE-TYPE (:ATOMIC-TYPE "xs" "integer") :OPTIONAL))
  (:MOD
   (:CASTABLE ("false")
    (:SINGLE-TYPE (:ATOMIC-TYPE "xs" "boolean") :OPTIONAL))
   ("zero-or-one" (:NEG (:NUMBER 2)))))
 :SEED 53 :GENERATOR-VERSION 1 :SBCL "2.6.7" :EVIDENCE
 (:DETAIL
  (:REPARSE-ERROR
   "[XPST0003] XPath parse error: Unexpected terminal :STAR (value :STAR). Expected one of: (:COMMA
                                                                                         :OR
                                                                                         :AND
                                                                                         :>>
                                                                                         :<<
                                                                                         :IS
                                                                                         :GE
                                                                                         :GT
                                                                                         :LE
                                                                                         :LT
                                                                                         :NE
                                                                                         :EQ
                                                                                         :>=
                                                                                         :>
                                                                                         :<=
                                                                                         :<
                                                                                         :!=
                                                                                         :=
                                                                                         :CONCAT-OP
                                                                                         :TO
                                                                                         :-
                                                                                         :+
                                                                                         :MOD
                                                                                         :IDIV
                                                                                         :DIV
                                                                                         :MULTIPLY
                                                                                         :PIPE
                                                                                         :UNION
                                                                                         :EXCEPT
                                                                                         :INTERSECT
                                                                                         :INSTANCE-OF
                                                                                         :TREAT
                                                                                         NIL
                                                                                         :RPAREN
                                                                                         :RETURN
                                                                                         :SATISFIES
                                                                                         :ELSE
                                                                                         :RBRACKET
                                                                                         :COLON
                                                                                         :RBRACE
                                                                                         :CASTABLE) in: 'a' castable as xs:integer? * (false() castable as xs:boolean? mod zero-or-one(-2))"
   "'a' castable as xs:integer? * (false() castable as xs:boolean? mod zero-or-one(-2))")))
