;;;; data/name-grammar.sexp — the DECLARED NAME GRAMMAR (decision 675,
;;;; internal record plan-0412): internal record plan-0403's draft, adopted, with David's four answers. A
;;;; read-only ABILITY for instruments: it never changes how CL reads, interns
;;;; or compares a name, and nothing in src/ is renamed by it. It declares the
;;;; conventions src/'s names already use, so an instrument can parse a name
;;;; instead of grepping it. Read by tools/name-grammar.lisp, whose label
;;;; (`name-grammar', decision 676) checks this file when it loads it — one
;;;; form, every key present, every declared head grounded in files that
;;;; exist — and REPORTS, never fails on, a new name it does not read as
;;;; regular.
;;;;
;;;; A NAME is a symbol's name. It is read in four layers, outermost first:
;;;;   SCOPE   a marker around or before the stem (*x*, +x+, %x, %%x);
;;;;   ROLE    an affix naming what the definition is (make-, with-, -p);
;;;;   DOMAIN  a leading segment naming a package or subsystem (xpath-, dtd-);
;;;;   WORDS   the stem's segments, read as SUBJECT (a type), VERB and ASPECT
;;;;           (a version, a variant), in one of the declared SHAPES.
;;;; The SUBJECT and DOMAIN lexicons are READ from the tree (the classes and
;;;; structures and their conc-names; the packages' names and nicknames and
;;;; the src/ directories) and EXTENDED by the heads declared below.

(:name-grammar
 :status :adopted
 :decisions (675 676)
 :plan "plan-0412"
 :drafted-by "plan-0403"
 :separator "-"

 ;; SCOPE: a marker, the roles it is declared for, and the roles a competing
 ;; spelling of the same marker is seen on.
 :scope ((:special  :around "*" :roles (:variable :parameter))
         (:constant :around "+" :roles (:constant :parameter))
         (:internal :before "%%" :roles (:function :macro :generic :method :structure
                                         :class :condition :type :accessor))
         (:internal :before "%" :roles (:function :macro :generic :method :structure
                                        :class :condition :type :accessor
                                        :constructor :predicate :copier)))
 ;; the marker each variable-like role is EXPECTED to carry; a parameter
 ;; carries either (+x+ for a value never rebound, *x* for one rebound) — the
 ;; competing pair the census counts
 :scope-expected ((:variable :special) (:parameter :special :constant)
                  (:constant :constant))

 ;; ANSWER (a), decision 675: a defparameter names one of two ROLES, and its
 ;; marker says which — +x+ a value never rebound, *x* one a caller rebinds.
 ;; A spelling cannot check the role; a census can, where a binding form is
 ;; seen: a +x+ parameter bound by one of :rebinding-operators anywhere in
 ;; src/ or tools/ is spelled against its role, and a *x* one bound by none
 ;; is too (or is rebound only by SETF). REPORTED, never renamed
 ;; (internal record plan-0412 (instruments/bindings.lisp)).
 ;;
 ;; DECISION 708 (internal record plan-0437): a THIRD role, TUNABLE — a *x* special that is
 ;; SET (by one of :setting-operators, or a defparameter re-evaluated: the
 ;; same symbol defined a second time) but never rebound is spelled
 ;; correctly as a tunable. Each role's spelling is :role-spelling's; how a
 ;; defparameter's bindings class it is :binding-classes, the first class
 ;; whose :when holds — :bound (a :rebinding-operators form in
 ;; :rebinding-scope binds it, or a :rebinding-tables list names it), :set,
 ;; :defined-again, :read (any other spelling of the symbol, a string equal
 ;; to its name among them), :otherwise. A binding is the SYMBOL's: a name
 ;; defined in two packages is two symbols, an unqualified spelling the
 ;; symbol of the file's package (internal record plan-0437 S1: four such names). A class
 ;; whose :role is :none names no role (a dead definition). REPORTED, never
 ;; renamed (tools/name-grammar.lisp, PARAMETER-ROLES).
 :parameter-roles ((:constant "a value never rebound")
                   (:special "a value a caller rebinds")
                   (:tunable "a value set (SETF, SETQ, a defparameter re-evaluated) but never rebound"))
 :role-spelling ((:constant :constant) (:special :special) (:tunable :special))
 :rebinding-operators ("LET" "LET*" "PROGV")
 :rebinding-scope ("src/" "tools/")
 ;; a list a PROGV binds BY NAME (FILE VARIABLE): the strings it holds
 :rebinding-tables (("src/dom/engine-scope.lisp" "*ENGINE-SCOPE-SPECIALS*"))
 ;; operator and the argument it sets: every other one from the first
 ;; (:pairs), the Nth, or each symbol of the first (:list)
 :setting-operators (("SETF" :pairs) ("SETQ" :pairs) ("PSETF" :pairs) ("PSETQ" :pairs)
                     ("INCF" 0) ("DECF" 0) ("POP" 0) ("PUSH" 1) ("PUSHNEW" 1)
                     ("MULTIPLE-VALUE-SETQ" :list))
 :binding-classes ((:rebound :role :special :when (:bound))
                   (:tunable :role :tunable :when (:set :defined-again :host-tunable))
                   (:constant-in-fact :role :constant :when (:read))
                   (:dead :role :none :when (:otherwise)))
 ;; DECISION 780 (internal record plan-0484). (a) HOST TUNABLES: a special a HOST sets — by
 ;; re-evaluating its defparameter, or binding it around a call into the
 ;; engine — and nothing in the tree sets, is a tunable by declaration: the
 ;; class predicate :host-tunable holds for each symbol listed here, named by
 ;; its NAME and the FILE src/ defines it in (a bare name defined in two
 ;; packages is two symbols). The list is the specials census's role
 ;; `configuration' (docs/specials-census.md, tools/specials-census.lisp's
 ;; *ROLES*) for the *x* defparameters no form in src/ or tools/ sets or
 ;; rebinds (internal record plan-0437 S1: 10); a symbol outside the census's directories
 ;; says so in :joined. The label is red on an entry src/ does not define.
 :host-tunables
 ((:name "*DTD-EXPANSION-LIMIT*" :file "src/dom/dtd.lisp")
  (:name "*STREAM-QUEUE-CAPACITY*" :file "src/dom/stream-source.lisp")
  (:name "*STREAM-PRODUCER-TIMEOUT*" :file "src/dom/stream-source.lisp")
  (:name "*STREAM-WINDOW-OCTETS*" :file "src/dom/scaffold.lisp")
  (:name "*TEMPLATE-CALL-MAX-DEPTH*" :file "src/xslt/instructions.lisp")
  (:name "*XSL-FUNCTION-MAX-DEPTH*" :file "src/xslt/instructions.lisp")
  (:name "*RECURSION-STACK-RESERVE*" :file "src/dom/engine-scope.lisp")
  (:name "*DEFAULT-IMPLICIT-TIMEZONE-MINUTES*" :file "src/fn/datetime.lisp")
  (:name "*HOST-LANGUAGE-ID-RULE*" :file "src/fn/context.lisp")
  (:name "*HOST-LANGUAGE-ID-RULE*" :file "src/xpointer/id-source.lisp"
   :joined "by name: src/xpointer is outside the census's seven directories; the xpointer package exports it as the same host setting"))
 ;; (b) TEST/ IS ITS OWN HEADING: a binding read in :test-rebinding-scope is
 ;; REPORTED as test-rebound beside the class, never as :bound — a test's LET
 ;; is a test pinning a setting, not a caller of the engine rebinding it.
 :test-rebinding-scope ("test/")
 ;; (c) A SETTING WHOSE VALUE IS USED IS A READ: one of
 ;; :value-reading-operators (a member of :setting-operators) whose form's
 ;; parent is one of :value-using-parents — the code DOM's element for a
 ;; place whose value is taken: a call's argument, a binding's init, an
 ;; if's or a cond clause's test, an and/or operand — reads the symbol it
 ;; sets as well as setting it. A statement (a progn, when, loop or body
 ;; form) only sets.
 :value-reading-operators ("INCF" "DECF")
 :value-using-parents ("call" "binding" "test" "and" "or" "keyform")

 ;; ROLE AFFIXES, longest first within each list. A prefix is a whole leading
 ;; segment run; a suffix a whole trailing one, but for :predicate-bare, the
 ;; CL spelling (stringp) — a P glued to a last segment whose rest is a word
 ;; the names use elsewhere.
 :role-prefixes (("MAKE" :constructor) ("COPY" :copier) ("WITH" :context)
                 ("DEFINE" :definer) ("ENSURE" :ensurer) ("DO" :iterator)
                 ("MAP" :mapper) ("EMIT" :emitter) ("PARSE" :parser)
                 ("READ" :reader) ("WRITE" :writer) ("PRINT" :printer)
                 ("CHECK" :checker) ("VALIDATE" :checker) ("REQUIRE" :checker)
                 ("REFUSE" :refuser) ("FIND" :lookup) ("LOOKUP" :lookup)
                 ("GET" :lookup) ("REGISTER" :registrar) ("TEST" :test)
                 ("COMPILE" :compiler) ("EVAL" :evaluator) ("EVALUATE" :evaluator)
                 ("APPLY" :applier) ("RESOLVE" :resolver) ("BUILD" :builder))
 :role-suffixes (("P" :predicate) ("OF" :accessor-of))
 :predicate-bare t

 ;; VERBS: the closed lexicon of verbs a segment is read as. Some are also
 ;; nouns (MAP, LIST, INDEX, SET, RECORD, NOTE, MATCH, CAST, CALL, TEST): a
 ;; segment in both lexicons is a SUBJECT where the subject lexicon matches,
 ;; and the census counts the ambiguity.
 :verbs ("ADD" "ADVANCE" "ALLOCATE" "ANALYSE" "ANALYZE" "ANNOTATE" "APPEND" "APPLY"
         "ASSERT" "ASSIGN" "ATTACH" "BIND" "BUILD" "CACHE" "CALL" "CANONICALISE"
         "CANONICALIZE" "CAST" "CHECK" "CLASSIFY" "CLEAR" "CLOSE" "COERCE" "COLLECT"
         "COMBINE" "COMPARE" "COMPILE" "COMPOSE" "COMPUTE" "CONCAT" "CONSUME" "CONVERT"
         "COPY" "COUNT" "CREATE" "DECLARE" "DECODE" "DEFINE" "DELETE" "DERIVE"
         "DESCRIBE" "DETECT" "DISPATCH" "DO" "DROP" "DUMP" "EMIT" "ENCODE" "ENSURE"
         "ENTER" "ENUMERATE" "ESCAPE" "EVAL" "EVALUATE" "EXEC" "EXECUTE" "EXPAND"
         "EXPECT" "EXPORT" "EXTEND" "EXTRACT" "FETCH" "FILL" "FILTER" "FIND"
         "FINISH" "FIX" "FLATTEN" "FLUSH" "FOLD" "FORMAT" "GATHER" "GENERATE" "GET"
         "GROUP" "HANDLE" "HARVEST" "HASH" "IMPORT" "INFER" "INIT" "INITIALISE"
         "INITIALIZE" "INLINE" "INSERT" "INSTALL" "INTERN" "INVOKE" "ITERATE" "JOIN"
         "KEEP" "LEX" "LIFT" "LINK" "LOAD" "LOOKUP" "LOWER" "MAKE" "MAP" "MARK"
         "MATCH" "MERGE" "MOVE" "NORMALISE" "NORMALIZE" "NOTE" "OPEN" "OUTPUT"
         "PARSE" "PEEK" "POP" "POPULATE" "PREPARE" "PRINT" "PROCESS" "PROMOTE"
         "PUSH" "PUT" "QUERY" "QUOTE" "READ" "REBIND" "RECORD" "REDUCE" "REFUSE"
         "REGISTER" "REJECT" "RELEASE" "REMOVE" "RENDER" "REPLACE" "REPORT"
         "REQUIRE" "RESET" "RESOLVE" "RESTORE" "RETURN" "REWRITE" "ROUND" "RUN"
         "SAVE" "SCAN" "SEARCH" "SELECT" "SERIALISE" "SERIALIZE" "SET" "SHIFT"
         "SIGNAL" "SKIP" "SORT" "SPLICE" "SPLIT" "START" "STORE" "STRIP"
         "SUBSTITUTE" "SWAP" "TAKE" "TEST" "TOKENISE" "TOKENIZE" "TRACE"
         "TRANSFORM" "TRANSLATE" "TRAVERSE" "TRIM" "TRY" "UNWRAP" "UPDATE"
         "VALIDATE" "VISIT" "WALK" "WARN" "WRAP" "WRITE" "YIELD")

 ;; ASPECTS: trailing segments that qualify rather than name — a spec
 ;; version, a numbered variant, a strategy. Any all-digit segment is one.
 :aspects (:digits "AUX" "INTERNAL" "IMPL" "STRICT" "LAX" "FAST" "SLOW" "CACHED"
           "STAR" "ALIST" "PLIST" "LIST" "VECTOR" "TABLE" "1" "2")

 ;; SUBJECTS and DOMAINS: read from the image, not listed (see the header).
 ;; ANSWER (c), decision 675: a head segment that is a verb and also a
 ;; package nickname (PARSE, EVAL) reads as the VERB, never as the domain.
 :verb-over-nickname t

 :subjects (:type-graph-classes :defstruct-conc-names :declared-conc-names)
 :domains (:package-name-tails :package-local-nicknames :package-nicknames :src-directories
          :declared-domains)

 ;; ANSWER (d), decision 675: a define-* REGISTRATION — a definer call whose
 ;; name is not a symbol: a production by number and string, a spec rule's
 ;; keyword, an XQueryX element's string — is OUTSIDE the grammar: it follows
 ;; the specification's names, never parsed or reported. The operators the
 ;; census met (internal record plan-0412 S1, 1,572 forms at e14de9d6); a symbol-named form
 ;; of one of them is still a name. :none defines no name of its own (what
 ;; it generates is an image name).
 :outside
 (:rule :name-not-a-symbol
  :operators ("DEFINE-PRODUCTION" "DEFINE-PRODUCTION-40" "DEFINE-PRODUCTION-XPATH-31"
              "DEFINE-PRODUCTION-XPATH-40" "DEFINE-PRODUCTION-XSLT-PATTERNS-30"
              "DEFINE-PRODUCTION-XSLT-PATTERNS-40" "DEFINE-ACTION" "DEFINE-ACTION-40"
              "DEFINE-ACTION-XPATH-31" "DEFINE-SPEC-RULE" "DEFINE-SA-RULE"
              "DEFINE-VALIDATION-RULE" "DEFINE-XQX" "DEFINE-XQX-EMIT" "DEFINE-XQ-PRINT"
              "DEFINE-GRAMMAR-NOTE" "DEFINE-FINDING" "DEFINE-SORT-FINDING"
              "DEFINE-SORT-NOTE" "DEFINE-ORDERED-FACET" "DEF-PRIMITIVE" "DEF-DERIVED"
              "DEF-LIST-TYPE" "DEFREADTABLE" "DEFINE-XPATH-31-REGISTRATIONS"
              "DEFINE-HOME" "DEFINE-STATIC-ACCESSORS" "DEFINE-ENSURE"
              "DEFINE-BACKEND-REFUSALS")
  ;; DECISION 709 (internal record plan-0437): the SPEC-NAMED FUNCTION LIBRARIES are
  ;; registrations too — a name defined in the HOME of one of these
  ;; libraries follows its specification's spelling (fn:|parse-ietf-date|,
  ;; math:|atan2|), and is outside the grammar, never parsed. Declared by
  ;; NAMESPACE: the home is the package src/'s define-xml-vocabulary form
  ;; for that :uri names (its :full-name), read from source, and a name is
  ;; the home's when its definer's qualifier resolves there (the file
  ;; package's local nicknames, a vocabulary's global nickname). A library
  ;; the engine registers by the specification's names under NO namespace
  ;; gives :namespace :none, its :home (a package src/ defines) and :why.
  ;; internal record plan-0437 S1 found no definer homed in op:, xs:, xsi:, xml: or xsl:,
  ;; and the EXPath File and Binary modules intern their spec names at load
  ;; from implementations named FILE-... and BIN-... (no source form spells
  ;; them), so neither is declared.
  :libraries
  ((:namespace "http://www.w3.org/2005/xpath-functions"
    :spec "XPath and XQuery Functions and Operators (F&O 3.1, 4.0): fn:"
    :evidence "src/vocab/xpath-functions.lisp:9")
   (:namespace "http://www.w3.org/2005/xpath-functions/math"
    :spec "F&O 3.1, 4.0: the math: functions"
    :evidence "src/vocab/xpath-math.lisp:6")
   (:namespace "http://www.w3.org/2005/xpath-functions/array"
    :spec "F&O 3.1, 4.0: the array: functions"
    :evidence "src/vocab/xpath-array.lisp:6")
   (:namespace "http://www.w3.org/2005/xpath-functions/map"
    :spec "F&O 3.1, 4.0: the map: functions"
    :evidence "src/vocab/xpath-map.lisp:6")
   (:namespace :none :home "com.afluentlife.sparql-fn"
    :spec "SPARQL 1.1 Query Language: the builtin functions, by their surface names (str, isIRI, langMatches)"
    :evidence "src/sparql/eval/eval.lisp:1921"
    :why "the engine registers the builtins' package for the prefix `sparql' (+SPARQL-NAMESPACE-PACKAGES+; its `xsd' row, read by nothing, removed by internal record plan-0551), no namespace URI: `no namespace's home (no URI to register)'")))

 ;; ANSWER (b), decision 675: an abbreviation that names no type is REGULAR
 ;; only once DECLARED, as a conc-name (:as :conc-name, a subject: the
 ;; accessor prefix of one class) or a domain (:as :domain), each with what
 ;; it abbreviates as the code states it (:evidence, a file and line), and
 ;; the files it lives in: a declared head is read as such only in a name
 ;; defined in one of its :files. Every head of five or more names the draft
 ;; read as fitting nothing was examined at e14de9d6 (218 heads, 3,147 of
 ;; the 4,976 names; internal record plan-0412 S1): the abbreviations and subsystem heads
 ;; grounded in the code are declared here; one with two expansions in the
 ;; code is :undeclared, with why; an ordinary word with no one meaning is
 ;; :not-abbreviations (it needs a class or a conc-name, not a domain); a
 ;; lower-case head is a function library's name spelled as its
 ;; specification spells it (:spec-named-heads), not a question for (b).
 :domains-declared
 (
  (:head "STREAM" :as :domain :names 181
   :abbreviates "the streaming machinery (pull stream source over the scanner, stream-node, streamability typing)"
   :evidence "src/dom/stream-source.lisp:1"
   :files ("src/dom/dtd-stream.lisp" "src/dom/scaffold.lisp" "src/dom/stream-source.lisp" "src/eval/stream-type.lisp" "src/fn/uri-schemes.lisp" "src/xsd/xsd-stream.lisp" "src/xslt/instructions.lisp" "src/xslt/streamed.lisp")
   :note "also src/eval/stream-type.lisp:1 \"the streamability question as a type-and-effect\"")
  (:head "DTD" :as :domain :names 68
   :abbreviates "Document Type Definition"
   :evidence "src/dom/dtd.lisp:1"
   :files ("src/dom/declaration-units.lisp" "src/dom/dtd-model.lisp" "src/dom/dtd-partial.lisp" "src/dom/dtd-stream.lisp" "src/dom/dtd-validate.lisp" "src/dom/dtd.lisp" "src/dom/scaffold.lisp" "src/fn/uri-schemes.lisp")
   :note "src/ names the DTD it reads (XML 1.0 §2.8) but never spells out \"Document Type Definition\"")
  (:head "STATIC" :as :domain :names 67
   :abbreviates "static typing (the optional XPath 3.1 Static Typing Feature), plus static context and static exclusion"
   :evidence "src/eval/static-type.lisp:1"
   :files ("src/dom/navigator.lisp" "src/eval/eval.lisp" "src/eval/static-type.lisp" "src/eval/stream-type.lisp" "src/fn/context.lisp" "src/fn/runtime.lisp" "src/xquery/ast.lisp" "src/xslt/compiler.lisp" "src/xslt/package.lisp" "src/xslt/static-exclusion.lisp" "src/xslt/xslt.lisp")
   :note "eval names (44 of 67) are static typing; xslt names use static context and use-when/static params (src/xslt/static-exclusion.lisp:1)")
  (:head "XPATH" :as :domain :names 66
   :abbreviates "XML Path Language (XPath)"
   :evidence "src/spec-cohesion/corpus.lisp:301"
   :files ("src/datetime/types.lisp" "src/eval/eval.lisp" "src/eval/ir-manifest.lisp" "src/eval/ir-shape.lisp" "src/eval/static-type.lisp" "src/eval/syntax.lisp" "src/fn/fn40.lisp" "src/fn/sequences.lisp" "src/fn/string.lisp" "src/parser/lexer.lisp" "src/parser/parse.lisp" "src/protocol/sequences.lisp" "src/relaxng/datatypes.lisp" "src/sparql/builtins.lisp" "src/sparql/eval/eval.lisp" "src/sparql/parser/main.lisp" "src/types/reader.lisp" "src/types/registry.lisp" "src/xquery/actions.lisp" "src/xslt/instructions.lisp"))
  (:head "JSON" :as :domain :names 62
   :abbreviates "JSON (RFC 8259 data format; F&O 3.1 §17.5 JSON functions)"
   :evidence "src/fn/json.lisp:1"
   :files ("src/fn/json.lisp" "src/fn/uri-schemes.lisp" "src/web/editor-server.lisp" "src/xslt/builder.lisp")
   :note "src/ names RFC 8259 (json.lisp:8) but never spells out \"JavaScript Object Notation\"")
  (:head "SA" :as :domain :names 54
   :abbreviates "streamability analysis (XSLT 3.0 §19 analysis context)"
   :evidence "src/xslt/streamability.lisp:33"
   :files ("src/xslt/streamability.lisp")
   :note "*SA-* vars are declared under this header in the file whose header (line 1) is \"XSLT 3.0 §19 at the XSLT level\"; the code never writes \"SA = streamability analysis\"")
  (:head "CM" :as :domain :names 42
   :abbreviates "content model"
   :evidence "src/dom/dtd-model.lisp:19"
   :files ("src/dom/dtd-model.lisp" "src/dom/scaffold.lisp" "src/xsd/content-automaton.lisp" "src/xsd/partial-validation.lisp")
   :note "also src/xsd/content-automaton.lisp:1 \"the XSD content model as an explicit automaton\"")
  (:head "O" :as :domain :names 41
   :abbreviates "octet (octet-sink serialiser internals)"
   :evidence "src/dom/octet-sink.lisp:7"
   :files ("src/dom/octet-sink.lisp")
   :note "inferred from the file family (octet-sink.lisp, OFRAME at :85, OSINK accessors); no line says \"%O- = octet\"")
  (:head "SINK" :as :domain :names 40
   :abbreviates "the event-sink protocol (tree-builder event receivers)"
   :evidence "src/dom/sink.lisp:1"
   :files ("src/dom/octet-sink.lisp" "src/dom/sink.lisp" "src/dom/streamed-violations.lisp" "src/xslt/builder.lisp" "src/xslt/stp-sink.lisp"))
  (:head "XQUF" :as :domain :names 39
   :abbreviates "XQuery Update Facility (3.0)"
   :evidence "src/xquery-update/eval.lisp:1"
   :files ("src/xquery-update/eval.lisp" "src/xquery-update/grammar.lisp" "src/xquery-update/static.lisp")
   :note "line 2 uses \"(XQUF 3.0 §5)\"")
  (:head "TZ" :as :domain :names 36
   :abbreviates "time zone (civil time-zone database / tz data)"
   :evidence "src/eval/tz.lisp:1"
   :files ("src/datetime/types.lisp" "src/eval/tz.lisp"))
  (:head "OSINK" :as :conc-name :names 36
   :abbreviates "octet sink (the OCTET-SINK class's slot accessors)"
   :evidence "src/dom/octet-sink.lisp:146"
   :files ("src/dom/octet-sink.lisp")
   :note "OSINK-BUF, OSINK-OUT etc. are that class's accessors (:147-157)")
  (:head "BIN" :as :domain :names 36
   :abbreviates "EXPath Binary module (bin: function namespace)"
   :evidence "src/expath/binary.lisp:50"
   :files ("src/expath/binary.lisp" "src/relaxng/simplify.lisp")
   :note "header line 1: \"EXPath Binary 4.0 (draft) and 1.0\"; one relaxng name is unrelated")
  (:head "URI" :as :domain :names 32
   :abbreviates "Uniform Resource Identifier"
   :evidence "src/spec-cohesion/corpus.lisp:546"
   :files ("src/dom/piece-xml.lisp" "src/fn/context.lisp" "src/fn/fn40-uri.lisp" "src/fn/runtime.lisp" "src/fn/uri-schemes.lisp" "src/parser/grammar.lisp" "src/parser/lexer.lisp" "src/vocab/eqname.lisp" "src/xquery/actions.lisp" "src/xquery/ast.lisp" "src/xslt/xslt.lisp")
   :note "also src/fn/uri-schemes.lisp:1 \"URI scheme registry + concrete file:// handler\"")
  (:head "AXIS" :as :domain :names 29
   :abbreviates "XPath axis traversal (one function per axis)"
   :evidence "src/dom/navigator.lisp:1"
   :files ("src/dom/navigator.lisp" "src/eval/eval.lisp" "src/eval/static-type.lisp" "src/eval/stream-type.lisp" "src/parser/grammar.lisp" "src/xquery/actions.lisp")
   :note "line 3: \"Each axis function\"")
  (:head "M2E" :as :domain :names 29
   :abbreviates "map-to-element (fn:map-to-element)"
   :evidence "src/eval/fn40-element-map.lisp:2"
   :files ("src/eval/fn40-element-map.lisp")
   :note "sister prefix %E2M- = element-to-map (line 18)")
  (:head "CSV" :as :domain :names 29
   :abbreviates "CSV (comma-separated values)"
   :evidence "src/fn/fn40-csv.lisp:1"
   :files ("src/fn/fn40-csv.lisp" "src/xsd/symbol-walker.lisp" "src/xslt/builder.lisp")
   :note "src/ never spells out \"comma-separated values\"")
  (:head "OCC" :as :domain :names 29
   :abbreviates "occurrence (the occurrence-interval algebra of the typing kernel)"
   :evidence "src/typing-kernel/occurrence.lisp:1"
   :files ("src/typing-kernel/occurrence.lisp"))
  (:head "EDITOR" :as :domain :names 26
   :abbreviates "the Swift code-DOM editor (and its web editor server)"
   :evidence "src/swift-dom/editor.lisp:1"
   :files ("src/swift-dom/anchor.lisp" "src/swift-dom/editor.lisp" "src/web/editor-server.lisp")
   :note "web:7 names belong to src/web/editor-server.lisp")
  (:head "IR" :as :domain :names 25
   :abbreviates "intermediate representation (the XPath IR)"
   :evidence "src/xquery/xqueryx.lisp:11"
   :files ("src/eval/eval.lisp" "src/eval/ir-manifest.lisp" "src/eval/ir-shape.lisp" "src/relaxng/simplify.lisp" "src/xquery-update/static.lisp" "src/xslt/compiler.lisp" "src/xslt/instructions.lisp" "src/xslt/ir-shapes.lisp" "src/xslt/streamed.lisp" "src/xslt/xslt.lisp")
   :note "also src/eval/ir-manifest.lisp:1 \"the XPath IR head vocabulary, declared\"")
  (:head "B2" :as :domain :names 25
   :abbreviates "XPath 3.1 appendix B.2 (operator mapping table)"
   :evidence "src/types/compare-table.lisp:1"
   :files ("src/eval/eval.lisp" "src/types/b2-arith-40-derived.lisp" "src/types/b2-arith-derived.lisp" "src/types/b2-arith.lisp" "src/types/compare-table.lisp")
   :note "src/types/b2-arith-derived.lisp:3 \"XPath 3.1 appendix B.2's ARITHMETIC half\"")
  (:head "HTML" :as :domain :names 20
   :abbreviates "-"
   :evidence "src/dom/html-parser.lisp:1"
   :files ("src/collation/compare.lisp" "src/dom/html-parser.lisp" "src/dom/piece-xml.lisp" "src/graph/html.lisp" "src/xslt/builder.lisp" "src/xslt/serializer/base.lisp" "src/xslt/serializer/html-raw-text.lisp" "src/xslt/stp-sink.lisp")
   :note "The head names the HTML format. The code never spells out the acronym, so there is no expansion to quote.")
  (:head "RBNF" :as :domain :names 19
   :abbreviates "CLDR rule-based number format"
   :evidence "src/fn/rbnf.lisp:1"
   :files ("src/fn/rbnf.lisp"))
  (:head "HTML5" :as :domain :names 18
   :abbreviates "the cl-html5-parser backend: an HTML DOM mapped to XDM and navigated"
   :evidence "src/dom/html5-xdm.lisp:1"
   :files ("src/dom/html5-character-references.lisp" "src/dom/html5-navigator.lisp" "src/dom/html5-xdm.lisp" "src/dom/piece-xml.lisp" "src/fn/fn40.lisp"))
  (:head "XVT" :as :conc-name :names 18
   :abbreviates "XSD-VALIDATING-TAP (the streamed XSD validator tap)"
   :evidence "src/xsd/xsd-stream.lisp:66"
   :files ("src/xsd/xsd-stream.lisp")
   :note "The class's own readers carry the same prefix (xvt-ctx, line 67).")
  (:head "SLICE" :as :domain :names 17
   :abbreviates "the slice scaffold: zero-copy byte slices over source documents"
   :evidence "src/dom/scaffold.lisp:1"
   :files ("src/dom/piece-xml.lisp" "src/dom/scaffold.lisp" "src/eval/eval.lisp" "src/fn/fn40.lisp"))
  (:head "SWIFT" :as :domain :names 17
   :abbreviates "swift-dom: editing Swift source through its code DOM"
   :evidence "src/swift-dom/editor.lisp:1"
   :files ("src/swift-dom/editor.lisp" "src/swift-dom/reader.lisp"))
  (:head "QNAME" :as :domain :names 16
   :abbreviates "-"
   :evidence "src/xsd/model.lisp:1"
   :files ("src/clos-navigator/methods.lisp" "src/dom/piece-xml.lisp" "src/eval/eval.lisp" "src/fn/context.lisp" "src/parser/grammar.lisp" "src/relaxng/datatypes.lisp" "src/xquery/actions.lisp" "src/xquery/ast.lisp" "src/xquery/xqueryx.lisp" "src/xsd/instance-validator.lisp" "src/xsd/model.lisp")
   :note "Named after the XML / XSD QName (xs:QName). The code never expands it.")
  (:head "OWL" :as :domain :names 16
   :abbreviates "OWL 2 Web Ontology Language (RL profile)"
   :evidence "src/spec-cohesion/corpus.lisp:254"
   :files ("src/rdf/owl-rl.lisp")
   :note "The home file owl-rl.lisp:1 only says \"OWL 2 RL entailment / saturation\".")
  (:head "CODE" :as :domain :names 15
   :abbreviates "code-dom: structural editing primitives for the CL Code DOM"
   :evidence "src/code-dom/edit.lisp:1"
   :files ("src/code-dom/edit.lisp"))
  (:head "IETF" :as :domain :names 15
   :abbreviates "-"
   :evidence "src/fn/datetime.lisp:517"
   :files ("src/fn/datetime.lisp")
   :note "These names are the scanner for fn:parse-ietf-date. The acronym IETF is never expanded in the code.")
  (:head "ATTR" :as :conc-name :names 14
   :abbreviates "attribute"
   :evidence "src/code-dom/nodes.lisp:101"
   :files ("src/archive/relationships.lisp" "src/code-dom/nodes.lisp" "src/dom/scaffold.lisp" "src/relaxng/simplify.lisp" "src/swift-dom/reader.lisp" "src/xsd/define-vocabulary.lisp" "src/xsd/dom-to-clos.lisp" "src/xsd/s-xml-emit.lisp" "src/xslt/compiler.lisp")
   :note "The quote is the documentation of class code-attribute, whose accessors are ATTR-NAME, ATTR-VALUE and ATTR-OWNER.")
  (:head "P" :as :domain :names 14
   :abbreviates "pattern (RELAX NG pattern constructors)"
   :evidence "src/relaxng/patterns.lisp:1"
   :files ("src/relaxng/patterns.lisp")
   :note "The code never writes \"P = pattern\" outright. The P- functions (line 72) are the \"SMART CONSTRUCTORS\" for that pattern algebra.")
  (:head "UCA" :as :domain :names 13
   :abbreviates "Unicode Collation Algorithm"
   :evidence "src/collation/package.lisp:1"
   :files ("src/collation/compare.lisp" "src/fn/fn40-collation.lisp")
   :note "This file is not in the row's list. compare.lisp:1 only says \"UCA string comparison using DUCET\".")
  (:head "SPEC" :as :domain :names 13
   :abbreviates "specification (W3C specs, their error codes and rules)"
   :evidence "src/eval/spec-codes.lisp:1"
   :files ("src/docrecord/grammar.lisp" "src/eval/spec-codes.lisp" "src/eval/spec-rules.lisp" "src/iri/iri.lisp" "src/spec-cohesion/corpus.lisp" "src/spec-cohesion/ontology.lisp" "src/xslt/builder.lisp")
   :note "The quote ties spec-codes to W3C specs but never writes out \"specification\".")
  (:head "DVSC" :as :domain :names 13
   :abbreviates "DTD-VALIDATED-STREAM-COPY"
   :evidence "src/dom/dtd-stream.lisp:37"
   :files ("src/dom/dtd-stream.lisp")
   :note "%DVSC-CAN-HOLD reports its error as \"DTD-VALIDATED-STREAM-COPY:\" (line 705).")
  (:head "SCAFFOLD" :as :domain :names 13
   :abbreviates "the scaffold: zero-copy parsed source documents (XML 1.0 parser)"
   :evidence "src/dom/scaffold.lisp:1"
   :files ("src/dom/scaffold.lisp" "src/dom/size-contracts.lisp" "src/vocab/eqname.lisp"))
  (:head "PIECE" :as :domain :names 13
   :abbreviates "the piece-table result document"
   :evidence "src/dom/piece.lisp:1"
   :files ("src/dom/canonical.lisp" "src/dom/piece-xml.lisp" "src/dom/piece.lisp" "src/dom/size-contracts.lisp" "src/dom/stp-navigator.lisp"))
  (:head "DERIVED" :as :domain :names 13
   :abbreviates "generated tables derived from the specs"
   :evidence "src/eval/fn-signatures-derived.lisp:24"
   :files ("src/eval/eval.lisp" "src/eval/fn-records-40-derived.lisp" "src/eval/fn-signatures-40-derived.lisp" "src/eval/fn-signatures-derived.lisp" "src/eval/stream-usages-40-derived.lisp" "src/eval/stream-usages-derived.lisp" "src/fn/fn40-options-derived.lisp" "src/spec-cohesion/error-raise-sites-derived.lisp" "src/spec-cohesion/sections-derived.lisp" "src/swift-dom/anchor.lisp" "src/xquery/peg.lisp" "src/xsd/canonicalisation.lisp")
   :note "Most samples are *DERIVED-…* tables in GENERATED files (line 1). A few xsd and swift-dom uses mean \"derived\" in its ordinary sense.")
  (:head "FIELD" :as :domain :names 13
   :abbreviates "form fields: the form-field class of form-schema"
   :evidence "src/form-schema/schema.lisp:5"
   :files ("src/form-schema/schema.lisp"))
  (:head "STB" :as :conc-name :names 12
   :abbreviates "symbol-tree-builder (accessor prefix of the class)"
   :evidence "src/xsd/symbol-tree-builder.lisp:23"
   :files ("src/xsd/symbol-tree-builder.lisp"))
  (:head "ADAPTIVE" :as :domain :names 11
   :abbreviates "Adaptive Output Method (serialization)"
   :evidence "src/xslt/builder.lisp:721"
   :files ("src/xslt/builder.lisp"))
  (:head "DVT" :as :conc-name :names 10
   :abbreviates "DTD-validating tap (slot accessor prefix of the class)"
   :evidence "src/dom/dtd-stream.lisp:309"
   :files ("src/dom/dtd-stream.lisp"))
  (:head "STREAMED" :as :domain :names 10
   :abbreviates "streamed validation / streamed (xsl:stream) evaluation"
   :evidence "src/dom/streamed-violations.lisp:3"
   :files ("src/dom/size-contracts.lisp" "src/dom/streamed-violations.lisp" "src/xslt/instructions.lisp" "src/xslt/streamed.lisp"))
  (:head "EBV" :as :domain :names 10
   :abbreviates "effective boolean value"
   :evidence "src/types/registry.lisp:303"
   :files ("src/fn/boolean.lisp" "src/fn/fn40.lisp" "src/types/registry.lisp"))
  (:head "ELT" :as :domain :names 10
   :abbreviates "element (one snapshot element, the selt struct; XQueryX element name)"
   :evidence "src/swift-dom/reader.lisp:62"
   :files ("src/swift-dom/reader.lisp" "src/xquery/xqueryx.lisp"))
  (:head "TAP" :as :domain :names 9
   :abbreviates "stream tap: a callback registered on a stream source's cursor"
   :evidence "src/dom/stream-source.lisp:414"
   :files ("src/dom/dtd-stream.lisp" "src/dom/stream-source.lisp"))
  (:head "RDFS" :as :domain :names 9
   :abbreviates "RDF Schema (RDFS entailment / saturation)"
   :evidence "src/rdf/rdfs.lisp:1"
   :files ("src/rdf/data-model.lisp" "src/rdf/rdfs.lisp")
   :note "expansion \"RDF Schema\" is the standard one; the file says \"RDFS\" without spelling it out")
  (:head "HANGUL" :as :domain :names 9
   :abbreviates "Hangul syllable algorithmic (de)composition constants (Unicode ch. 3)"
   :evidence "src/text/unicode-database.lisp:286"
   :files ("src/text/unicode-database.lisp"))
  (:head "LAT" :as :conc-name :names 9
   :abbreviates "lattice (law-check functions for the lattice struct)"
   :evidence "src/typing-kernel/lattice.lisp:111"
   :files ("src/typing-kernel/lattice.lisp")
   :note "clip of LATTICE; see the defstruct at lattice.lisp:27")
  (:head "RECONSTRUCT" :as :domain :names 8
   :abbreviates "Rebuilding CL source forms from Code DOM structure"
   :evidence "src/code-dom/serializer.lisp:41"
   :files ("src/code-dom/serializer.lisp"))
  (:head "UTF8" :as :domain :names 8
   :abbreviates "UTF-8 (character encoding)"
   :evidence "src/dom/scaffold.lisp:654"
   :files ("src/dom/navigator.lisp" "src/dom/scaffold.lisp" "src/dom/size-contracts.lisp" "src/fn/fn40-uri.lisp"))
  (:head "VALIDATOR" :as :domain :names 8
   :abbreviates "The obligation validator (fold-tap mechanism for streamed validation)"
   :evidence "src/dom/obligations.lisp:12"
   :files ("src/dom/obligations.lisp"))
  (:head "REGEX" :as :domain :names 8
   :abbreviates "regular expression"
   :evidence "src/fn/regex.lisp:59"
   :files ("src/fn/fn40-regex.lisp" "src/fn/regex.lisp"))
  (:head "AUDIT" :as :domain :names 8
   :abbreviates "Pattern-catalogue audit against the codebase ontology"
   :evidence "src/spec-cohesion/audit.lisp:1"
   :files ("src/spec-cohesion/audit.lisp"))
  (:head "PRODUCTIONS" :as :domain :names 8
   :abbreviates "Grammar production tables of the PEG reader"
   :evidence "src/xquery/peg.lisp:550"
   :files ("src/xquery/peg.lisp"))
  (:head "XICT" :as :conc-name :names 8
   :abbreviates "XSD IC (identity-constraint) validating tap"
   :evidence "src/xsd/xsd-stream.lisp:333"
   :files ("src/xsd/xsd-stream.lisp")
   :note "The expansion is never written out. It is inferred from the class whose slot accessors are %XICT-* (line 334 ff.), by analogy with %XVT- for xsd-validating-tap")
  (:head "S" :as :domain :names 8
   :abbreviates "s-xml form: symbol-tagged XML tree (NAME-SYM ATTRS-ALIST CHILD...)"
   :evidence "src/xsd/s-xml-emit.lisp:4"
   :files ("src/xsd/dom-to-clos.lisp" "src/xsd/s-xml-emit.lisp")
   :note "The real head is the compound S-XML. The code never spells out what the letter S stands for; dom-to-clos.lisp:4 calls these \"symbol-tagged trees\"")
  (:head "ASCII" :as :domain :names 7
   :abbreviates "ASCII (7-bit character range, e.g. A-Z/a-z)"
   :evidence "src/collation/compare.lisp:95"
   :files ("src/collation/compare.lisp" "src/datetime/types.lisp" "src/dom/piece-xml.lisp" "src/dom/scaffold.lisp" "src/fn/context.lisp" "src/xnum/xnum.lisp")
   :note "The code uses the acronym but never spells it out")
  (:head "DECL" :as :domain :names 7
   :abbreviates "declaration (DTD markup / XQuery declarations)"
   :evidence "src/dom/scaffold.lisp:5083"
   :files ("src/dom/scaffold.lisp" "src/swift-dom/anchor.lisp" "src/xquery/xqueryx.lisp"))
  (:head "PI" :as :domain :names 7
   :abbreviates "processing instruction"
   :evidence "src/xquery/ast.lisp:271"
   :files ("src/dom/piece-xml.lisp" "src/xquery/actions.lisp" "src/xquery/ast.lisp" "src/xquery/eval.lisp" "src/xquery/xqueryx.lisp"))
  (:head "TIMEZONE" :as :domain :names 7
   :abbreviates "The civil time-zone database behind fn:civil-timezone"
   :evidence "src/eval/tz.lisp:1"
   :files ("src/eval/tz.lisp" "src/fn/datetime.lisp"))
  (:head "ENV" :as :domain :names 7
   :abbreviates "environment (XPath evaluation environment)"
   :evidence "src/eval/environment.lisp:401"
   :files ("src/eval/environment.lisp" "src/eval/eval.lisp" "src/xquery/eval.lisp"))
  (:head "FMT" :as :domain :names 7
   :abbreviates "format (fn:format-integer helpers)"
   :evidence "src/fn/format-integer.lisp:1"
   :files ("src/fn/format-integer.lisp"))
  (:head "SRX" :as :domain :names 7
   :abbreviates "SPARQL Query Results XML Format (.srx)"
   :evidence "src/sparql/results.lisp:55"
   :files ("src/sparql/results.lisp"))
  (:head "ALGEBRA" :as :domain :names 7
   :abbreviates "SPARQL 1.1 algebra translation and bottom-up evaluator"
   :evidence "src/sparql/eval/algebra.lisp:1"
   :files ("src/sparql/eval/algebra.lisp"))
  (:head "API" :as :domain :names 7
   :abbreviates "the editor server's /api/ JSON protocol route handlers (api verbs)"
   :evidence "src/web/editor-server.lisp:154"
   :files ("src/web/editor-server.lisp")
   :note "The code does not spell out \"application programming interface\". It uses API for the /api/* routes (list, open, save, fragment).")
  (:head "DUR" :as :conc-name :names 6
   :abbreviates "duration (xpath-duration slot accessors)"
   :evidence "src/datetime/types.lisp:78"
   :files ("src/datetime/types.lisp"))
  (:head "ATTLIST" :as :domain :names 6
   :abbreviates "DTD attribute-list declaration (<!ATTLIST)"
   :evidence "src/dom/scaffold.lisp:4677"
   :files ("src/dom/scaffold.lisp"))
  (:head "BC" :as :domain :names 6
   :abbreviates "backwards-compatible (XPath 1.0 compatibility mode / XSLT backwards-compatible processing)"
   :evidence "src/eval/eval.lisp:3028"
   :files ("src/eval/eval.lisp")
   :note "Also eval.lisp:3048 \"BC §I: where a single item is required, take the FIRST item\".")
  (:head "REGISTRY" :as :domain :names 6
   :abbreviates "XSD registry (QName to type/element/attribute lookup, xsd-registry class)"
   :evidence "src/xsd/registry.lisp:1"
   :files ("src/xsd/registry.lisp"))
  (:head "CHAR" :as :domain :names 5
   :abbreviates "character"
   :evidence "src/xquery/actions.lisp:744"
   :files ("src/collation/compare.lisp" "src/dom/scaffold.lisp" "src/xquery/actions.lisp" "src/xslt/serializer/character-map.lisp"))
  (:head "XDM" :as :domain :names 5
   :abbreviates "XQuery and XPath Data Model"
   :evidence "src/spec-cohesion/corpus.lisp:542"
   :files ("src/dom/navigator.lisp" "src/eval/syntax.lisp" "src/fn/runtime.lisp"))
  (:head "FN40" :as :domain :names 5
   :abbreviates "F&O (Functions and Operators) 4.0"
   :evidence "src/fn/fn40-options.lisp:1"
   :files ("src/eval/fn40-datetime.lisp" "src/fn/fn40-options.lisp"))
  (:head "JCS" :as :domain :names 5
   :abbreviates "JSON Canonicalization Scheme (RFC 8785)"
   :evidence "src/fn/json.lisp:1028"
   :files ("src/fn/json.lisp"))
  (:head "ARROW" :as :domain :names 5
   :abbreviates "the XPath/XQuery arrow operator `=>` (arrow function calls)"
   :evidence "src/parser/grammar.lisp:84"
   :files ("src/parser/grammar.lisp" "src/xquery/actions.lisp" "src/xquery/xqueryx.lisp"))
  (:head "RDFXML" :as :domain :names 5
   :abbreviates "RDF/XML"
   :evidence "src/rdf/rdfxml.lisp:1"
   :files ("src/rdf/rdfxml.lisp"))
  (:head "RS" :as :domain :names 5
   :abbreviates "result-set (the rs: Turtle vocabulary of the DAWG tests)"
   :evidence "src/sparql/results.lisp:304"
   :files ("src/sparql/results.lisp"))
  (:head "ORD" :as :domain :names 5
   :abbreviates "ordinal (the ordinal trie that keeps a map's entry order)"
   :evidence "src/xdm-map/hamt.lisp:200"
   :files ("src/xdm-map/hamt.lisp"))
  (:head "FACET" :as :domain :names 5
   :abbreviates "XSD facets (the facet compiler and facet canonicalisation)"
   :evidence "src/xsd/facet-compiler.lisp:1"
   :files ("src/xsd/canonicalisation.lisp" "src/xsd/facet-compiler.lisp"))
  (:head "META" :as :domain :names 5
   :abbreviates "the meta-injector serializer stage (auto-inject Content-Type meta)"
   :evidence "src/xslt/serializer/meta-injector.lisp:1"
   :files ("src/xslt/serializer/meta-injector.lisp")))
 :undeclared
 (
  (:head "ST" :names 29 :why "two expansions in the code: schema type (src/eval/fn40-schema-types.lisp:1, %ST-*) and SequenceType (src/eval/static-type.lisp:136, ST-*); a domain names one thing"
   :files ("src/eval/fn40-schema-types.lisp" "src/eval/static-type.lisp"))
  (:head "RNG" :names 10 :why "two expansions in the code: random-number-generator (src/fn/number.lisp:77, fn:random-number-generator) and RELAX NG (src/relaxng/simplify.lisp:26, +RNG-NS+); a domain names one thing"
   :files ("src/fn/number.lisp" "src/relaxng/simplify.lisp"))
  (:head "DIR" :names 7 :why "two expansions in the code: XQuery Direct constructors (src/xquery/actions.lisp:2039) and directory (src/expath/file.lisp:230); a domain names one thing"
   :files ("src/expath/file.lisp" "src/web/editor-server.lisp" "src/xquery/actions.lisp")))
 :not-abbreviations
 (
  "ELEMENT" "FUNCTION" "PROLOG" "DEFAULT" "ATTRIBUTE" "MODULE" "DOCUMENT"
  "DECLARED" "PATH" "NAME" "WINDOW" "KIND" "SCHEMA" "TYPE" "ITEM" "AS"
  "NUMERIC" "STRING" "EFFECTIVE" "MESSAGE" "VALUE" "CANONICAL" "BUILTIN" "FOR"
  "ANCHOR" "VALIDATION" "LIBRARY" "RESULT" "ORDER" "FORM" "UNPARSED" "EMPTY"
  "DURATION" "ATOMIZE" "PARTIAL" "KEY" "NAMESPACE" "NUMBER" "NAMED" "IN"
  "ANNOTATION" "TYPED" "DECIMAL" "OVERRIDE" "COMPUTED" "CONTENT" "FRAGMENT"
  "SERIALIZATION" "GRAMMAR" "INDEX" "ALL" "CHILD" "BYTE" "UNTYPED" "ATOMIC"
  "SEQUENCE" "DOC" "CONTEXT" "PARAMETER" "TEMPLATE" "IMPLICIT" "UNICODE"
  "ENGINE" "OPTIONAL" "CURRENT" "COMPONENT" "ACCUMULATOR" "ON" "LIST" "CHUNK"
  "PARENT" "ROOT" "OCTETS" "LINE" "BASE" "DYNAMIC" "INTEGER" "PRINCIPAL"
  "COLLECTION" "OPTION" "DEEP" "FOCUS" "STYLESHEET" "TERM" "HAS" "JUDGE"
  "SWITCH" "MODE" "KEYWORD" "LAZY" "PROJECT" "DATE" "PACKAGE" "PREDICATE"
  "STEP" "LEXICAL" "GROUPING" "LET" "SLOT" "SECTION" "STYLE" "MAIN" "SCOPE"
  "COMMENT" "LIVE" "SAFE" "CIVIL" "ENTITY" "TO" "OCTET" "TREE" "GENERAL"
  "ABSTRACT" "CONSTANT" "CONSTRUCTOR" "DAY" "SUBSEQUENCE" "EDGES" "SIMPLE"
  "GLOBAL" "WILDCARD")
 :spec-named-heads
 (
  "current" "parse" "sort" "unparsed" "append" "for" "index" "contains"
  "format" "function" "is" "seconds" "substring")

 ;; SHAPES, tried in this order on the stem after SCOPE and ROLE are taken:
 ;;   :subject-verb      S ... V ...   (sink-open-element)
 ;;   :subject-attribute S A ...       (node-children: the accessor shape)
 ;;   :verb-subject      V ... S ...   (parse-xpath-expression)
 ;;   :verb-object       V O ...       (a verb, then words no lexicon names)
 ;;   :subject           S             (a class or structure name alone)
 ;;   :domain-words      D W ...       (xpath-..., only a domain recognised)
 ;;   :none              nothing recognised: FITS NOTHING
 :shapes (:subject-verb :subject-attribute :verb-subject :verb-object :subject
          :domain-words :none)

 ;; REGULAR: the scope marker the role expects, and a shape other than :none
 ;; (or a role affix).
 :regular (:and :scope-as-expected (:or :role-affix (:not :none)))

 ;; PATH-SHAPED: a leading subject (or domain-then-subject) chain and at
 ;; least three segments; its DIRECTORY the chain, its LEAF the last segment
 ;; (the role suffix P kept apart, as a file's extension).
 :path (:min-segments 3 :directory (:domain :subject) :leaf :last-content-segment)

 ;; NAMESPACE URIs: read as paths, never compared as such (XML compares
 ;; them character by character). A segment's kind, first match wins.
 :uri (:split ("/" ":" "#")
       :segment-kinds ((:year "^(19|20)[0-9][0-9]$")
                       (:date "^(19|20)[0-9][0-9][-/][0-9][0-9]")
                       (:version "^v?[0-9]+(\\.[0-9]+)*$")
                       (:generic "^(main|ns|namespace|namespaces|schema|schemas|xmlns|type|types)$")
                       (:word ".")))
 :family (:authority :first-path-segment))
