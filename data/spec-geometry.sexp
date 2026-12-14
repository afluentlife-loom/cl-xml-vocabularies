;;;; data/spec-geometry.sexp — the spec geometry's HAND part (internal record of 2026-12-07,
;;;; decision of 2026-12-07; docs/design-spec-geometry.md §4): a row per hand edge,
;;;; read by tools/spec-geometry.lisp (GEOMETRY-ROWS, :layers) and held to
;;;; the copies by the spec-geometry label (test/spec-geometry-tests.lisp).
;;;;
;;;; B2's content: the 18 layerings internal record of 2026-12-07 S2 tested the occlusion lens
;;;; against (internal record of 2026-12-07; its C-numbers,
;;;; not s2-anchors.txt's). Each is an (:edge :occludes) row:
;;;;   :case :components  the case and the names a reader asks :layers by
;;;;   :property          NIL: the whole component; else the grain one
;;;;                      layering holds at ("attribute": each attribute
;;;;                      layers alone). A plain column: decision of 2026-12-07 (the
;;;;                      CSS cascade per property) is not decided.
;;;;   :lens              :fits, :fits-with-limit (with :limits) or :stops
;;;;                      (with :stop :merge / :union / :mask / :repair)
;;;;   :axis              the depth, nearest-deciding key first
;;;;   :coverage          what one nearer layer hides
;;;;   :tie               what the text says at equal depth ("z-fighting")
;;;;   :look-through      the named way behind, or :none where the text
;;;;                      gives none
;;;; A :union, :mask or :repair row carries NO :axis, :coverage, :tie or
;;;; :look-through: the text gives it no depth, and the row pretends none.
;;;; A :merge keeps its depth per :property.
;;;;
;;;; :ANCHORS: the sentences a row rests on, each (:role R :key K :fragment
;;;; SECTION-ID …) with spec-links' durable columns — :digest (the copy's
;;;; SHA-256, 16 hex), :xpath (the smallest element holding the quote, in the
;;;; raw copy), :hash (the quote's SHA-256, 16 hex) and :quote, word for word
;;;; as the copy spells it. A hand row is written with :role :key :fragment
;;;; and :quote; SPEC-GEOMETRY:KEY-ANCHORS fills the rest (spec-links'
;;;; MAKE-ROW) and rewrites this file, keeping this header (comments go here
;;;; only). Sections are the copies' ids; spec-queries' :find must place each
;;;; quote in its section (check 1).
;;;;
;;;; Later plans add their kinds here: B3 sibling-of families, B4 fills (a
;;;; register row), B5 the declared rules and the census write-ups.

(:edge :occludes
 :case "C1"
 :components ("template rule" "xsl:template")
 :property nil
 :lens :fits
 :axis (:import-precedence :priority :declaration-order)
 :coverage :whole-rule-per-item-and-mode
 :tie (:rule :use-last :or-error "XTDE0540" :when "the mode says on-multiple-match=\"fail\"")
 :look-through (:next-match "C3" :apply-imports "C2")
 :note "the CSS cascade nearly term for term: origin = import precedence, specificity = priority (a default priority computed from the pattern's shape), order = declaration order"
 :anchors ((:role :order :key "xslt-30" :fragment "conflict" :digest "3a053bd3ce491ff6" :xpath "//*[@id='conflict']/ancestor::*[2]/*:ol[1]/*:li[1]/*:p[1]" :hash "5d10f7155dbf1897" :quote "First, only the matching template rule or rules with the highest import precedence are considered.")
           (:role :order :key "xslt-30" :fragment "conflict" :digest "3a053bd3ce491ff6" :xpath "//*[@id='conflict']/ancestor::*[2]/*:ol[1]/*:li[2]/*:p[1]" :hash "7b4119abf9e2f751" :quote "Next, of the remaining matching rules, only those with the highest priority are considered.")
           (:role :tie :key "xslt-30" :fragment "conflict" :digest "3a053bd3ce491ff6" :xpath "//*[@id='err-XTDE0540']/ancestor::*[3]/*:li[2]/*:p[1]" :hash "386a56e9bc5ef52b" :quote "Otherwise, of the matching template rules that remain, the one that occurs last in declaration order is used.")
           (:role :tie :key "xslt-30" :fragment "conflict" :digest "3a053bd3ce491ff6" :xpath "//*[@id='err-XTSE0530']/ancestor::*[3]/*:li[3]/*:ol[1]/*:li[1]/*:p[2]" :hash "c54f60c186a6aa26" :quote "It is a dynamic error if the conflict resolution algorithm for template rules leaves more than one matching template rule when the declaration of the relevant mode has an on-multiple-match attribute with the value fail.")))

(:edge :occludes
 :case "C2"
 :components ("xsl:apply-imports" "template rule" "xsl:template")
 :property nil
 :lens :fits-with-limit
 :limits (:look-through-follows-a-tree)
 :axis (:import-tree)
 :coverage :whole-rule-per-item-and-mode
 :tie (:rule :as "C1")
 :look-through (:apply-imports :into-the-import-subtree)
 :note "the look-through is restricted by the import tree, which C1's precedence order flattens away: a list is not enough"
 :anchors ((:role :look-through :key "xslt-30" :fragment "apply-imports" :digest "3a053bd3ce491ff6" :xpath "//*[@id='dt-current-template-rule']/ancestor::*[2]/*:ul[2]/*:li[1]/*:p[1]" :hash "db65509782cdb19f" :quote "The xsl:apply-imports instruction considers as candidates only those template rules contained in stylesheet levels that are descendants in the import tree of the stylesheet level that contains the current template rule.")))

(:edge :occludes
 :case "C3"
 :components ("xsl:next-match" "template rule" "xsl:template")
 :property nil
 :lens :fits
 :axis (:import-precedence :priority :declaration-order)
 :coverage :whole-rule-per-item-and-mode
 :tie (:rule :as "C1")
 :look-through (:next-match :one-layer-back)
 :anchors ((:role :look-through :key "xslt-30" :fragment "apply-imports" :digest "3a053bd3ce491ff6" :xpath "//*[@id='err-XTSE3460']/ancestor::*[3]/*:li[2]/*:p[1]" :hash "7cf99e8e4487cec1" :quote "The xsl:next-match instruction considers as candidates all those template rules that come after the current template rule in the ordering of template rules implied by the conflict resolution rules")))

(:edge :occludes
 :case "C4"
 :components ("global variable" "xsl:variable" "xsl:param" "named template" "function" "xsl:function" "accumulator" "xsl:accumulator")
 :property nil
 :lens :fits
 :axis (:import-precedence)
 :coverage (:whole-by-name :functions :whole-by-arity-range)
 :tie (:rule :error :codes ("XTSE0630" "XTSE0660" "XTSE0770" "XTSE3350") :unless :a-nearer-layer-hides-both)
 :look-through :none
 :note "four errors of one shape; \"non-hidden\" qualifies variables, templates and (in 3.0) accumulators, never functions (internal record of 2026-12-07 S3 candidate 2, for B3). XSLT 4.0 names the occlusion: a function is eclipsed when a nearer one covers its whole arity range"
 :anchors ((:role :order :key "xslt-30" :fragment "global-variables" :digest "3a053bd3ce491ff6" :xpath "//*[@id='dt-stylesheet-parameter']/ancestor::*[2]/*:p[5]" :hash "167f9ef2595c4a48" :quote "If a stylesheet contains more than one binding for a global variable of a particular name, then the binding with the highest import precedence is used.")
           (:role :tie :key "xslt-30" :fragment "global-variables" :digest "3a053bd3ce491ff6" :xpath "//*[@id='dt-stylesheet-parameter']/ancestor::*[2]/*:p[6]" :hash "25410184c3817921" :quote "It is a static error if a package contains more than one non-hidden binding of a global variable with the same name and same import precedence, unless it also contains another binding with the same name and higher import precedence.")
           (:role :tie :key "xslt-30" :fragment "named-templates" :digest "3a053bd3ce491ff6" :xpath "//*[@id='err-XTSE0650']/ancestor::*[2]/*:p[5]" :hash "35f976a4e7d24fa0" :quote "It is a static error if a package contains more than one non-hidden template with the same name and the same import precedence, unless it also contains a template with the same name and higher import precedence.")
           (:role :tie :key "xslt-30" :fragment "function-visibility-and-overriding" :digest "3a053bd3ce491ff6" :xpath "//*[@id='function-visibility-and-overriding']/ancestor::*[2]/*:p[7]" :hash "481f330e5cb0a302" :quote "unless there is another xsl:function declaration with the same expanded QName and arity, and a higher import precedence.")
           (:role :tie :key "xslt-30" :fragment "accumulators-visibility-and-overriding" :digest "3a053bd3ce491ff6" :xpath "//*[@id='accumulators-visibility-and-overriding']/ancestor::*[2]/*:p[2]" :hash "59b172908c4cfa9a" :quote "It is a static error for a package to contain two or more non-hidden accumulators with the same expanded QName and the same import precedence, unless there is another accumulator with the same expanded QName, and a higher import precedence.")
           (:role :coverage :key "xslt-40" :fragment "function-overriding-within-package" :digest "3400bad273416152" :xpath "//*[@id='function-overriding-within-package']/ancestor::*[2]/*:p[3]" :hash "9be71d7c3ca10238" :quote "the arity range of G includes the totality of the arity range of F")))

(:edge :occludes
 :case "C5"
 :components ("xsl:override" "overriding component")
 :property nil
 :lens :fits-with-limit
 :limits (:second-axis :front-layer-rebinds-the-back)
 :axis (:package-use)
 :coverage :whole-component
 :tie (:rule :error :code "XTSE3055" :regardless-of :import-precedence)
 :look-through (:xsl-original)
 :note "the foreground reaches back: a hidden component's references in the used package are bound to the overriding component — late binding, not painting"
 :anchors ((:role :axis :key "xslt-30" :fragment "package-overriding-components" :digest "3a053bd3ce491ff6" :xpath "//*[@id='element-override']/ancestor::*[2]/*:p[7]" :hash "8a759719cf364e97" :quote "It is a static error if a component declaration appearing as a child of xsl:override is homonymous with any other declaration in the using package, regardless of import precedence")
           (:role :limit :key "xslt-30" :fragment "accepting-components" :digest "3a053bd3ce491ff6" :xpath "//*[@id='accepting-components']/ancestor::*[2]/*:div[1]/*:ul[1]/*:li[2]/*:p[1]" :hash "0d811ab9d7177367" :quote "the hidden component’s references are bound to the overriding components in P")
           (:role :look-through :key "xslt-30" :fragment "refer-to-overridden" :digest "3a053bd3ce491ff6" :xpath "//*[@id='refer-to-overridden']/ancestor::*[2]/*:p[1]" :hash "3567afebb5238f25" :quote "it is possible to use the name xsl:original as a symbolic reference to the overridden component")))

(:edge :occludes
 :case "C6"
 :components ("xsl:expose" "xsl:accept" "visibility")
 :property nil
 :lens :stops
 :stop :mask
 :note "filtering, not occlusion: nothing is in front of anything. Register row 1589 lives here (a parameter that never matches; an accepted component that is unaffected)"
 :anchors ((:role :stop :key "xslt-30" :fragment "visibility" :digest "3a053bd3ce491ff6" :xpath "//*[@id='element-expose']/ancestor::*[2]/*:ol[1]/*:li[1]/*:p[1]" :hash "28c3830ecd2f187a" :quote "No xsl:expose element ever matches an xsl:param component.")
           (:role :stop :key "xslt-30" :fragment "visibility" :digest "3a053bd3ce491ff6" :xpath "//*[@id='err-XTSE3025']/ancestor::*[2]/*:p[19]" :hash "fd0bc9daa90c9899" :quote "In this case the visibility is unaffected by any xsl:expose declaration in P.")))

(:edge :occludes
 :case "C7"
 :components ("attribute set" "xsl:attribute-set")
 :property "attribute"
 :lens :stops
 :stop :merge
 :axis (:import-precedence :declaration-order)
 :coverage :per-attribute
 :tie (:rule :last-wins)
 :look-through (:xsl-original :in "xsl:override")
 :note "the declarations merge; each attribute layers alone (painter's order, word for word). A package boundary is opaque: sets of different packages never merge"
 :anchors ((:role :order :key "xslt-30" :fragment "using-attribute-sets" :digest "3a053bd3ce491ff6" :xpath "//*[@id='err-XTSE0710']/ancestor::*[2]/*:ol[1]/*:li[1]/*:p[1]" :hash "522653fdef54bb55" :quote "first in increasing order of import precedence, and within each precedence, in declaration order")
           (:role :limit :key "xslt-30" :fragment "package-overriding-components" :digest "3a053bd3ce491ff6" :xpath "//*[@id='err-XTSE3055']/ancestor::*[2]/*:div[2]/*:p[2]" :hash "ac0f8e4e864fec2f" :quote "Attribute sets defined in different packages are never merged by virtue of having the same name")))

(:edge :occludes
 :case "C8"
 :components ("xsl:output" "output definition" "serialization parameter")
 :property "attribute"
 :lens :stops
 :stop :merge
 :axis (:import-precedence)
 :coverage :per-attribute
 :tie (:rule :error :code "XTSE1560" :unless :a-nearer-layer-hides-both)
 :look-through :none
 :union-properties ("cdata-section-elements" "suppress-indentation")
 :exempt ("use-character-maps")
 :note "a second layering, parameter document over xsl:result-document over the output definition, is a three-level origin order with the same union exception"
 :anchors ((:role :tie :key "xslt-30" :fragment "serialization" :digest "3a053bd3ce491ff6" :xpath "//*[@id='dt-output-definition']/ancestor::*[2]/*:p[14]" :hash "bbdc866260dd60b6" :quote "It is a static error if two xsl:output declarations within an output definition specify explicit values for the same attribute (other than cdata-section-elements, suppress-indentation, and use-character-maps), with the values of the attributes being not equal, unless there is another xsl:output declaration within the same output definition that has higher import precedence and that specifies an explicit value for the same attribute.")
           (:role :order :key "xslt-30" :fragment "creating-result-trees" :digest "3a053bd3ce491ff6" :xpath "//*[@id='err-XTDE1460']/ancestor::*[2]/*:p[12]" :hash "554d23465719a963" :quote "A serialization parameter specified in the parameter-document takes precedence over a value supplied directly as an attribute of xsl:result-document, which in turn takes precedence over a value supplied in the selected output definition")))

(:edge :occludes
 :case "C9"
 :components ("decimal format" "xsl:decimal-format")
 :property "attribute"
 :lens :stops
 :stop :merge
 :axis (:import-precedence)
 :coverage :per-attribute
 :tie (:rule :error :code "XTSE1290" :unless :a-nearer-layer-hides-both)
 :look-through :none
 :anchors ((:role :tie :key "xslt-30" :fragment "defining-decimal-format" :digest "3a053bd3ce491ff6" :xpath "//*[@id='dt-decimal-format']/ancestor::*[2]/*:p[14]" :hash "226187e4a2582886" :quote "It is a static error if a named or unnamed decimal format contains two conflicting values for the same attribute in different xsl:decimal-format declarations having the same import precedence, unless there is another definition of the same attribute with higher import precedence.")))

(:edge :occludes
 :case "C10"
 :components ("key" "xsl:key")
 :property nil
 :lens :stops
 :stop :union
 :note "several declarations of one name are all used; they must agree on collation (XTSE1220) and composite (XTSE1222). Equal names add up, they do not compete"
 :anchors ((:role :stop :key "xslt-30" :fragment "xsl-key" :digest "3a053bd3ce491ff6" :xpath "//*[@id='err-XTSE1210']/ancestor::*[2]/*:p[15]" :hash "156a0ae52d289c73" :quote "It is a static error if there are several xsl:key declarations in the same package with the same key name and different effective collations.")))

(:edge :occludes
 :case "C11"
 :components ("namespace alias" "xsl:namespace-alias")
 :property nil
 :lens :fits
 :axis (:import-precedence)
 :coverage :whole-per-literal-namespace-uri
 :tie (:rule :error :code "XTSE0810" :unless :a-nearer-layer-hides-both)
 :look-through :none
 :anchors ((:role :tie :key "xslt-30" :fragment "namespace-aliasing" :digest "3a053bd3ce491ff6" :xpath "//*[@id='dt-alias']/ancestor::*[2]/*:p[13]" :hash "2b0c6d77f0044416" :quote "with the same literal namespace URI and the same import precedence and different values for the target namespace URI, unless there is also an xsl:namespace-alias declaration with the same literal namespace URI and a higher import precedence.")))

(:edge :occludes
 :case "C12"
 :components ("whitespace stripping" "xsl:strip-space" "xsl:preserve-space")
 :property nil
 :lens :fits
 :axis (:import-precedence :priority)
 :coverage :whole-per-element-name
 :tie (:rule :error :code "XTSE0270")
 :look-through :none
 :note "the tie has no \"unless a nearer layer hides both\" escape (internal record of 2026-12-07 S3 candidate 3); it became a static error in 3.0"
 :anchors ((:role :tie :key "xslt-30" :fragment "strip" :digest "3a053bd3ce491ff6" :xpath "//*[@id='element-preserve-space']/ancestor::*[2]/*:p[10]" :hash "e0121d991a274a79" :quote "appears in both an xsl:strip-space and an xsl:preserve-space declaration if both have the same import precedence.")
           (:role :order :key "xslt-30" :fragment "incompatibilities" :digest "3a053bd3ce491ff6" :xpath "//*[@id='incompatibilities']/ancestor::*[2]/*:ol[1]/*:li[2]/*:p[1]" :hash "b6bed15a1912160a" :quote "It is now a static error if the same NameTest appears in both an xsl:strip-space and an xsl:preserve-space declaration with the same precedence and priority.")))

(:edge :occludes
 :case "C13"
 :components ("character map" "xsl:character-map")
 :property "character"
 :lens :fits
 :axis (:position-in-the-composed-list)
 :coverage :per-character
 :tie (:rule :last-wins)
 :look-through :none
 :note "a bare list: painter's order with no depth beyond position"
 :anchors ((:role :order :key "xslt-30" :fragment "character-maps" :digest "3a053bd3ce491ff6" :xpath "//*[@id='err-XTSE1600']/ancestor::*[2]/*:p[13]" :hash "07c157db6aac3a6b" :quote "In this situation, the last character mapping takes precedence.")))

(:edge :occludes
 :case "C14"
 :components ("namespace fixup")
 :property nil
 :lens :stops
 :stop :repair
 :note "constraint repair, not layering: which namespace nodes are added is implementation-dependent"
 :anchors ((:role :stop :key "xslt-30" :fragment "namespace-fixup" :digest "3a053bd3ce491ff6" :xpath "//*[@id='dt-namespace-fixup']/ancestor::*[2]/*:p[3]" :hash "a31de8342b69d361" :quote "The actual namespace nodes that are added to the tree by the namespace fixup process are implementation-dependent")))

(:edge :occludes
 :case "C15"
 :components ("static context" "default collation" "static-context default")
 :property "static-context component"
 :lens :fits
 :axis (:prolog :host-language :implementation)
 :coverage :whole-per-component
 :tie (:rule :error :code "XQST0038" :at :prolog)
 :look-through :none
 :note "the result can be read (fn:default-collation()), not looked behind"
 :anchors ((:role :order :key "xquery-31" :fragment "id-default-collation-declaration" :digest "99797a41766c6719" :xpath "//*[@id='doc-xquery31-DefaultCollationDecl']/ancestor::*[5]/*:p[1]" :hash "e73feb8f734a0541" :quote "A default collation declaration sets the value of the default collation in the static context, overriding any implementation-defined default.")
           (:role :tie :key "xquery-31" :fragment "id-default-collation-declaration" :digest "99797a41766c6719" :xpath "//*[@id='dt-default-collation-decl']/ancestor::*[2]/*:p[4]" :hash "8487ea60928e3fe8" :quote "If a Prolog contains more than one default collation declaration")
           (:role :order :key "xpath-31" :fragment "id-xp-evaluation-context-components" :digest "c3c6d5e89bf02f5a" :xpath "//*[@id='id-xp-evaluation-context-components']/ancestor::*[2]/*:table[1]/*:tbody[1]/*:tr[10]/*:td[2]" :hash "dc6589006589bd5c" :quote "overwriteable by implementation")))

(:edge :occludes
 :case "C16"
 :components ("standard attribute" "default-mode" "xpath-default-namespace" "expand-text" "version")
 :property "attribute"
 :lens :fits
 :axis (:element-nesting)
 :coverage :whole-for-the-subtree
 :tie (:rule :none-possible :why "one element carries an attribute once")
 :look-through :none
 :note "the scene-graph case: inheritance with local override, a stack per path"
 :anchors ((:role :order :key "xslt-30" :fragment "standard-attributes" :digest "3a053bd3ce491ff6" :xpath "//*[@id='dt-standard-attributes']/ancestor::*[2]/*:p[6]" :hash "cac6962d16d32b9d" :quote "The effective value of the attribute for a particular stylesheet element is determined by the innermost ancestor-or-self element on which the attribute appears.")))

(:edge :occludes
 :case "C17"
 :components ("variable" "xsl:variable" "xsl:param" "variable binding")
 :property nil
 :lens :fits
 :axis (:lexical-nesting)
 :coverage :whole-per-name-in-the-region
 :tie (:rule :not-an-error :local-shadows-global)
 :look-through :none
 :note "a scope stack: a shadowed binding cannot be reached"
 :anchors ((:role :order :key "xslt-30" :fragment "scope-of-variables" :digest "3a053bd3ce491ff6" :xpath "//*[@id='scope-of-variables']/ancestor::*[2]/*:p[6]" :hash "69dc31d45b884f22" :quote "In this case, the global binding will not be visible in the region of the stylesheet where it is shadowed by the other binding.")
           (:role :tie :key "xslt-30" :fragment "scope-of-variables" :digest "3a053bd3ce491ff6" :xpath "//*[@id='scope-of-variables']/ancestor::*[2]/*:p[6]" :hash "34d028037a03e811" :quote "It is not an error if a binding established by a local xsl:variable or xsl:param shadows a global binding.")))

(:edge :occludes
 :case "C18"
 :components ("mode" "xsl:mode")
 :property "attribute"
 :lens :stops
 :stop :merge
 :axis (:import-precedence)
 :coverage :per-attribute
 :tie (:rule :error :code "XTSE0545" :unless :a-nearer-layer-hides-both)
 :look-through :none
 :anchors ((:role :tie :key "xslt-30" :fragment "declaring-modes" :digest "3a053bd3ce491ff6" :xpath "//*[@id='dt-streamable-mode']/ancestor::*[2]/*:p[11]" :hash "85f23fe7bfb668db" :quote "It is a static error if for any named or unnamed mode, a package explicitly specifies two conflicting values for the same attribute in different xsl:mode declarations having the same import precedence, unless there is another definition of the same attribute with higher import precedence.")))
