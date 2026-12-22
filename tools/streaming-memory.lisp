;;;; tools/streaming-memory.lisp — what a streamed construct HOLDS, at two sizes
;;;;
;;;; The bounded-memory proof of docs/backlog/full-streaming.xhtml's drain
;;;; (intel-fs, 2026-10-21): each construct a drain item moves onto the
;;;; stream is run over a generated document at two sizes (5 MB and 50 MB,
;;;; depth three), streamed and on a tree, and the most live heap at any
;;;; point of the run is reported. Until G1 (2026-10-21) the stream source
;;;; read its input whole, so HELD was the peak minus the input's octets;
;;;; since G1 a pathname is read through a bounded window
;;;; (open-octet-window), and HELD counts the input: O(depth) when the
;;;; streamed construct is bounded — the same at every size — where the tree
;;;; route's grows with the document.
;;;;
;;;; PEAK: a sampling thread reads SB-KERNEL:DYNAMIC-USAGE every
;;;; millisecond while the nursery is held to 4 MB (BYTES-CONSED-BETWEEN-
;;;; GCS); a full GC runs first, and the baseline is subtracted. It counts
;;;; garbage an older generation has not yet collected. HELD is LIVE data:
;;;; the usage just after a full GC every 0.25 s, timed by the sampler and
;;;; run on the measuring thread (%PEAK-DURING).
;;;;
;;;; The gate runs GATE in a fresh child SBCL (verify-everything's
;;;; STREAMING-MEMORY-SUITE, the x86-64 Linux machine day9 item 00): GATE's third value, its
;;;; rows, is read back from the child's printed result.
;;;;
;;;; GATE (suite streaming-memory): held at 50 and 100 MB, bounded and
;;;; flat, for *GATE-SELECTS*, with a tree-route control that must grow;
;;;; then each claim of *GATE-CLAIMS* (F2, GR1, GV: afl-mp M1, 2026-10-24),
;;;; each with its own control on its own route.
;;;;
;;;;   (asdf:load-system "cl-xml-vocabularies/xquery")
;;;;   (load "tools/streaming-memory.lisp")
;;;;   (streaming-memory:run :selects '("sum(account/t ! xs:decimal(@v))"))
;;;;   (streaming-memory:gate)

(defpackage #:streaming-memory
  (:use #:cl)
  (:local-nicknames (#:nav #:cl-xml-vocabularies/dom) (#:xslt #:cl-xml-vocabularies/xslt))
  (:export #:run #:measure #:write-document #:gate #:*gate-selects* #:*gate-claims*))

(in-package #:streaming-memory)

(defun write-document (path megabytes)
  "PATH: <account> holding <t v=… d=…><n>…</n><m>…</m></t> rows — depth
   three — until the file is MEGABYTES long. Returns the byte count."
  (with-open-file (o path :direction :output :if-exists :supersede :external-format :utf-8)
    (write-string "<account>" o)
    (loop for i from 1
          while (< (file-position o) (* megabytes 1000000))
          do (format o "<t v='~d.~2,'0d' d='2026-10-~2,'0d'><n>row ~d</n><m>memo for row ~d, text enough to weigh</m></t>~%"
                     (mod i 997) (mod i 100) (1+ (mod i 28)) i i))
    (write-string "</account>" o)
    (file-position o)))

(defun %stylesheet (href select)
  "The measured stylesheet: SELECT under xsl:value-of, or SELECT itself
   when it is an instruction (`<xsl:copy-of select=…/>': G3, 2026-10-21,
   a grounded selection under the instructions that iterate one). A
   SELECT that opens with xsl:function declarations has them placed at
   the top level and the rest measured as above (G25, 2026-10-25: a
   stylesheet function in a map operand), or with named templates
   (internal record of 2026-12-02 H12: a template called with a streamed with-param), or with
   accumulators, which the source document then uses (internal record of 2026-12-03 H12:
   accumulator-after; `#all' is none where none is declared)."
  (let* ((close (cond ((eql 0 (search "<xsl:function" select)) "</xsl:function>")
                      ((eql 0 (search "<xsl:template" select)) "</xsl:template>")
                      ((eql 0 (search "<xsl:accumulator" select)) "</xsl:accumulator>")))
         (end (and close (search close select :from-end t)))
         (decls (if end (subseq select 0 (+ end (length close))) ""))
         (body (if end (subseq select (+ end (length close))) select)))
    (format nil "<xsl:stylesheet version='3.0' xmlns:xsl='http://www.w3.org/1999/XSL/Transform'
     xmlns:xs='http://www.w3.org/2001/XMLSchema'>
  <xsl:output method='text'/>~a
  <xsl:template name='main'>
    <xsl:source-document streamable='yes' use-accumulators='#all' href='~a'>~a</xsl:source-document>
  </xsl:template></xsl:stylesheet>"
            ;; HREF as a URI by the engine's one rule (internal record of 2026-12-16): `file://'
            ;; + a namestring put a Windows drive in the authority, refused
            ;; (internal record of 2026-12-15 R6) — streaming-memory's child died on it
            decls (cl-xml-vocabularies/fn::path-to-file-uri href)
            (if (eql 0 (search "<xsl:" body))
                body
                (format nil "<xsl:value-of select=\"~a\"/>" body)))))

(defun write-schema (path)
  "PATH: the schema WRITE-DOCUMENT's rows are valid against — @v
   xs:decimal, @d xs:date, n and m xs:string — for the validated principal
   route (GV, 2026-10-21)."
  (with-open-file (o path :direction :output :if-exists :supersede :external-format :utf-8)
    (write-string "<xs:schema xmlns:xs='http://www.w3.org/2001/XMLSchema'>
  <xs:element name='account'><xs:complexType><xs:sequence>
    <xs:element name='t' minOccurs='0' maxOccurs='unbounded'><xs:complexType><xs:sequence>
      <xs:element name='n' type='xs:string'/><xs:element name='m' type='xs:string'/></xs:sequence>
      <xs:attribute name='v' type='xs:decimal'/><xs:attribute name='d' type='xs:date'/>
    </xs:complexType></xs:element></xs:sequence></xs:complexType></xs:element>
</xs:schema>" o))
  path)

(defun %principal-stylesheet (schema select)
  "SELECT over the PRINCIPAL source, from an unnamed streamable mode's `/'
   template, SCHEMA imported (GV, 2026-10-21)."
  (format nil "<xsl:stylesheet version='3.0' xmlns:xsl='http://www.w3.org/1999/XSL/Transform'
     xmlns:xs='http://www.w3.org/2001/XMLSchema'>
  <xsl:import-schema schema-location='~a'/>
  <xsl:output method='text'/>
  <xsl:mode streamable='yes'/>
  <xsl:template match='/'><xsl:value-of select=\"~a\"/></xsl:template></xsl:stylesheet>"
          ;; SCHEMA as a URI by the engine's one rule (internal record of 2026-12-16)
          (cl-xml-vocabularies/fn::path-to-file-uri schema) select))

(defun %peak-during (thunk &key (live-every 0.25))
  "(values VALUE PEAK LIVE): THUNK's value; the most dynamic usage seen
   while it ran, above the usage after a full GC before it; and the most
   LIVE data seen — the usage just after a full GC, every LIVE-EVERY
   seconds (2026-10-21, G1). PEAK counts garbage an older generation has
   not yet collected, which grows with the run's length whatever the run
   holds; LIVE does not, and is what the bounded-memory gate judges.

   The sampler TIMES the full GC; the MEASURING THREAD runs it, delivered by
   INTERRUPT-THREAD at that thread's next safe point (the x86-64 Linux machine day9 item 00,
   2026-10-22). Until then the sampler ran (sb-ext:gc :full t) itself,
   beside the stream's producer and consumer: gate m10i (arm64 macOS, SBCL
   2.6.9) died there once, `misuse of mprotect() on dynamic space', in
   %SS-REFILL under this function. Measured on the x86-64 Linux machine against the gate's
   falsifications, the same judgement either way: the bounded selects held
   1.1-2.2 MB at 50 and 100 MB (0.8-2.4 MB before), and the whole-document
   hold `count(account/t/(n | m))' read 599 MB / 1.19 GB (568 MB / 1.17 GB
   before), red. Readings after the GCs a run makes anyway (*AFTER-GC-
   HOOKS*, no forced GC) were refused: after a nursery collection the
   usage counts older garbage, and bounded selects read 33-48 MB."
  (sb-ext:gc :full t)
  (let* ((base (sb-kernel:dynamic-usage))
         (peak base)
         (live base)
         (done nil)
         (me sb-thread:*current-thread*)
         (old (sb-ext:bytes-consed-between-gcs))
         (sampler (sb-thread:make-thread
                   (lambda ()
                     (let ((next (+ (get-internal-real-time)
                                    (* live-every internal-time-units-per-second))))
                       (loop until done
                             do (setf peak (max peak (sb-kernel:dynamic-usage)))
                                (when (>= (get-internal-real-time) next)
                                  (unless done
                                    (sb-thread:interrupt-thread
                                     me (lambda ()
                                          (unless done
                                            (sb-ext:gc :full t)
                                            (setf live (max live (sb-kernel:dynamic-usage)))))))
                                  (setf next (+ (get-internal-real-time)
                                                (* live-every internal-time-units-per-second))))
                                (sleep 0.001))))
                   :name "streaming-memory sampler")))
    (setf (sb-ext:bytes-consed-between-gcs) (* 4 1024 1024))
    (let ((v nil))
      (unwind-protect (setf v (funcall thunk))
        (setf done t)
        (sb-thread:join-thread sampler)
        (setf (sb-ext:bytes-consed-between-gcs) old))
      (values v (- peak base) (- live base)))))

(defun measure (select path &key (streamed t) schema)
  "(:STREAMED S :VALUE V :PEAK BYTES :DEGRADES … :DOORS …) for SELECT over
   PATH, under *STREAM-EXECUTION* STREAMED: read by xsl:source-document, or,
   given SCHEMA, as the PRINCIPAL source validated strictly against it
   (XSLT:TRANSFORM's STREAMED-SOURCE-VALIDATION; GV, 2026-10-21)."
  (let ((ss (nav:parse-xml (if schema
                               (%principal-stylesheet (namestring schema) select)
                               (%stylesheet (namestring path) select))))
        (xslt::*stream-execution* streamed))
    (xslt::reset-stream-counters)
    (multiple-value-bind (out peak live)
        (%peak-during (lambda ()
                        (let ((r (if schema
                                     (xslt:transform ss nil :streamed-source path
                                                            :streamed-source-validation :strict
                                                            :build-tree :yes)
                                     (xslt:transform ss nil :initial-template "main" :build-tree :yes))))
                          (if (nav:node-p r) (nav:string-value r) (princ-to-string r)))))
      (let ((counters (xslt::stream-counters)))
        (list :streamed streamed :value (subseq out 0 (min 40 (length out))) :peak peak :live live
              :degrades (getf counters :degrades) :doors (getf counters :doors))))))

(defun private-directory ()
  "This process's own directory for the generated documents, under the
   temporary directory and named by its process id. The documents' names
   are fixed (streaming-memory-50.xml …), so two images measuring at once
   in one temporary directory — two gates on one gate host, or a gate
   beside a hand run — wrote each other's input: measured 2026-10-22 (the x86-64 Linux machine
   day9 item 00), a child died of SCAFFOLD-ERROR mid-document."
  (merge-pathnames (format nil "streaming-memory-~d/" (sb-unix:unix-getpid))
                   (uiop:temporary-directory)))

(defun run (&key selects (sizes '(5 50)) (tree t) (stream *standard-output*)
                 (dir (private-directory)) (route :source-document))
  "For each SELECT and size, the streamed run and (TREE) the tree run, one
   SM line each: size, route, peak, HELD and degrades. HELD is the most LIVE
   data the run held (%PEAK-DURING), the INPUT'S OCTETS COUNTED — since G1
   (2026-10-21) a stream reads its input through a bounded window, so a
   streamed construct that is bounded holds the same at every size. ROUTE :SOURCE-DOCUMENT reads the document by
   xsl:source-document; :PRINCIPAL as the principal source validated
   against WRITE-SCHEMA's schema (GV, 2026-10-21). Returns the list of
   (SELECT SIZE ROUTE PEAK HELD DEGRADES DOORS VALUE): DOORS and VALUE,
   MEASURE's, since afl-mp M1 (2026-10-24), so a claim's cells can say
   which door opened and what the run answered."
  (ensure-directories-exist dir)
  (let ((rows '())
        (schema (and (eq route :principal)
                     (write-schema (merge-pathnames "streaming-memory.xsd" dir)))))
    (unwind-protect
         (dolist (mb sizes)
           (let ((path (merge-pathnames (format nil "streaming-memory-~d.xml" mb) dir)))
             (write-document path mb)
             (unwind-protect
                  (dolist (select selects)
                    (dolist (streamed (if tree '(t nil) '(t)))
                      (let* ((m (measure select path :streamed streamed :schema schema))
                             (held (getf m :live)))
                        (format stream "~&SM ~3d MB ~:[tree  ~;stream~]~@[ ~(~a~)~] peak ~11:d held ~11:d degrades ~s value ~s  ~a~%"
                                mb streamed (and schema route) (getf m :peak) held (getf m :degrades) (getf m :value) select)
                        (push (list select mb (if streamed :stream :tree) (getf m :peak) held (getf m :degrades)
                                    (getf m :doors) (getf m :value))
                              rows))))
               (ignore-errors (delete-file path)))))
      (when schema (ignore-errors (delete-file schema))))
    (nreverse rows)))

(defparameter *gate-selects*
  '("empty(account/t[@v = '-1'])"
    "empty(account/t ! (if (@v = '-1') then 1 else ()))"
    "empty(account/t ! (if (string(.) = '-1') then 1 else ()))"
    "sum(account/t/@v)"
    "count(account/t)"
    "avg(account/t ! xs:decimal(@v))"
    "<xsl:copy-of select='count(account/t)'/>"
    "<xsl:for-each select='max(account/t/@v)'><xsl:value-of select='. + 1'/></xsl:for-each>"
    "sum(account/t/n/string-length())"
    "count(account/t/m/data()[. = 'x'])"
    "count((account/t, 1))"
    "sum((0.5, account/t/@v))"
    "sum(account/t/n/../@v)"
    "count(account/t/m/ancestor-or-self::*/@d)"
    "account/t instance of element(t)+"
    "/account/t[1] ! (if (n) then 0 else 1)"
    "count(account/t ! (n, 1))"
    "sum(//m/text() ! string-length(.))"
    "sum(account/t/@v except ())"
    "count((account/t)[position() mod 2 = 0])"
    "<xsl:for-each select='copy-of(account/t)'><xsl:if test=\"n = 'row 0'\">x</xsl:if></xsl:for-each>"
    "count(tail(account/t)/m)"
    "count(account/t/copy-of()[n = 'row 0'])"
    "sum(account/t/@v treat as attribute(v)*)"
    "<xsl:variable name='g' as='element()*'><g/></xsl:variable><xsl:value-of select='count(account/t union $g)'/>"
    "<xsl:variable name='c' select='true()'/><xsl:value-of select='count(if ($c) then account/t else ())'/>"
    "<xsl:variable name='g' as='element()*'><g/><h/></xsl:variable><xsl:value-of select='count(insert-before($g, 2, account/t))'/>"
    "<xsl:variable name='c' select='false()'/><xsl:value-of select='count(if ($c) then account/t else account/t/n)'/>"
    "count(account/t union account/t/n)"
    "<xsl:variable name='g' as='element()'><g/></xsl:variable><xsl:value-of select='count((account/t/n/parent::*, $g) ! name())'/>"
    "count(snapshot(account/t/n)/ancestor::account)"
    "count((account/t/n/ancestor::* intersect account/t/m/ancestor::*) ! name())"
    "sum(account/t/n/../@v except account/t[1]/m/../@v)"
    "sum(account/t[position() mod 10 = 1]/@v)"
    "count(account/descendant::t[@v > 1][position() mod 3 = 0])"
    "<xsl:variable name='g' as='element()*'><t><n/></t></xsl:variable><xsl:value-of select='count(($g, account/t)/n)'/>"
    "sum(tail(data(account/t/@v)))"
    "count((account//q | account//text()[. = 'x']) treat as text()*)"
    "count(account/t ! (n | m))"
    "sum(account/t/n ! ancestor::* ! @v ! number(.))"
    "sum(account/t ! count(ancestor-or-self::*/namespace::*))"
    "<xsl:function name='Q{urn:g25}depth' as='xs:integer' streamability='inspection'><xsl:param name='n' as='node()'/><xsl:sequence select='count($n/ancestor-or-self::*)'/></xsl:function>sum(account/t ! Q{urn:g25}depth(.))"
    "(if (account/t[@v = '-1']) then 0 else 1) ! (. + 1)"
    "count(account/t/n ! ancestor::*)"
    "count([account/t/@v/data(), 0]?*[position() mod 2 = 0])"
    "<xsl:function name='Q{urn:l1}add' as='xs:decimal'><xsl:param name='a' as='xs:decimal'/><xsl:param name='b' as='xs:decimal'/><xsl:sequence select='$a + $b'/></xsl:function>fold-left(account/t/@v/data(), 0, Q{urn:l1}add#2)"
    "count(account/t ! tokenize(., ' ')[position() mod 2 = 0])"
    "<xsl:copy select='account'><xsl:value-of select='count(t)'/></xsl:copy>"
    "<xsl:copy select='account/t[1]/n'><xsl:value-of select='string-length(.)'/></xsl:copy>"
    "<xsl:for-each-group select='account/t' group-adjacent='(position() - 1) idiv 1000'><g><xsl:for-each select='current-group()'><xsl:if test=\"n = 'row 7'\"><xsl:value-of select='@v'/></xsl:if></xsl:for-each></g></xsl:for-each-group>"
    "<xsl:for-each-group select='account/t/copy-of()' group-adjacent='(position() - 1) idiv 1000'><xsl:for-each select=\"current-group()[n = 'row 7']\"><xsl:value-of select='@v'/></xsl:for-each></xsl:for-each-group>"
    "<xsl:element name='o'><xsl:sequence select=\"account/t[@v = '7.07']/m/data()\"/><xsl:on-empty>none</xsl:on-empty></xsl:element>"
    "<xsl:for-each-group select='account/t' group-adjacent=\"(position() - 1) idiv 1000, 'k'\" composite='yes'><xsl:value-of select='current-grouping-key()[1], count(current-group())' separator=':'/>;</xsl:for-each-group>"
    "count(tail(account/t)[position() mod 2 = 0])"
    "sum(for $x in account/t/@v/data() return $x * 2)"
    "<xsl:copy-of select=\"count([copy-of(account/t[@v = '7.07']), 0]?1)\"/>"
    "<xsl:for-each select=\"account/t\"><xsl:variable name=\"m\" select=\"map{'n': string(n), 'v': string(@v)}\"/><xsl:if test=\"$m?n = 'row 7'\"><xsl:value-of select=\"$m?v\"/></xsl:if></xsl:for-each>"
    "<xsl:copy-of select=\"account/t[@v = '7.07']\" validation=\"lax\"/>"
    "<xsl:fork><xsl:sequence select='sum(outermost(//t)/@v)'/><xsl:sequence select='count(account/t/n/string())'/></xsl:fork>"
    "<xsl:variable name='v' as='xs:anyAtomicType*'><xsl:sequence select=\"account/descendant::t[@v = '7.07']/data(.)\"/></xsl:variable><xsl:value-of select='$v'/>"
    "<xsl:element name='o'><xsl:sequence select='account/t/q'/><xsl:on-empty>none</xsl:on-empty></xsl:element>"
    "count((. | account/t) ! name())"
    "<xsl:function name='Q{urn:p0717}cd' as='xs:integer' streamability='absorbing'><xsl:param name='n' as='node()*'/><xsl:sequence select='count($n/descendant::*)'/></xsl:function>sum(account/t ! Q{urn:p0717}cd(.))"
    "<xsl:for-each-group select='account/t' group-adjacent='(position() - 1) idiv 1000'><xsl:variable name='m' select=\"map{'n': count(current-group()), 's': sum(current-group()/@v)}\"/><xsl:if test='$m?n ne 1000'>[<xsl:value-of select='$m?n'/>]</xsl:if></xsl:for-each-group>"
    "<xsl:for-each-group select='account/t' group-adjacent='(position() - 1) idiv 1000'><xsl:if test='sum(current-group()/@v/xs:decimal(.)) lt 0'>x</xsl:if></xsl:for-each-group>"
    "<xsl:for-each-group select='account/t' group-adjacent='(position() - 1) idiv 1000'><xsl:variable name='s' as='xs:string'><xsl:value-of select='current-grouping-key(), count(current-group()/@v/xs:decimal(.))'/></xsl:variable><xsl:if test='$s eq \"\"'>x</xsl:if></xsl:for-each-group>"
    "<xsl:for-each-group select='account/t' group-adjacent='(position() - 1) idiv 1000'><xsl:copy><xsl:value-of select='count(current-group()) lt 1000'/></xsl:copy></xsl:for-each-group>"
    "<xsl:for-each-group select='account/t' group-adjacent='(position() - 1) idiv 1000'><g><xsl:fork><xsl:sequence><xsl:value-of select='count(current-group()) lt 1000'/></xsl:sequence><xsl:sequence><xsl:value-of select='exists(current-group()[2])'/></xsl:sequence></xsl:fork></g></xsl:for-each-group>"
    "<xsl:element name='g'><xsl:for-each-group select='account/t' group-adjacent='(position() - 1) idiv 1000'><xsl:for-each select='current-group()'><xsl:if test=\"n = 'row 7'\"><xsl:value-of select='@v'/></xsl:if></xsl:for-each></xsl:for-each-group></xsl:element>"
    "<xsl:element name='o'><xsl:for-each-group select='account/t' group-adjacent='(position() - 1) idiv 1000'><xsl:choose><xsl:when test=\"@v = '7.07'\"><xsl:for-each select='current-group()'><xsl:value-of select='@v'/></xsl:for-each></xsl:when><xsl:otherwise><xsl:value-of select='count(current-group()) lt 1000'/></xsl:otherwise></xsl:choose></xsl:for-each-group></xsl:element>"
    "<xsl:function name='Q{urn:p0721}avg' as='xs:decimal?'><xsl:param name='in' as='xs:decimal*'/><xsl:sequence select='avg($in)'/></xsl:function>Q{urn:p0721}avg(account/t[@v = '7.07']/@v)"
    "<xsl:function name='Q{urn:p0721}cd' as='xs:integer' streamability='absorbing'><xsl:param name='n' as='node()'/><xsl:sequence select='1 + sum($n/* ! Q{urn:p0721}cd(.))'/></xsl:function>sum(account/t ! Q{urn:p0721}cd(.))"
    "sum(account/t ! (if (has-children(.)) then count(./*) else 0))"
    "<xsl:function name='Q{urn:p0721}n' as='xs:integer'><xsl:param name='e'/><xsl:sequence select='count($e)'/></xsl:function>Q{urn:p0721}n(copy-of(account/t[@v = '7.07']))"
    "<xsl:for-each select=\"account/t[@v = '7.07']\"><xsl:value-of select='count(copy-of()/n)'/></xsl:for-each>"
    "<xsl:for-each select=\"account/t[@v = '7.07']\"><xsl:for-each select='ancestor-or-self::node()'><xsl:value-of select='position() != last()'/></xsl:for-each></xsl:for-each>"
    "sum(account/t ! (let $p := number(@v) return $p * 2))"
    "<xsl:for-each select=\"account/t[@v = '7.07']\"><xsl:copy-of select='current()/n'/></xsl:for-each>"
    "<xsl:template name='Q{urn:p0721}w'><xsl:context-item use='absent'/><xsl:param name='v' as='xs:string'/><xsl:if test=\"$v = 'row 7'\">7</xsl:if></xsl:template><xsl:for-each select='account/t'><xsl:call-template name='Q{urn:p0721}w'><xsl:with-param name='v' select='n'/></xsl:call-template></xsl:for-each>"
    "<xsl:element name='a'><xsl:sequence select='()'/><xsl:on-empty select=\"account/t[@v = '7.07']/n\"/></xsl:element>"
    "<xsl:for-each-group select='account/t' group-adjacent='(position() - 1) idiv 100'><xsl:for-each select='current-group()!copy-of()'><xsl:if test=\"n = 'row 7'\"><xsl:value-of select='@v'/></xsl:if></xsl:for-each></xsl:for-each-group>"
    "<xsl:function name='Q{urn:p0721}kids' as='element()*' streamability='shallow-descent'><xsl:param name='n' as='node()'/><xsl:sequence select='$n/n'/></xsl:function>count(account/t/Q{urn:p0721}kids(.))"
    "sum(account/t ! (if (@v = '7.07') then string-length(n) else count(tokenize(m, ' '))))"
    "<xsl:function name='Q{urn:p0722}k' as='xs:integer'><xsl:sequence select='42'/></xsl:function>count(account/t[position() ne Q{urn:p0722}k()])"
    "count(account/t[position() le 3 or @v = '7.07'])"
    "count(account/t/(@v/string(), n/string()))"
    "<xsl:for-each select='account/t'><xsl:variable name='m' as='map(*)'><xsl:map><xsl:map-entry key='n' select='1'/><xsl:map-entry key='@v' select='2'/></xsl:map></xsl:variable><xsl:if test=\"$m('row 7')\"><xsl:value-of select='@v'/></xsl:if></xsl:for-each>"
    "<xsl:variable name='g' as='element()'><t v='0.5'><n>g</n></t></xsl:variable><xsl:value-of select='count(insert-before($g, 2, account/t)/n)'/>"
    "<xsl:function name='Q{urn:p0731}len' as='xs:integer' streamability='absorbing'><xsl:param name='n' as='element()'/><xsl:sequence select='string-length($n)'/></xsl:function>sum(account/t ! Q{urn:p0731}len(n))"
    "<xsl:function name='Q{urn:p0731}txt' as='node()*' streamability='shallow-descent'><xsl:param name='n' as='node()'/><xsl:sequence select='$n/text()'/></xsl:function>count(account/t/Q{urn:p0731}txt(n[1]))"
    "<xsl:function name='Q{urn:p0731}g' as='node()' streamability='filter'><xsl:param name='n' as='node()'/><xsl:sequence select='$n[@v]'/></xsl:function>count(account/t ! Q{urn:p0731}g(.) / n)"
    "<xsl:template name='Q{urn:p0731}k'><xsl:context-item use='absent'/><xsl:param name='v'/><xsl:if test=\"$v = '7.07'\">[7]</xsl:if></xsl:template><xsl:for-each select='account/t'><xsl:call-template name='Q{urn:p0731}k'><xsl:with-param name='v' select='string(@v)'/></xsl:call-template></xsl:for-each>"
    "<xsl:for-each-group select='account/t' group-adjacent='@d'><xsl:variable name='vs' select='current-group()/(+@v)'/><xsl:if test='sum($vs) = 7.07'>[7]</xsl:if></xsl:for-each-group>"
    "<xsl:for-each-group select='account/t/@v' group-adjacent='.'><xsl:if test=\". = '7.07'\">{<xsl:value-of select='current-group()/../@d'/>}</xsl:if></xsl:for-each-group>"
    "<xsl:for-each select='account/t/n/ancestor::t'><xsl:if test=\"@v = '7.07'\">[<xsl:value-of select='@v'/>]</xsl:if></xsl:for-each>"
    "<xsl:accumulator name='s' initial-value='0' streamable='yes'><xsl:accumulator-rule match='t' select='$value + number(@v)'/></xsl:accumulator><xsl:accumulator name='c' initial-value='0' streamable='yes'><xsl:accumulator-rule match='t' select='$value + 1'/></xsl:accumulator><xsl:value-of select='accumulator-after(\"s\")'/>:<xsl:value-of select='round(accumulator-after(\"s\") div accumulator-after(\"c\"), 2)'/>"
    "<xsl:for-each-group select='account/t' group-adjacent='@d'><xsl:if test=\"current-grouping-key() = '2026-10-08'\">{<xsl:value-of select=\"count(insert-before(current-group()/string(@v), 2, 'x'))\"/>}</xsl:if></xsl:for-each-group>"
    "count(filter(copy-of(account/t), function($t) { $t/@v = '7.07' }))")
  "The constructs the memory gate holds bounded: the stream's floor (a
   filtered path), F1's simple map with a motionless and a consuming
   operand, and G2's folds — a sum compacted by chunks, a count, an
   average's running total (2026-10-21; until G2 each held one value per
   row: 43 and 100 MB at 50 and 100 MB for the sum, 197 and 436 MB for
   the count) — and G3's grounded selections under xsl:copy-of and
   xsl:for-each (until G3 a whole-document snapshot: 494 MB and 1.10 GB at
   50 and 100 MB for the copy-of, 639 MB and 1.26 GB for the for-each),
   and G4's paths ending in an atomizing step, walked as maps (until G4
   607 MB and 1.22 GB for the string-length sum, 644 MB and 1.30 GB for
   the filtered data() count), and G5's commas around one kernel (until
   G5 494 MB and 1.07 GB for the count, 631 MB and 1.26 GB for the sum),
   and G6's climbing paths (until G6 607 MB and 1.28 GB for ../@v, 599
   MB and 1.23 GB for ancestor-or-self::*/@d), and G7's instance of,
   folded, and G8's rooted path classified under the document node (until
   G8 free-ranging, a whole-document snapshot: 494 MB and 986 MB), and
   G9's map whose right-hand operand is a kernel, walked per item (until
   G9 a whole-document snapshot: 561 MB and 1.16 GB), and G13's
   fn:copy-of walked as an instruction's whole selection (until G13 a
   whole-document snapshot: 264 MB and 504 MB at 5 and 10 MB, and not done
   in 25 minutes at 50 MB), and G14's paths walked as the maps they
   equal — a first-step kernel, a copying last step (until G14 60 and 100
   MB, 62 and 127 MB at 5 and 10 MB), and G15's treat as, each item
   checked on the walk (until G15 64 and 113 MB at 5 and 10 MB), and G16's
   union beside a grounded operand, G17's conditional with one kernel
   branch, and G18's fn:insert-before with the kernel inserted, and G19's
   conditional with two kernel branches, only the chosen one walked, and
   G20's set operator over two kernels, one walker's two branches, and
   C1's comma around one climbing kernel, and S1's fn:snapshot, each
   snapshot grafted under its ancestors' copies as it is delivered, and
   G21's set operators over two climbing operands, the ancestors held
   only while undecided: O(depth), and P2's position-only predicate in a
   child step, and P3's positions per predicate and over a descendant
   step, and U1's comma beside a grounded operand as a path's first
   step, and D1's fn:data under fn:tail as the map it equals, and T1's
   treat as over a nesting operand to a childless type, and M1's set
   kernel as a map's right-hand operand, and G22's map operands typed
   under the posture of the one before, an item's ancestors and their
   attributes read where it stands, and G23's namespace axis in a map
   operand, read from the start tag, and G25's stylesheet function in a
   map operand, typed by its category, and G24's map over a grounded
   conditional, its condition the kernel, and G26's open ancestors
   counted where they stand, and A1's wildcard lookup on a square array,
   the comma it equals, and L1's grounded kernel under fn:fold-left, each
   chunk folded into one accumulator, and T2's filter over a grounded head,
   each item's string value tokenized as it arrives (until T2 a snapshot
   of each item's subtree: 202 and 411 MB at 5 and 10 MB), and CS1's
   xsl:copy/@select, a child or a path, its body consuming the selected
   node's subtree and the rest of the selection read on to its end, and
   CS2's group body: an xsl:for-each over current-group() run on each
   member as it passes, a grounded population (copies, a group's worth
   held), and xsl:sequence collected over a grounded select, and
   internal record of 2026-12-02's composite grouping key, the group door's own (until then
   the tree path: a whole-document snapshot), and internal record of 2026-12-02's filter of a
   filter, the one filter it is, and its for expression over a grounded
   binding, the simple map it is, and its grounded selection over a square
   array constructor, the copies kept in a member — the members are
   HELD, as the array asks; counted here, they hold one row at a time —
   and its map constructor with two consuming entries, computed in one
   pass per item, and its validated xsl:copy-of, each node's copy
   validated as it arrives, and internal record of 2026-12-02's tee: two kernels in one
   xsl:fork, one an fn:outermost and one a map over string() that each
   handed its items over open, walked as the copy-of map and the
   outermost walk they equal, and internal record of 2026-12-02's sequences kept as items: a
   typed variable holding a map of data(.) over a descendant step, each
   item absorbed where it may nest, and an xsl:on-empty's collected child
   path, each item the walk's own snapshot, and its set operator beside
   the context node, `.' one walker's self::node() branch, and its
   absorbing stylesheet function of one expression, inlined at its call,
   and its map constructor in a group body, each entry an operand of the
   group's pass, and its group item kernel `./@a/f(.)' walked as the map
   it equals, and a comma in a group body, its kernel under the comma's
   own usage, and an xsl:copy without select in a group body, walked
   through, and an xsl:fork there, its operands the body's own, and a
   per-member xsl:for-each at the top of a group body writing into an
   element, and an xsl:choose in a group body decided at its first member,
   the untaken branch's operands not read, and internal record of 2026-12-02's stylesheet
   function whose parameter is atomic, its streamed argument absorbed,
   and its recursive function called on the context node, its body run
   with the node as focus, and its fn:has-children beside a kernel,
   decided before the walk, and its copy passed to a stylesheet
   function, walked, and its copy of the context node, a copy of
   self::node(), and its fn:last() over a known size, and its let
   over a streamed node, the binding an operand, and its fn:current()
   at a select's outer focus, read as `.', and its with-param to an
   atomic template parameter, absorbed, and its xsl:on-empty select
   kept as the walk's own snapshots, and its map of copies over a
   group's members, a copy (a group's copies held, 100 rows), and its
   path-step function inlined, its path spliced, and its conditional
   decided first, the chosen branch through the door, and internal record of 2026-12-03's
   stylesheet function call in a positional predicate, position-only,
   and its motionless predicate that reads the position, counted, and
   its path ending in a sequence of atomic steps, walked as its map, and
   its xsl:map-entry keys over a streamed item, absorbed, and internal record of 2026-12-03's
   fn:insert-before as a path's first step, walked as a union, and an
   inlined function whose node parameter of one item is converted by the
   walk, and one as an expression step after a striding prefix, a map,
   and a filter function declared node() over `.' heading a path, and a
   call on a named template whose context item is absent, and an atomic
   path over current-group() bound to a variable, absorbed, and a climb
   from each group member to its parent's attribute, and xsl:for-each
   over a climbing select with a motionless body, and two
   accumulator-after calls in one expression, one drain, and a group
   kernel's atomic deliveries under fn:insert-before, absorbed, and
   fn:filter over walked copies.
   Each runs streamed with no degrade.")

(defparameter *gate-claims*
  '((:claim "F2" :control-sizes (20 40)
     :selects ("count(outermost(account/t))"
                           "count(outermost(//n))"
                           ;; a decimal bound: integer bounds are rewritten
                           ;; to G12's positional filter before the walk
                           ;; (%STREAM-NORMALIZE-FOCUS-CALLS), so only this
                           ;; spelling reaches F2's position test
                           ("count(subsequence(account/t, 1.5, 3))" :value "3")
                           "exists(one-or-more(account/t))"
                           "count(remove(account/t, 1))"))
    ;; GR1's control at 20 -> 40 MB, as F2's and the drain's (2026-12-01,
    ;; i384): internal record of 2026-12-01 made its tree route fast enough to end before the
    ;; sampler's first full GC at 5 -> 10 MB, reading HELD 0 and 0.
    ;; internal record of 2026-12-02 H5: each item the walk's own fn:snapshot, through the
    ;; expression door (:KERNEL), no degrade
    (:claim "GR1" :door :kernel :control-sizes (20 40)
     :selects (("<xsl:element name='a'><xsl:sequence select=\"account/t[@v = '0.00']/n\"/><xsl:on-empty>none</xsl:on-empty></xsl:element>"
                :value "row 99700")
               ("<xsl:element name='a'><xsl:on-non-empty>some: </xsl:on-non-empty><xsl:sequence select=\"account/t[@v = '0.00']/n\"/></xsl:element>"
                :value "some: row 99700")
               ("<xsl:element name='a'><xsl:sequence select=\"account/t/zz\"/><xsl:on-empty>none</xsl:on-empty></xsl:element>"
                :value "none")))
    (:claim "GV" :route :principal :door :principal-validation
     :selects (("empty(account/t[not(data(@v) instance of xs:decimal)])" :value "true"))))
  "The drained constructs whose memory proof is a CLAIM of its own, each
   with its own tree-route control (afl-mp M1, 2026-10-24; until then F2, GV
   and GR1 had no gate cell — docs/backlog/full-streaming.xhtml, Distance to
   done). Each claim is (:CLAIM NAME :SELECTS … [:ROUTE R] [:DOOR D]
   [:DEGRADES REASONS] [:CONTROL-SIZES (A B)]); a select is a string or
   (STRING :VALUE PREFIX).

   F2: the filter functions and fn:outermost, walked (XSLT 3.0 §19.8.9.15:
   over a crawling argument the result is striding — `outermost(//n)').

   GR1: a collected xsl:sequence of streamed nodes (xsl:element's
   xsl:on-empty / xsl:on-non-empty: si-on-empty-022/024, si-on-non-empty-022/
   024, and -021's empty selection), each item snapshotted as it is
   delivered. That route COLLECTS its items, so it holds O(results); the
   cells select one row in 99,700 (@v = '0.00': 5 rows at 50 MB, 10 at
   100 MB) or none, so HELD is O(depth). Since internal record of 2026-12-02 H5 each item's
   snapshot is the walk's own (snapshot(select) through the expression
   door, :KERNEL), no degrade at all; until then the per-item snapshot was
   a counted degrade, the door :TRANSMISSION.

   GV: the principal source streamed and validated strictly against
   WRITE-SCHEMA's schema; the value is true only if every @v is annotated
   xs:decimal, and the door :PRINCIPAL-VALIDATION says the validating tap
   was installed.")

(defun %held (rows select size route)
  "HELD of the row of SELECT at SIZE on ROUTE, in RUN's ROWS."
  (fifth (find-if (lambda (r) (and (equal (first r) select) (= (second r) size)
                                   (eq (third r) route)))
                  rows)))

(defun %claim-cells (cell claim sizes ceiling tolerance control-sizes dir)
  "One CLAIM's cells (a *GATE-CLAIMS* entry), each judged by CELL (OK
   LABEL); returns the streamed rows. The CONTROL first, on the claim's own
   route: its first select on the tree route at CONTROL-SIZES must grow by
   more than TOLERANCE, or the judge could not see a document held whole.
   A claim's own :CONTROL-SIZES replace them: a tree run that ends before
   the sampler's first full GC (0.25 s) reads HELD 0, so a fast tree route
   needs a larger document to be seen at all (F2: `outermost' over 5 and
   10 MB read 0 and 0 once it was linear, 2026-10-24).
   Then for each select streamed at both SIZES: no degrade outside the
   claim's :DEGRADES, HELD sampled and under CEILING, HELD at the larger
   within TOLERANCE of the smaller, and — when the claim names one — its
   :DOOR counted and the select's :VALUE prefix answered at each size."
  (destructuring-bind (&key claim selects (route :source-document) door degrades
                         ((:control-sizes own-control-sizes)))
      claim
    (let* ((control-sizes (or own-control-sizes control-sizes))
           (specs (mapcar (lambda (s) (if (consp s) s (list s))) selects))
           (texts (mapcar #'first specs))
           (control (run :selects (list (first texts)) :sizes control-sizes :tree t
                         :stream (make-broadcast-stream) :dir dir :route route))
           (small (%held control (first texts) (first control-sizes) :tree))
           (large (%held control (first texts) (second control-sizes) :tree)))
      (funcall cell (> large (+ small tolerance))
               (format nil "~a CONTROL: the tree route grows ~:d -> ~:d at ~d -> ~d MB (must exceed the tolerance)"
                       claim small large (first control-sizes) (second control-sizes)))
      (let ((rows (run :selects texts :sizes sizes :tree nil :dir dir :route route)))
        (dolist (spec specs rows)
          (destructuring-bind (select &key value) spec
            (let ((mine (remove select rows :key #'first :test-not #'equal))
                  (small (%held rows select (first sizes) :stream))
                  (large (%held rows select (second sizes) :stream)))
              (funcall cell (every (lambda (r) (every (lambda (d) (member (car d) degrades :test #'equal))
                                                      (sixth r)))
                                   mine)
                       (format nil "~a no degrade~@[ but ~{~s~^, ~}~]: ~a" claim degrades select))
              (funcall cell (and small large (< 0 small ceiling) (< 0 large ceiling))
                       (format nil "~a held ~:d / ~:d sampled and under ~:d: ~a" claim small large ceiling select))
              (funcall cell (and small large (<= large (+ small tolerance)))
                       (format nil "~a held at ~d MB within ~:d of ~d MB: ~a"
                               claim (second sizes) tolerance (first sizes) select))
              (when door
                (funcall cell (every (lambda (r) (assoc door (seventh r))) mine)
                         (format nil "~a door ~(~s~) counted at each size: ~a" claim door select)))
              (when value
                (funcall cell (every (lambda (r) (eql 0 (search value (eighth r)))) mine)
                         (format nil "~a value ~s at each size (~{~s~^, ~}): ~a"
                                 claim value (mapcar #'eighth mine) select))))))))))

(defun gate (&key (selects *gate-selects*) (claims *gate-claims*) (sizes '(50 100))
                  (ceiling (* 16 1024 1024)) (tolerance (* 4 1024 1024))
                  (control-sizes '(5 10)) (dir (private-directory)))
  "The bounded-memory gate (docs/backlog/full-streaming.xhtml G1, 2026-10-21;
   XSLT 3.0 §19.10: memory \"for practical purposes independent of the size
   of the source document\"). For each of SELECTS, streamed over the
   generated document at both SIZES: no degrade, HELD (live data, the
   input's octets counted) under CEILING at each size, and HELD at the
   larger no more than HELD at the smaller plus TOLERANCE. A CONTROL first:
   the tree route of the first select, at CONTROL-SIZES, must FAIL the same
   growth judgement — a judge that cannot see a document held whole would
   pass anything. Then each of CLAIMS (*GATE-CLAIMS*: F2, GR1, GV — afl-mp
   M1, 2026-10-24) by %CLAIM-CELLS, each with its own control on its own
   route. (values PASS FAIL ROWS): ROWS are RUN's, the streamed runs'
   (SELECT SIZE ROUTE PEAK HELD DEGRADES DOORS VALUE) — what the gate,
   which runs this in a child (the x86-64 Linux machine day9 item 00), reads back."
  (format t "~&--- streaming memory (G1) ---~%")
  (let ((pass 0) (fail 0) (measured '()))
    (flet ((cell (ok label)
             (if ok (incf pass) (incf fail))
             (format t "  ~:[FAIL~;ok  ~] ~a~%" ok label)))
      (when selects
        ;; The drain's control at 20 -> 40 MB, as F2's (2026-12-01, i383):
        ;; at 5 -> 10 MB its tree route now ends before the sampler's first
        ;; full GC and reads HELD 0 at both sizes (the i383 gates, twice).
        (setf measured (%claim-cells #'cell (list :claim "drain" :selects selects
                                                  :control-sizes '(20 40))
                                     sizes ceiling tolerance control-sizes dir)))
      (dolist (claim claims)
        (setf measured (append measured
                               (%claim-cells #'cell claim sizes ceiling tolerance control-sizes dir)))))
    (format t "  streaming memory: ~d pass, ~d fail~%" pass fail)
    (when (equal dir (private-directory))
      (ignore-errors (uiop:delete-empty-directory dir)))
    (values pass fail measured)))
