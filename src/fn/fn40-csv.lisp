;;;; fn40-csv.lisp — the F&O 4.0 CSV functions: fn:parse-csv,
;;;; fn:csv-to-xml. The 15 September draft's third, fn:csv-to-arrays, the
;;;; draft of 13 October 2026 dropped (`Absorbed the rules of the dropped
;;;; fn:csv-to-arrays function', Issue 2961); its definition went in
;;;; internal record of 2026-11-11 (decision of 2026-11-11), and EVAL::+FN-RETIRED-BY-DRAFT+ refuses the
;;;; name as XPST0017.
;;;;
;;;; WHICH DRAFT. specs/functions-and-operators-40.xml, the QT4 CG Editor's
;;;; Draft of 11 November 2026: spec:fn-40#csv-functions “Functions on CSV Data”
;;;; and the sections under it. Written from the draft of 15 September 2026;
;;;; its later rules, a quote character in an unquoted field and a
;;;; select-columns index below one, are internal record of 2026-12-04's.
;;;;
;;;; ONE SCANNER, TWO SHAPES. The 15 September draft defined the functions
;;;; on one another: fn:parse-csv `first parses the input using
;;;; fn:csv-to-arrays, and then further processes the result'
;;;; (spec:fn-40@2026-09-15#func-parse-csv “fn:parse-csv”) — the current
;;;; draft keeps that first reading inside fn:parse-csv: `The rows entry in
;;;; the result of fn:parse-csv is a sequence of rows, where each row is
;;;; represented as an array of xs:string values' (spec:fn-40#basic-csv-to-xdm-mapping “Basic parsing of CSV to arrays”) — and
;;;; fn:csv-to-xml is `equivalent to the result of the following XQuery
;;;; expression', which begins `let $parsedCSV := parse-csv($value,
;;;; $options)'. So %CSV-ROWS reads the text once, into lists of strings;
;;;; %CSV-TABLE adds the header, the column selection and the trimming of
;;;; rows; and each function is a shape over that: the record, the
;;;; document.
;;;;
;;;; Like every 4.0 function these are withheld from a 3.1 host by
;;;; ENV-RESOLVE-FUNCTION (fn40.lisp's header); nothing here asks the
;;;; version.

(in-package #:cl-xml-vocabularies/fn)

;;; ------------------------------------------------------------------
;;; The options
;;; ------------------------------------------------------------------

(defparameter +csv-scanner-options+
  '("separator" "quote-character" "comment-marker" "trim-whitespace")
  "The options spec:fn-40@2026-09-15#func-csv-to-arrays “fn:csv-to-arrays” describes for fn:csv-to-arrays.")

(defparameter +csv-table-options+
  (append +csv-scanner-options+ '("header" "select-columns" "trim-rows"))
  "The options spec:fn-40#func-parse-csv “fn:parse-csv” describes for fn:parse-csv, which
   fn:csv-to-xml takes too (`The arguments have the same meaning').")

(defparameter +csv-option-types+
  '(("separator" . "xs:string")
    ("quote-character" . "xs:string")
    ("comment-marker" . "xs:string?")
    ("trim-whitespace" . "xs:boolean")
    ("header" . "(xs:boolean | xs:string)*")
    ("select-columns" . "xs:integer*")
    ("trim-rows" . "xs:boolean"))
  "Each option's required type, the `Type:' of its row in spec:fn-40#func-parse-csv
   “fn:parse-csv”'s table, to which its value `is converted … using the coercion rules'
   (spec:fn-40#options “Options”; internal record of 2026-12-05).")

(defvar *csv-function* nil
  "The CSV function whose options are being read — \"fn:parse-csv\", \"fn:csv-doc\" or
   \"fn:csv-to-xml\", bound by each door — which %CSV-OPTION hands to %OPTION-COERCED so a
   refusal names it, as every other function's option refusal does (internal record of 2026-12-07, decision
   1513; internal record of 2026-12-06's F3: until then the CSV options' refusals kept the bare conversion's
   message, their helpers not knowing which of the three called them). NIL outside a door.")

(defun %csv-option (options name)
  "The value of option NAME in the $options map converted to its type in
   +CSV-OPTION-TYPES+ by the coercion rules (%OPTION-COERCED): a node atomized, an array
   its members, an xs:untypedAtomic cast, the occurrence judged — the empty sequence too,
   XPTY0004 where the type has no occurrence indicator. A one-item value as the item, NIL
   when the map is absent, silent on NAME, or gives it a value that converts to the empty
   sequence. Every option of the three functions is read here. Until internal record of 2026-12-05 the value
   was taken as given, and the empty sequence was the option absent. A refusal names the
   door (*CSV-FUNCTION*), the option, its type and the value (internal record of 2026-12-07)."
  (let ((options (if (and (consp options) (null (cdr options))) (car options) options)))
    (and (xm:xdm-map-p options)
         (let ((v (%option-coerced options name
                                   (cdr (assoc name +csv-option-types+ :test #'string=))
                                   *csv-function*)))
           (if (and (consp v) (null (cdr v))) (car v) v)))))

(defun %csv-character-option (options name default)
  "The option NAME as a character, DEFAULT when absent. spec:fn-40@2026-09-15#func-csv-to-arrays “fn:csv-to-arrays”:
   `An instance of xs:string whose length is exactly one', and `A dynamic
   error [err:FOCV0002] occurs if the value of any of the options
   separator, quote-character, or comment-marker is U+000A (NEWLINE), or
   is not a single character'. The value is converted to xs:string first —
   xs:string? for comment-marker, whose empty sequence is `comments are not
   recognized' — so a value that is not one is the conversion's error."
  (let ((v (%csv-option options name)))
    (cond ((null v) default)
          ((not (stringp (xt:unwrap v)))
           (coded-error "err:XPTY0004 — the ~a option must be an xs:string, not ~s" name v))
          (t (let ((s (xt:unwrap v)))
               (unless (and (= (length s) 1) (char/= (char s 0) #\Newline))
                 (error "err:FOCV0002 — the ~a option must be a single character other than a newline, not ~s"
                        name s))
               (char s 0))))))

(defun %csv-boolean-option (options name)
  "The boolean option NAME, false when absent; its value converted to
   xs:boolean first, so `1' in an element is true and a value that does not
   convert is the conversion's error."
  (let ((v (%csv-option options name)))
    (cond ((null v) nil)
          ((not (member v (list (xt:xpath-bool t) (xt:xpath-bool nil))))
           (coded-error "err:XPTY0004 — the ~a option must be an xs:boolean, not ~s" name v))
          (t (effective-boolean-value v)))))

(defstruct (csv-syntax (:constructor %make-csv-syntax (separator quote comment trim)))
  "What the scanner is told: the three special characters (COMMENT NIL
   for `comments are not recognized') and whether unquoted fields are
   trimmed."
  separator quote comment trim)

(defun %csv-syntax (options)
  "The scanner's syntax from $OPTIONS — separator (default `,'),
   quote-character (default `\"'), comment-marker (default none) and
   trim-whitespace — refusing, as spec:fn-40#csv-delimiters “CSV separator and quoting” does, a character in
   two roles: `An error is raised if the same character is used in
   multiple roles [err:FOCV0002].'"
  (let ((separator (%csv-character-option options "separator" #\,))
        (quote (%csv-character-option options "quote-character" #\"))
        (comment (%csv-character-option options "comment-marker" nil)))
    (when (or (char= separator quote)
              (and comment (or (char= comment separator) (char= comment quote))))
      (error "err:FOCV0002 — the same character is used in more than one role: separator ~s, quote-character ~s~@[, comment-marker ~s~]"
             separator quote comment))
    (%make-csv-syntax separator quote comment (%csv-boolean-option options "trim-whitespace"))))

;;; ------------------------------------------------------------------
;;; The scanner
;;; ------------------------------------------------------------------

(defun %csv-normalize-newlines (text)
  "TEXT with its line endings normalized. spec:fn-40#csv-functions “Functions on CSV Data”: `the character
   sequences U+000D (CARRIAGE RETURN), or U+000D (CARRIAGE RETURN)
   followed by U+000A (NEWLINE), are converted to a single U+000A
   (NEWLINE) character. This applies whether or not the line ending
   appears within a quoted string.'"
  (if (not (find #\Return text))
      text
      (with-output-to-string (out)
        (loop with i = 0 with n = (length text)
              while (< i n)
              do (let ((c (char text i)))
                   (cond ((char/= c #\Return) (write-char c out) (incf i))
                         (t (write-char #\Newline out)
                            (incf i (if (and (< (1+ i) n) (char= (char text (1+ i)) #\Newline)) 2 1)))))))))

(defun %csv-quoted-field (text start syntax)
  "The quoted field whose opening quote is at START: (values CONTENT
   NEXT), NEXT the index after its closing quote. A doubled quote is one
   quote character: `If a quoted field is to contain the quote character,
   the character must be escaped by doubling it'. `An error is raised
   [err:FOCV0001] if the closing quote character of a quoted field is
   missing, or if it is followed by a character other than the separator
   or a newline' — white space too, trimmed or not
   (spec:fn-40#csv-field-quoting “Field quoting”)."
  (let ((quote (csv-syntax-quote syntax))
        (n (length text))
        (i (1+ start)))
    (values
     (with-output-to-string (out)
       (loop
         (when (>= i n)
           (error "err:FOCV0001 — CSV: a quoted field that begins at character ~d is not closed" (1+ start)))
         (let ((c (char text i)))
           (cond ((char/= c quote) (write-char c out) (incf i))
                 ((and (< (1+ i) n) (char= (char text (1+ i)) quote))
                  (write-char quote out) (incf i 2))
                 (t (incf i) (return))))))
     (progn
       (unless (or (>= i n)
                   (char= (char text i) (csv-syntax-separator syntax))
                   (char= (char text i) #\Newline))
         (error "err:FOCV0001 — CSV: ~s follows the closing quote of a field at character ~d"
                (char text i) (1+ i)))
       i))))

(defun %csv-unquoted-field (text start syntax)
  "The unquoted field that begins at START: (values CONTENT NEXT), NEXT
   the index of the separator or newline that ends it, or the length. `In
   an unquoted field, the quote character has no special meaning and is
   returned as it appears' (spec:fn-40#csv-field-quoting “Field quoting”; the
   15 September draft had it FOCV0001, and so had this until internal record of 2026-12-04).
   Under trim-whitespace `returned with leading or trailing whitespace
   removed, and all other whitespace preserved' (spec:fn-40#func-parse-csv “fn:parse-csv”)."
  (let* ((separator (csv-syntax-separator syntax))
         (end (or (position-if (lambda (c) (or (char= c separator) (char= c #\Newline)))
                               text :start start)
                  (length text)))
         (content (subseq text start end)))
    (values (if (csv-syntax-trim syntax)
                (string-trim '(#\Space #\Tab #\Return) content)
                content)
            end)))

(defun %csv-row (text start syntax)
  "The row that begins at START: (values FIELDS NEXT TERMINATED-P), NEXT
   the index after its newline (or the length) and TERMINATED-P whether a
   newline ended it. A field's first character alone says whether it is
   quoted, under trim-whitespace too: `A quote character that is preceded
   by whitespace does not start a quoted field' (spec:fn-40#csv-field-quoting “Field quoting”), and it
   is the content of unquoted fields that is trimmed. FIELDS is the list of field strings — the EMPTY list
   for a blank row: `A blank row is represented as the empty array (not as
   an array containing a single empty field)', one unquoted field that is
   zero-length, `after trimming of whitespace if the trim-whitespace
   option is true'."
  (let ((fields '()) (i start) (n (length text)) (quoted nil))
    (loop
      (multiple-value-bind (content next)
          (if (and (< i n) (char= (char text i) (csv-syntax-quote syntax)))
              (progn (setf quoted t) (%csv-quoted-field text i syntax))
              (%csv-unquoted-field text i syntax))
        (push content fields)
        (setf i next))
      (cond ((>= i n) (return))
            ((char= (char text i) #\Newline) (incf i) (return))
            (t (incf i))))                ; the separator: another field follows
    (values (if (and (null (rest fields)) (not quoted) (string= (first fields) ""))
                '()
                (nreverse fields))
            i
            (and (plusp i) (<= i n) (char= (char text (1- i)) #\Newline)))))

(defun %csv-rows (value options)
  "VALUE, CSV text, as a list of rows, each a list of field strings (the
   empty list a blank row) — the reading fn:parse-csv and fn:csv-to-xml
   share (and the retired fn:csv-to-arrays shared, whose 15 September
   text the rules below are quoted from).
   spec:fn-40@2026-09-15#func-csv-to-arrays “fn:csv-to-arrays”: newlines normalized; `If $value is … a zero-length
   string, the function returns the empty sequence'; a row whose first
   character is the comment marker is discarded up to and including its
   newline (spec:fn-40#csv-comments “Comments”: `the next newline (whether quoted or not)'); and `No
   blank row occurs after the final newline' — nor is a last row that no
   newline ends a row when it is blank, so that a value of spaces alone,
   trimmed, has no rows while a single newline is one blank row."
  (let* ((syntax (%csv-syntax options))
         (text (%csv-normalize-newlines value))
         (n (length text))
         (rows '()) (i 0))
    (loop while (< i n)
          do (if (and (csv-syntax-comment syntax) (char= (char text i) (csv-syntax-comment syntax)))
                 (setf i (let ((newline (position #\Newline text :start i)))
                           (if newline (1+ newline) n)))
                 (multiple-value-bind (fields next terminated) (%csv-row text i syntax)
                   (when (or fields terminated) (push fields rows))
                   (setf i next))))
    (nreverse rows)))

;;; ------------------------------------------------------------------
;;; 17.5.4 Basic parsing of CSV to arrays — a row as an array, for
;;; fn:parse-csv's rows (17.5.5 fn:csv-to-arrays, its own function in the
;;; 15 September draft, is retired: internal record of 2026-11-11, decision of 2026-11-11)
;;; ------------------------------------------------------------------

(defun %csv-array (fields)
  "FIELDS, a list of strings, as the XDM array of them."
  (coerce fields 'simple-vector))

;;; ------------------------------------------------------------------
;;; 17.5.8 fn:parse-csv — the table: header, selection, trimming
;;; ------------------------------------------------------------------

(defun %csv-header-option (options)
  "(values KIND NAMES) for the header option: :NONE for false or absent,
   :FIRST-ROW for true, :SUPPLIED with the caller's names.
   spec:fn-40#func-parse-csv “fn:parse-csv”: `The value must either be a single boolean, or a sequence of
   zero or more strings.' The value is converted to (xs:boolean | xs:string)* first
   (%CSV-OPTION), so an untyped `true' is the boolean and an untyped `x' the string; a
   value that is then neither is the option conventions' type error (the text gives no
   code of its own)."
  (let* ((v (%csv-option options "header"))
         (items (if (listp v) v (list v))))
    (cond ((null items) (values :none nil))
          ((and (null (rest items)) (member (first items) (list (xt:xpath-bool t) (xt:xpath-bool nil))))
           (values (if (effective-boolean-value (first items)) :first-row :none) nil))
          ((every (lambda (item) (stringp (xt:unwrap item))) items)
           (values :supplied (mapcar #'xt:unwrap items)))
          (t (coded-error "err:XPTY0004 — the header option must be one xs:boolean or a sequence of xs:string, not ~s" v)))))

(defun %csv-select-columns-option (options)
  "The select-columns option as a list of integers, NIL when absent or
   empty: `A sequence of integers indicating which columns to include and
   in which order', each `the 1-based index of the column to include'. Its
   type is xs:integer*, and an index below one names no column (%CSV-PICK);
   xs:positiveInteger* until the draft of 28 October 2026, and XPTY0004
   here until internal record of 2026-12-04. The value is converted to xs:integer* first (%CSV-OPTION):
   an untyped `2' and 2.0 are the integer 2, an array its members."
  (let* ((v (%csv-option options "select-columns"))
         (items (mapcar #'xt:unwrap (as-xpath-sequence v))))
    (dolist (item items items)
      (unless (integerp item)
        (coded-error "err:XPTY0004 — the select-columns option must be a sequence of xs:integer, not ~s" v)))))

(defun %csv-pick (fields positions)
  "FIELDS rearranged by POSITIONS: `If the index is less than one, or if a
   particular row includes no field at that index, the empty field is
   included at the relevant position in the result. If an integer appears
   more than once then the result will include duplicated columns'
   (spec:fn-40#func-parse-csv “fn:parse-csv”). The index is held against the row's
   width, not given to NTH, which counts on past a list's end: 3 seconds
   at 4294967298 (QT4 parse-csv-923), for ever at 10^18."
  (let ((width (length fields)))
    (mapcar (lambda (p) (if (<= 1 p width) (nth (1- p) fields) "")) positions)))

(defun %csv-to-width (fields width)
  "FIELDS made WIDTH long (trim-rows): `excess fields are removed, or
   additional zero-length fields are added'."
  (loop for k from 0 below width
        for rest = fields then (cdr rest)
        collect (if rest (car rest) "")))

(defun %csv-table (value options)
  "(values COLUMNS ROWS) of VALUE: the column names and the data rows, as
   lists, after the three adjustments spec:fn-40#func-parse-csv “fn:parse-csv” makes to the
   basic reading of spec:fn-40#basic-csv-to-xdm-mapping “Basic parsing of CSV to arrays” (what the 15 September
   draft's fn:csv-to-arrays returned):
   - header: true takes the names from the first row, `leading and
     trailing whitespace trimmed, regardless of the value of the
     trim-whitespace option and of whether the field is quoted', and
     omits that row — a text of no rows has no names, whatever
     select-columns asks for; a sequence of strings supplies them (spec:fn-40#parsed-csv-structure-record “Record fn:parsed-csv-structure-record”);
   - select-columns rearranges every row, and the names taken from a
     header row with them — not names the caller supplied, which `refer
     to columns in the result, not to columns in the input';
   - trim-rows, `ignored if select-columns is specified': `The number of
     fields in the first row (whether this be a header or a data row)
     determines the number of fields in every subsequent row'."
  (multiple-value-bind (header supplied) (%csv-header-option options)
    (let* ((select (%csv-select-columns-option options))
           (trim-rows (%csv-boolean-option options "trim-rows"))
           (all (%csv-rows value options))
           (width (and trim-rows (not select) all (length (first all))))
           (adjust (lambda (fields)
                     (cond (select (%csv-pick fields select))
                           (width (%csv-to-width fields width))
                           (t fields))))
           (rows (mapcar adjust (if (eq header :first-row) (rest all) all))))
      (values (ecase header
                (:none '())
                (:supplied supplied)
                (:first-row             ; no names where there is no first row
                 (and all
                      (mapcar (lambda (name) (string-trim '(#\Space #\Tab #\Newline #\Return) name))
                              (funcall adjust (first all))))))
              rows))))

(defun %csv-column-index (columns)
  "The column-index map of COLUMNS: `Any string … that is non-zero-length
   and is not equal (using codepoint collation) to any previous string …
   results in an entry pairing that string to its 1-based position'."
  (let ((pairs '()))
    (loop for name in columns
          for position from 1
          do (when (and (plusp (length name)) (not (assoc name pairs :test #'string=)))
               (push (cons name position) pairs)))
    (xm:map-from-pairs (nreverse pairs))))

(defun %csv-get (rows column-index r c)
  "The record's get function: the field at row R, column C, of ROWS, a
   vector of the rows' arrays. `If the value is less than one, or greater
   than the number of rows returned, the get function returns a zero-length
   string', and the same of a column position. A
   column NAME is mapped through the column-index: `If the string is not
   present in this map, then an error is raised [err:FOCV0004].'"
  (let* ((r (xt:unwrap r))
         (c (xt:unwrap c))
         (column (if (stringp c)
                     (or (xt:unwrap (xm:map-lookup column-index c))
                         (error "err:FOCV0004 — the column name ~s is not in the column index" c))
                     c)))
    ;; the function's declared types since the draft of 28 October 2026,
    ;; `fn($r as xs:integer, $c as (xs:integer | xs:string)) as xs:string'
    ;; (spec:fn-40#parsed-csv-structure-record “Record fn:parsed-csv-structure-record”), and `If the value is less than one, or greater than the number
    ;; of rows returned, the get function returns a zero-length string';
    ;; xs:positiveInteger, and a row or column below one XPTY0004, until
    ;; then (QT4 parse-csv-914..917 booked; internal record of 2026-11-04 S3)
    (unless (and (integerp r) (integerp column))
      (coded-error "err:XPTY0004 — the get function of a parsed CSV takes an integer row number and an integer column number or a column name, not (~s, ~s)"
             r c))
    (let ((row (if (<= 1 r (length rows)) (svref rows (1- r)) #())))
      (if (<= 1 column (length row)) (svref row (1- column)) ""))))

(defparameter +csv-get-return-type+
  '(:seq-type (:atomic-type (:uri "http://www.w3.org/2001/XMLSchema") "string"))
  "xs:string, the type the record's get function returns.")

(defun %parsed-csv-record (text options)
  "The parsed-csv-structure-record of TEXT (spec:fn-40#parsed-csv-structure-record “Record fn:parsed-csv-structure-record”): columns,
   column-index, rows and get."
  (multiple-value-bind (columns rows) (%csv-table text options)
    (let* ((column-index (%csv-column-index columns))
           (arrays (mapcar #'%csv-array rows))
           (by-number (coerce arrays 'simple-vector)))
      (xm:map-from-pairs
       (list (cons "columns" columns)
             (cons "column-index" column-index)
             (cons "rows" arrays)
             (cons "get"
                   (make-xpath-function-item
                    :arity 2 :param-types nil :return-type +csv-get-return-type+
                    ;; $r and $c converted to the field's types first, at
                    ;; every *SAFETY* (internal record of 2026-11-08): an untyped row is cast
                    :body (lambda (r c)
                            (destructuring-bind (r c)
                                (record-field-arguments "parsed-csv-structure-record" "get" (list r c))
                              (%csv-get by-number column-index r c))))))))))

(defun fn:|parse-csv| (value &optional options)
  "fn:parse-csv($value as xs:string?, $options as map(*)? := {})
   as fn:parsed-csv-structure-record?  (spec:fn-40#func-parse-csv “fn:parse-csv”)

   `If $value is the empty sequence, the function returns the empty
   sequence.' Otherwise the record of spec:fn-40#parsed-csv-structure-record “Record fn:parsed-csv-structure-record”: columns, column-index,
   rows (`This entry is a sequence of arrays of strings, holding the
   parsed rows of the CSV data; each array represents one row. The first
   row is omitted in the case where the header option is true.') and get.

   A refusal of an option names fn:parse-csv, or fn:csv-doc when that door delegates here
   having bound *CSV-FUNCTION* (internal record of 2026-12-07)."
  (let* ((*csv-function* (or *csv-function* "fn:parse-csv"))
         (options (%options-map options +csv-table-options+ *csv-function*)))
    (if (null value)
        (progn (%csv-table "" options) nil)   ; the options are still checked
        (%parsed-csv-record (to-xpath-string value) options))))

;;; ------------------------------------------------------------------
;;; 17.5.11 fn:csv-to-xml
;;; ------------------------------------------------------------------

(defun %csv-write-escaped (text out attribute-p)
  "TEXT written to OUT as XML character data (or an attribute value); a
   C0 control the 4.0 rule permits, and the characters a 1.1 reading would
   change, as references (WRITE-REPARSED-REFERENCE, internal record of 2026-11-14)."
  (loop for c across text
        unless (write-reparsed-reference c out)
          do (case c
               (#\< (write-string "&lt;" out))
               (#\& (write-string "&amp;" out))
               (#\> (write-string "&gt;" out))
               (#\Return (write-string "&#13;" out))
               (t (cond ((and attribute-p (char= c #\")) (write-string "&quot;" out))
                        ((and attribute-p (member c '(#\Newline #\Tab)))
                         (format out "&#~d;" (char-code c)))
                        (t (write-char c out)))))))

(defun %csv-xml-text (columns rows)
  "The serialized form of the document spec:fn-40#func-csv-to-xml “fn:csv-to-xml”'s equivalent
   expression constructs from COLUMNS and ROWS: a `csv' element in the
   F&O namespace; a `columns' element when some column has a non-empty
   name, holding a `column' for each name up to the last non-empty one
   (`subsequence($colNames, 1, $lastCol)'); a `rows' element of `row'
   elements of `field' elements, each with a column attribute when its
   column's name is non-empty."
  (let ((last-named (position-if (lambda (name) (plusp (length name))) columns :from-end t)))
    (with-output-to-string (out)
      (write-string "<csv xmlns=\"http://www.w3.org/2005/xpath-functions\">" out)
      (when last-named
        (write-string "<columns>" out)
        (loop for name in columns for k from 0 to last-named
              do (write-string "<column>" out)
                 (%csv-write-escaped name out nil)
                 (write-string "</column>" out))
        (write-string "</columns>" out))
      (write-string "<rows>" out)
      (dolist (row rows)
        (write-string "<row>" out)
        (loop for field in row
              for names = columns then (cdr names)
              do (write-string "<field" out)
                 (when (and names (plusp (length (car names))))
                   (write-string " column=\"" out)
                   (%csv-write-escaped (car names) out t)
                   (write-char #\" out))
                 (write-char #\> out)
                 (%csv-write-escaped field out nil)
                 (write-string "</field>" out))
        (write-string "</row>" out))
      (write-string "</rows></csv>" out))))

(defun fn:|csv-to-xml| (value &optional options)
  "fn:csv-to-xml($value as xs:string?, $options as map(*)? := {})
   as document-node(fn:csv)?  (spec:fn-40#func-csv-to-xml “fn:csv-to-xml”)

   `The arguments have the same meaning, and are subject to the same
   constraints, as the arguments of fn:parse-csv. If $value is the empty
   sequence, the function returns the empty sequence.' Otherwise the
   document of %CSV-XML-TEXT, parsed: untyped, which the draft allows (`it
   is implementation-defined whether the result is typed or untyped'),
   and such that `validation against this schema would succeed' — D.3's
   schema, which the engine ships (XSD:CSV-SCHEMA-PATHNAME)."
  (let* ((*csv-function* "fn:csv-to-xml")   ; an option's refusal names it (internal record of 2026-12-07)
         (options (%options-map options +csv-table-options+ *csv-function*)))
    (if (null value)
        (progn (%csv-table "" options) nil)
        (multiple-value-bind (columns rows) (%csv-table (to-xpath-string value) options)
          (parse-reparsed-markup (%csv-xml-text columns rows))))))
