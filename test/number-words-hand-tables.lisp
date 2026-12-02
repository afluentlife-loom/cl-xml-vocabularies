;;;; number-words-hand-tables.lisp — the retired hand-written number words
;;;;
;;;; German, French, Spanish, Swedish and Italian words as this engine
;;;; spoke them until 2026-09-29, written by hand. CLDR 48 rule-based
;;;; number format (src/fn/rbnf.lisp) replaced them; the user chose CLDR
;;;; spellings where the two disagree. Kept as a TEST FIXTURE, not dead
;;;; code: test-gap-rbnf-number-words runs both and holds each recorded
;;;; difference in convention, so a change on either side is seen.

(in-package #:cl-xml-vocabularies/fn)

;;; ------------------------------------------------------------------
;;; German and Italian words (xsl:number lang="de" / "it", 2026-09-28)

(defparameter +de-units+
  #("null" "eins" "zwei" "drei" "vier" "fünf" "sechs" "sieben" "acht" "neun"
    "zehn" "elf" "zwölf" "dreizehn" "vierzehn" "fünfzehn" "sechzehn" "siebzehn"
    "achtzehn" "neunzehn"))

(defparameter +de-tens+
  #("" "" "zwanzig" "dreißig" "vierzig" "fünfzig" "sechzig" "siebzig" "achtzig" "neunzig"))

(defun %de-under-100 (n compound)
  "N (1–99) in German. COMPOUND: N stands before another word or inside
   a number, where one is `ein' (einhundert, einundzwanzig), not `eins'."
  (cond ((= n 1) (if compound "ein" "eins"))
        ((< n 20) (aref +de-units+ n))
        (t (multiple-value-bind (tens units) (floor n 10)
             (if (zerop units)
                 (aref +de-tens+ tens)
                 (concatenate 'string (if (= units 1) "ein" (aref +de-units+ units))
                              "und" (aref +de-tens+ tens)))))))

(defun %de-under-1000 (n compound)
  "N (1–999) in German, the hundreds concatenated: zweihundertzehn."
  (multiple-value-bind (hundreds rest) (floor n 100)
    (concatenate 'string
                 (if (plusp hundreds)
                     (concatenate 'string (%de-under-100 hundreds t) "hundert")
                     "")
                 (if (plusp rest) (%de-under-100 rest compound) ""))))

(defun %de-words (n)
  "N (0 ≤ N < 10^12) as German words: one word below a million
   (einhundertvierunddreißigtausendachthundertsechzehn), and `eine
   Million' / `zwei Millionen', `eine Milliarde' / `… Milliarden'
   written apart, as German writes them."
  (if (zerop n)
      "null"
      (let ((parts '()))
        (multiple-value-bind (billions rest) (floor n 1000000000)
          (multiple-value-bind (millions below) (floor rest 1000000)
            (when (plusp billions)
              (push (if (= billions 1) "eine Milliarde"
                        (format nil "~a Milliarden" (%de-under-1000 billions t)))
                    parts))
            (when (plusp millions)
              (push (if (= millions 1) "eine Million"
                        (format nil "~a Millionen" (%de-under-1000 millions t)))
                    parts))
            (when (plusp below)
              (multiple-value-bind (thousands units) (floor below 1000)
                (push (concatenate 'string
                                   (if (plusp thousands)
                                       (concatenate 'string (%de-under-1000 thousands t) "tausend")
                                       "")
                                   (if (plusp units) (%de-under-1000 units nil) ""))
                      parts)))))
        (format nil "~{~a~^ ~}" (nreverse parts)))))

(defun %de-ordinal-words (n ending)
  "N as a German ordinal word with ENDING (e, er, es, en): the stem is
   erst / dritt / siebt / acht for those, the cardinal + `t' below 20,
   the cardinal + `st' from 20 (zwanzigst, hundertst, tausendst) — the
   LAST part's rule deciding (zweihunderterst, zweihundertzehnt)."
  (let* ((last2 (mod n 100))
         (cardinal (%de-words n))
         (stem (cond ((zerop last2) (concatenate 'string cardinal "st"))
                     ((< last2 20)
                      (let* ((head (%de-words (- n last2)))
                             (head (if (zerop (- n last2)) "" head))
                             (tail (case last2
                                     (1 "erst") (3 "dritt") (7 "siebt") (8 "acht")
                                     (t (concatenate 'string (aref +de-units+ last2) "t")))))
                        (concatenate 'string head tail)))
                     (t (concatenate 'string cardinal "st")))))
    (concatenate 'string stem ending)))

(defparameter +it-ordinals+
  #("" "prim" "second" "terz" "quart" "quint" "sest" "settim" "ottav" "non" "decim"))

(defun %it-ordinal-words (n feminine)
  "N (1–10) as an Italian ordinal word, masculine -o or feminine -a
   (CLDR's %spellout-ordinal-masculine / -feminine); NIL beyond ten."
  (when (<= 1 n 10)
    (concatenate 'string (aref +it-ordinals+ n) (if feminine "a" "o"))))


(defparameter +fr-units+
  #("zéro" "un" "deux" "trois" "quatre" "cinq" "six" "sept" "huit" "neuf"
    "dix" "onze" "douze" "treize" "quatorze" "quinze" "seize" "dix-sept"
    "dix-huit" "dix-neuf"))

(defparameter +fr-tens+
  #("" "" "vingt" "trente" "quarante" "cinquante" "soixante" "" "quatre-vingt" ""))

(defun %fr-under-100 (n final)
  "N (1–99) in French, traditional spelling: a hyphen between tens and
   units, `et' before un (and onze after soixante) — vingt et un,
   soixante et onze — but quatre-vingt-un; soixante-dix and
   quatre-vingt-dix counted on from dix. FINAL: nothing follows, so
   quatre-vingts takes its s."
  (cond ((< n 20) (aref +fr-units+ n))
        (t (multiple-value-bind (tens units) (floor n 10)
             (case tens
               ((7 9) (let ((base (aref +fr-tens+ (1- tens)))
                            (rest (+ 10 units)))
                        (if (and (= tens 7) (= units 1))
                            (concatenate 'string base " et onze")
                            (concatenate 'string base "-" (aref +fr-units+ rest)))))
               (8 (if (zerop units)
                      (if final "quatre-vingts" "quatre-vingt")
                      (concatenate 'string "quatre-vingt-" (aref +fr-units+ units))))
               (t (let ((base (aref +fr-tens+ tens)))
                    (cond ((zerop units) base)
                          ((= units 1) (concatenate 'string base " et un"))
                          (t (concatenate 'string base "-" (aref +fr-units+ units)))))))))))

(defun %fr-under-1000 (n final)
  "N (1–999) in French: cent alone for one hundred, cents when multiplied
   and FINAL (deux cents, deux cent un)."
  (multiple-value-bind (hundreds rest) (floor n 100)
    (let ((h (cond ((zerop hundreds) nil)
                   ((= hundreds 1) "cent")
                   (t (format nil "~a cent~:[~;s~]" (aref +fr-units+ hundreds)
                              (and final (zerop rest))))))
          (r (and (plusp rest) (%fr-under-100 rest final))))
      (format nil "~@[~a~]~:[~; ~]~@[~a~]" h (and h r) r))))

(defun %fr-words (n)
  "N (0 ≤ N < 10^12) as French words, space-separated groups: mille
   invariable and bare for one thousand (mille, deux mille), million(s)
   and milliard(s) as nouns (un million, deux millions)."
  (if (zerop n)
      "zéro"
      (let ((parts '()))
        (multiple-value-bind (billions rest) (floor n 1000000000)
          (multiple-value-bind (millions below) (floor rest 1000000)
            (multiple-value-bind (thousands units) (floor below 1000)
              (when (plusp billions)
                (push (format nil "~a milliard~:[~;s~]" (%fr-under-1000 billions nil) (> billions 1)) parts))
              (when (plusp millions)
                (push (format nil "~a million~:[~;s~]" (%fr-under-1000 millions nil) (> millions 1)) parts))
              (when (plusp thousands)
                (push (if (= thousands 1) "mille" (format nil "~a mille" (%fr-under-1000 thousands nil))) parts))
              (when (plusp units) (push (%fr-under-1000 units t) parts)))))
        (format nil "~{~a~^ ~}" (nreverse parts)))))

(defun %fr-ordinal-words (n feminine)
  "N as a French ordinal: premier / première for one, else the cardinal
   with -ième — its final e dropped (quatre → quatrième), cinq →
   cinquième, neuf → neuvième, and the s of quatre-vingts and cents gone
   (quatre-vingtième, deux centième); un after et is unième (vingt et
   unième)."
  (if (= n 1)
      (if feminine "première" "premier")
      (let* ((c (%fr-words n))
             ;; one million / milliard as an ordinal is bare: millionième
             (c (if (member n '(1000000 1000000000)) (subseq c 3) c))
             (c (cond ((and (> (length c) 1) (string= "ts" c :start2 (- (length c) 2)))
                       (subseq c 0 (1- (length c))))
                      (t c))))
        (cond ((alexandria:ends-with-subseq "cinq" c) (concatenate 'string c "uième"))
              ((alexandria:ends-with-subseq "neuf" c) (concatenate 'string (subseq c 0 (1- (length c))) "vième"))
              ((alexandria:ends-with-subseq "e" c) (concatenate 'string (subseq c 0 (1- (length c))) "ième"))
              (t (concatenate 'string c "ième"))))))

;;; Spanish

(defparameter +es-units+
  #("cero" "uno" "dos" "tres" "cuatro" "cinco" "seis" "siete" "ocho" "nueve"
    "diez" "once" "doce" "trece" "catorce" "quince" "dieciséis" "diecisiete"
    "dieciocho" "diecinueve" "veinte" "veintiuno" "veintidós" "veintitrés"
    "veinticuatro" "veinticinco" "veintiséis" "veintisiete" "veintiocho" "veintinueve"))

(defparameter +es-tens+
  #("" "" "veinte" "treinta" "cuarenta" "cincuenta" "sesenta" "setenta" "ochenta" "noventa"))

(defparameter +es-hundreds+
  #("" "ciento" "doscientos" "trescientos" "cuatrocientos" "quinientos"
    "seiscientos" "setecientos" "ochocientos" "novecientos"))

(defun %es-under-1000 (n apocope)
  "N (1–999) in Spanish: one word to twenty-nine (veintiuno), `y'
   joining tens and units above (treinta y uno), cien alone and ciento
   before more (ciento uno), the hundreds by their own words
   (quinientos). APOCOPE: N stands before a noun (mil, millones), so a
   final uno is un (veintiún mil, treinta y un millones)."
  (multiple-value-bind (hundreds rest) (floor n 100)
    (let ((h (cond ((zerop hundreds) nil)
                   ((and (= hundreds 1) (zerop rest)) "cien")
                   (t (aref +es-hundreds+ hundreds))))
          (r (cond ((zerop rest) nil)
                   ((< rest 30) (aref +es-units+ rest))
                   (t (multiple-value-bind (tens units) (floor rest 10)
                        (if (zerop units)
                            (aref +es-tens+ tens)
                            (format nil "~a y ~a" (aref +es-tens+ tens) (aref +es-units+ units))))))))
      (when (and apocope r)
        (cond ((string= r "uno") (setf r "un"))
              ((string= r "veintiuno") (setf r "veintiún"))
              ((alexandria:ends-with-subseq " uno" r) (setf r (concatenate 'string (subseq r 0 (- (length r) 3)) "un")))))
      (format nil "~@[~a~]~:[~; ~]~@[~a~]" h (and h r) r))))

(defun %es-words (n)
  "N (0 ≤ N < 10^12) in Spanish: mil bare for one thousand (mil, dos
   mil), un millón / dos millones as nouns."
  (if (zerop n)
      "cero"
      (let ((parts '()))
        (multiple-value-bind (mm below) (floor n 1000000)
          (multiple-value-bind (thousands units) (floor below 1000)
            (when (plusp mm)
              (push (if (= mm 1) "un millón" (format nil "~a millones" (%es-under-1000 mm t))) parts))
            (when (plusp thousands)
              (push (if (= thousands 1) "mil" (format nil "~a mil" (%es-under-1000 thousands t))) parts))
            (when (plusp units) (push (%es-under-1000 units nil) parts))))
        (format nil "~{~a~^ ~}" (nreverse parts)))))

(defparameter +es-ordinal-units+
  #("" "primero" "segundo" "tercero" "cuarto" "quinto" "sexto" "séptimo" "octavo" "noveno"
    "décimo" "undécimo" "duodécimo" "decimotercero" "decimocuarto" "decimoquinto"
    "decimosexto" "decimoséptimo" "decimoctavo" "decimonoveno"))

(defparameter +es-ordinal-tens+
  #("" "" "vigésimo" "trigésimo" "cuadragésimo" "quincuagésimo" "sexagésimo"
    "septuagésimo" "octogésimo" "nonagésimo"))

(defparameter +es-ordinal-hundreds+
  #("" "centésimo" "ducentésimo" "tricentésimo" "cuadringentésimo" "quingentésimo"
    "sexcentésimo" "septingentésimo" "octingentésimo" "noningentésimo"))

(defun %es-ordinal-words (n feminine)
  "N (1–999999) as a Spanish ordinal, masculine, or FEMININE with every
   word's final o made a (vigésima primera): the RAE's forms — words to
   decimonoveno, then tens, hundreds and milésimo written apart
   (centésimo vigésimo tercero); thousands above one prefix their
   cardinal, joined (dosmilésimo). NIL from a million on."
  (when (< 0 n 1000000)
    (multiple-value-bind (thousands below) (floor n 1000)
      (multiple-value-bind (hundreds rest) (floor below 100)
        (let ((words
                (remove nil
                        (list (cond ((zerop thousands) nil)
                                    ((= thousands 1) "milésimo")
                                    (t (concatenate 'string (remove #\Space (%es-under-1000 thousands t))
                                                    "milésimo")))
                              (and (plusp hundreds) (aref +es-ordinal-hundreds+ hundreds))
                              (cond ((zerop rest) nil)
                                    ((< rest 20) (aref +es-ordinal-units+ rest))
                                    (t (multiple-value-bind (tens units) (floor rest 10)
                                         (if (zerop units)
                                             (aref +es-ordinal-tens+ tens)
                                             (format nil "~a ~a" (aref +es-ordinal-tens+ tens)
                                                     (aref +es-ordinal-units+ units))))))))))
          (let ((s (format nil "~{~a~^ ~}" words)))
            (if feminine
                (cl-ppcre:regex-replace-all "o\\b" s "a")
                s)))))))

;;; Swedish

(defparameter +sv-units+
  #("noll" "ett" "två" "tre" "fyra" "fem" "sex" "sju" "åtta" "nio"
    "tio" "elva" "tolv" "tretton" "fjorton" "femton" "sexton" "sjutton" "arton" "nitton"))

(defparameter +sv-tens+
  #("" "" "tjugo" "trettio" "fyrtio" "femtio" "sextio" "sjuttio" "åttio" "nittio"))

(defun %sv-under-1000 (n)
  "N (1–999) in Swedish, written as ONE word (etthundratjugotre)."
  (multiple-value-bind (hundreds rest) (floor n 100)
    (concatenate 'string
                 (if (plusp hundreds) (concatenate 'string (aref +sv-units+ hundreds) "hundra") "")
                 (cond ((zerop rest) "")
                       ((< rest 20) (aref +sv-units+ rest))
                       (t (multiple-value-bind (tens units) (floor rest 10)
                            (concatenate 'string (aref +sv-tens+ tens)
                                         (if (zerop units) "" (aref +sv-units+ units)))))))))

(defun %sv-words (n)
  "N (0 ≤ N < 10^12) in Swedish: one word below a million
   (tvåtusentrehundra), en miljon / två miljoner apart."
  (if (zerop n)
      "noll"
      (multiple-value-bind (mm below) (floor n 1000000)
        (multiple-value-bind (thousands units) (floor below 1000)
          (format nil "~@[~a~]~:[~; ~]~a"
                  (and (plusp mm) (if (= mm 1) "en miljon" (format nil "~a miljoner" (%sv-under-1000 mm))))
                  (and (plusp mm) (plusp below))
                  (concatenate 'string
                               (%sv-thousands thousands)
                               (if (plusp units) (%sv-under-1000 units) "")))))))

(defun %sv-thousands (thousands)
  "The thousands part of a Swedish number: ettusen for one (three t
   written as two), else the count and tusen joined; \"\" for none."
  (cond ((zerop thousands) "")
        ((= thousands 1) "ettusen")
        (t (concatenate 'string (%sv-under-1000 thousands) "tusen"))))

(defparameter +sv-ordinal-units+
  #("" "första" "andra" "tredje" "fjärde" "femte" "sjätte" "sjunde" "åttonde" "nionde"
    "tionde" "elfte" "tolfte" "trettonde" "fjortonde" "femtonde" "sextonde" "sjuttonde"
    "artonde" "nittonde"))

(defun %sv-ordinal-words (n)
  "N (1–999999) as a Swedish ordinal, one word, the ORDINAL on its last
   part: tjugotredje, hundrade, etthundraförsta, tusende, tjugonde (the
   bare hundrade / tusende for the round 100th and 1000th); NIL
   from a million on."
  (when (< 0 n 1000000)
    (multiple-value-bind (thousands below) (floor n 1000)
      (multiple-value-bind (hundreds rest) (floor below 100)
        (let ((prefix (concatenate 'string
                                   (%sv-thousands thousands)
                                   (if (plusp hundreds) (concatenate 'string (aref +sv-units+ hundreds) "hundra") ""))))
          (cond ((= n 100) "hundrade")
                ((= n 1000) "tusende")
                ((plusp rest)
                 (concatenate 'string prefix
                              (if (< rest 20)
                                  (aref +sv-ordinal-units+ rest)
                                  (multiple-value-bind (tens units) (floor rest 10)
                                    (if (zerop units)
                                        (concatenate 'string (aref +sv-tens+ tens) "nde")
                                        (concatenate 'string (aref +sv-tens+ tens) (aref +sv-ordinal-units+ units)))))))
                ;; a round hundred / thousand: hundrade, tusende
                ((plusp hundreds)
                 (concatenate 'string (subseq prefix 0 (- (length prefix) 6)) "hundrade"))
                (t (concatenate 'string (subseq prefix 0 (- (length prefix) 5)) "tusende"))))))))

;;; Italian cardinals, and ordinals past ten

(defparameter +it-units+
  #("zero" "uno" "due" "tre" "quattro" "cinque" "sei" "sette" "otto" "nove"
    "dieci" "undici" "dodici" "tredici" "quattordici" "quindici" "sedici"
    "diciassette" "diciotto" "diciannove"))

(defparameter +it-tens+
  #("" "" "venti" "trenta" "quaranta" "cinquanta" "sessanta" "settanta" "ottanta" "novanta"))

(defun %it-join (head tail)
  "HEAD and TAIL written as one Italian word, HEAD's final vowel elided
   before a TAIL that begins with one (venti + uno → ventuno, cento +
   ottanta → centottanta; cento keeps it before uno, centouno)."
  (if (and (plusp (length head)) (plusp (length tail))
           (find (char tail 0) "aeiou") (find (char head (1- (length head))) "aeiou")
           ;; cento keeps its o except before otto / ottanta:
           ;; centouno, but centotto, centottanta
           (or (not (alexandria:ends-with-subseq "cento" head))
               (alexandria:starts-with-subseq "ott" tail)))
      (concatenate 'string (subseq head 0 (1- (length head))) tail)
      (concatenate 'string head tail)))

(defun %it-under-1000 (n final)
  "N (1–999) in Italian, one word. FINAL: nothing follows, so a closing
   tre is accented (ventitré, centotré) — not tre alone."
  (multiple-value-bind (hundreds rest) (floor n 100)
    (let* ((h (cond ((zerop hundreds) "")
                    ((= hundreds 1) "cento")
                    (t (concatenate 'string (aref +it-units+ hundreds) "cento"))))
           (r (cond ((zerop rest) "")
                    ((< rest 20) (aref +it-units+ rest))
                    (t (multiple-value-bind (tens units) (floor rest 10)
                         (if (zerop units)
                             (aref +it-tens+ tens)
                             (%it-join (aref +it-tens+ tens) (aref +it-units+ units)))))))
           (s (%it-join h r)))
      (if (and final (> n 3) (alexandria:ends-with-subseq "tre" s))
          (concatenate 'string (subseq s 0 (1- (length s))) "é")
          s))))

(defun %it-words (n)
  "N (0 ≤ N < 10^12) in Italian: one word below a million (mille for one
   thousand, duemilatrecentoquarantacinque), un milione / due milioni
   and un miliardo / due miliardi apart."
  (if (zerop n)
      "zero"
      (let ((parts '()))
        (multiple-value-bind (bb rest) (floor n 1000000000)
          (multiple-value-bind (mm below) (floor rest 1000000)
            (multiple-value-bind (thousands units) (floor below 1000)
              (when (plusp bb)
                (push (if (= bb 1) "un miliardo" (format nil "~a miliardi" (%it-under-1000 bb t))) parts))
              (when (plusp mm)
                (push (if (= mm 1) "un milione" (format nil "~a milioni" (%it-under-1000 mm t))) parts))
              (when (plusp below)
                (push (concatenate 'string
                                   (cond ((zerop thousands) "")
                                         ((= thousands 1) "mille")
                                         (t (concatenate 'string (%it-under-1000 thousands nil) "mila")))
                                   (if (plusp units) (%it-under-1000 units t) ""))
                      parts)))))
        (format nil "~{~a~^ ~}" (nreverse parts)))))

(defun %it-ordinal-past-ten (n feminine)
  "N (> 10, below a million) as an Italian ordinal: the cardinal, its
   final vowel dropped, and -esimo / -esima (undicesimo, ventesimo,
   centesimo, millesimo, duemillesimo) — but a closing tre or sei keeps
   its e (ventitreesimo, ventiseiesimo)."
  (when (< 10 n 1000000)
    (let* ((c (%it-words n))
           (c (if (alexandria:ends-with-subseq "tré" c)
                  (concatenate 'string (subseq c 0 (1- (length c))) "e")
                  c))
           ;; a closing -mila is the thousand's ordinal stem: duemillesimo
           (c (if (alexandria:ends-with-subseq "mila" c)
                  (concatenate 'string (subseq c 0 (- (length c) 4)) "mille")
                  c))
           (stem (if (or (alexandria:ends-with-subseq "tre" c) (alexandria:ends-with-subseq "sei" c))
                     c
                     (subseq c 0 (1- (length c))))))
      (concatenate 'string stem (if feminine "esima" "esimo")))))


(defun %ordinal-ending (ordinal)
  "The inflection an xsl:number ordinal= value asks for: `-er' gives er;
   any other ordinal value e."
  (if (and (stringp ordinal) (> (length ordinal) 1) (char= (char ordinal 0) #\-))
      (subseq ordinal 1)
      "e"))

(defun %feminine-ordinal-p (ordinal)
  "Does ORDINAL, an xsl:number ordinal= value or a format modifier's
   variant, ask for the FEMININE — `-a', or a CLDR name saying so
   (%spellout-ordinal-feminine)?"
  (and (stringp ordinal) (or (search "feminine" ordinal) (string= ordinal "-a"))))

(defun %words-de (n ordinal)
  (and (< n (expt 10 12))
       (if ordinal (%de-ordinal-words n (%ordinal-ending ordinal)) (%de-words n))))

(defun %words-fr (n ordinal)
  (and (< n (expt 10 12))
       (if ordinal (%fr-ordinal-words n (%feminine-ordinal-p ordinal)) (%fr-words n))))

(defun %words-es (n ordinal)
  (cond ((not ordinal) (and (< n (expt 10 12)) (%es-words n)))
        (t (%es-ordinal-words n (%feminine-ordinal-p ordinal)))))

(defun %words-sv (n ordinal)
  (cond ((not ordinal) (and (< n (expt 10 12)) (%sv-words n)))
        (t (%sv-ordinal-words n))))

(defun %words-it (n ordinal)
  (cond ((not ordinal) (and (< n (expt 10 12)) (%it-words n)))
        ((<= 1 n 10) (%it-ordinal-words n (%feminine-ordinal-p ordinal)))
        (t (%it-ordinal-past-ten n (%feminine-ordinal-p ordinal)))))

(defparameter +language-words+
  '(("de" . %words-de) ("fr" . %words-fr) ("es" . %words-es)
    ("sv" . %words-sv) ("it" . %words-it))
  "Language (the first two letters of an xs:language) → the function
   answering N's words in it, cardinal or ORDINAL, or NIL beyond its
   reach (INT-WORDS-IN-LANGUAGE then speaks English).")
