;;;; scheme-xmlns.lisp — XPointer xmlns() scheme (W3C Rec 2003).
;;;;
;;;; Body shape: 'xmlns(PREFIX=URI)'.
;;;;
;;;; The xmlns() scheme contributes a prefix→URI binding that's
;;;; in-scope for every subsequent scheme-based pointer in the same
;;;; URL fragment. It does not itself locate any node; the resolver
;;;; treats xmlns() parts as configuration and feeds the accumulated
;;;; bindings into the XPath compile context of later xpointer() parts.

(in-package #:cl-xml-vocabularies/xpointer)

(defun parse-xmlns-scheme-body (body)
  "Parse 'PREFIX=URI' into (cons PREFIX URI). PREFIX must be an NCName;
   URI may contain any characters except an unescaped '=' (which
   marks the separator)."
  (let* ((eq-pos (position #\= body))
         (prefix (and eq-pos
                      (string-trim '(#\Space #\Tab #\Newline #\Return)
                                   (subseq body 0 eq-pos))))
         (uri    (and eq-pos
                      (string-trim '(#\Space #\Tab #\Newline #\Return)
                                   (subseq body (1+ eq-pos))))))
    (unless (and eq-pos (plusp (length prefix)) (plusp (length uri)))
      (xpointer-syntax-error
        "xmlns() body must be PREFIX=URI, got ~S" body))
    (unless (shorthand-pointer-p prefix)
      (xpointer-syntax-error
        "xmlns() prefix ~S is not a valid NCName" prefix))
    (cons prefix uri)))
