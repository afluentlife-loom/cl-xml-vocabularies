;;;; http/src/package.lisp

(defpackage #:cl-xml-vocabularies/net-http
  ;; its names before internal record of 2026-12-17 (2026-12-17) and before 2026-10-26, kept for
  ;; a transition
  (:nicknames #:cl-selvedge-http #:selvedge-http)
  (:use #:cl)
  (:export
   ;; messages, RFC 9110 §6
   #:request #:make-request #:request-p #:request-method #:request-scheme #:request-authority
   #:request-path #:request-fields #:request-content #:request-trailers
   #:response #:make-response #:response-p #:response-status #:response-fields #:response-content
   #:response-trailers #:content-octets #:content-text
   ;; fields, RFC 9110 §5
   #:tchar-p #:token-p #:field-name-p #:field-value-p #:field-values #:field-value #:content-length
   ;; methods and status codes, RFC 9110 §9, §15
   #:+methods+ #:method-safe-p #:method-idempotent-p #:+status-codes+ #:status-reason #:status-class
   #:content-forbidden-p
   ;; structured fields, RFC 9651; priorities, RFC 9218
   #:parse-dictionary #:serialize-dictionary #:+default-priority+ #:field-priority #:request-priority
   #:response-priority #:priority-field-value #:next-to-send
   ;; checking, answering, fetching
   #:http-message-error #:http-message-error-reason #:check-request #:check-response
   #:answer #:fetch #:http-exchange-error #:http-exchange-error-code #:http-exchange-error-reason))
