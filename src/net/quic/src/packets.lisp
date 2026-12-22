;;;; quic/src/packets.lisp — RFC 9000 §17, Packet Formats; §12.2, coalesced
;;;; packets.
;;;;
;;;; Each packet's header is declared as §17 draws it (layout.lisp), and
;;;; test/q2.lisp holds each against its figure. A header is read twice:
;;;; protected, to find where its packet number starts and where the packet
;;;; ends (the fields before the Packet Number are not protected, though a
;;;; first byte's low bits are, by header protection); and once unprotected
;;;; (protection.lisp), whole.

(in-package #:cl-selvedge-quic)

(defun packet-number-octets (fields left context)
  "A Packet Number is as long as its Packet Number Length plus one (§17.1)."
  (declare (ignore left context))
  (1+ (getf fields :packet-number-length)))

(defun payload-octets (fields left context)
  "A long header packet's payload: its Length, less its packet number
(§17.2)."
  (declare (ignore left context))
  (- (getf fields :length) (1+ (getf fields :packet-number-length))))

(defun short-dcid-octets (fields left context)
  "A short header carries no length for its Destination Connection ID: the
receiver knows the length of the IDs it chose (§17.3.1), the context's
:DCID-LENGTH."
  (declare (ignore fields left))
  (getf context :dcid-length 0))

(defun retry-token-octets (fields left context)
  "A Retry Token is what is left before the 16-octet integrity tag (§17.2.5)."
  (declare (ignore fields context))
  (- left 16))

(defparameter +long-header-start+
  '(("Header Form" "1" :value "1")
    ("Fixed Bit" "1" :value "1")))

(defparameter +connection-ids+
  '(("Version" "32")
    ("Destination Connection ID Length" "8")
    ("Destination Connection ID" "0..160" :length "Destination Connection ID Length")
    ("Source Connection ID Length" "8")
    ("Source Connection ID" "0..160" :length "Source Connection ID Length")))

(defparameter +packet-layouts+
  `((:long-header
     ,@+long-header-start+
     ("Long Packet Type" "2")
     ("Type-Specific Bits" "4")
     ,@+connection-ids+
     ("Type-Specific Payload" ".."))
    (:version-negotiation
     ("Header Form" "1" :value "1")
     ("Unused" "7")
     ("Version" "32" :value "0")
     ("Destination Connection ID Length" "8")
     ("Destination Connection ID" "0..2040" :length "Destination Connection ID Length")
     ("Source Connection ID Length" "8")
     ("Source Connection ID" "0..2040" :length "Source Connection ID Length")
     ("Supported Version" "32" :count t))
    (:initial
     ,@+long-header-start+
     ("Long Packet Type" "2" :value "0")
     ("Reserved Bits" "2")
     ("Packet Number Length" "2")
     ,@+connection-ids+
     ("Token Length" "i")
     ("Token" ".." :length "Token Length")
     ("Length" "i")
     ("Packet Number" "8..32" :length packet-number-octets :integer t)
     ("Packet Payload" "8.." :length payload-octets))
    (:0-rtt
     ,@+long-header-start+
     ("Long Packet Type" "2" :value "1")
     ("Reserved Bits" "2")
     ("Packet Number Length" "2")
     ,@+connection-ids+
     ("Length" "i")
     ("Packet Number" "8..32" :length packet-number-octets :integer t)
     ("Packet Payload" "8.." :length payload-octets))
    (:handshake
     ,@+long-header-start+
     ("Long Packet Type" "2" :value "2")
     ("Reserved Bits" "2")
     ("Packet Number Length" "2")
     ,@+connection-ids+
     ("Length" "i")
     ("Packet Number" "8..32" :length packet-number-octets :integer t)
     ("Packet Payload" "8.." :length payload-octets))
    (:retry
     ,@+long-header-start+
     ("Long Packet Type" "2" :value "3")
     ("Unused" "4")
     ,@+connection-ids+
     ("Retry Token" ".." :length retry-token-octets)
     ("Retry Integrity Tag" "128"))
    (:1-rtt
     ("Header Form" "1" :value "0")
     ("Fixed Bit" "1" :value "1")
     ("Spin Bit" "1")
     ("Reserved Bits" "2")
     ("Key Phase" "1")
     ("Packet Number Length" "2")
     ("Destination Connection ID" "0..160" :length short-dcid-octets)
     ("Packet Number" "8..32" :length packet-number-octets :integer t)
     ("Packet Payload" "8.." :length ,(lambda (fields left context)
                                         (declare (ignore fields context))
                                         left))))
  "Each packet's layout as RFC 9000 §17 draws it: §17.2's long header, its
Version Negotiation (§17.2.1), Initial (§17.2.2), 0-RTT (§17.2.3),
Handshake (§17.2.4) and Retry (§17.2.5) packets, and §17.3.1's 1-RTT
packet. A layout's functions are named, not literal, where the RFC's own
words say what they compute.")

(defun packet-layout (type)
  (or (cdr (assoc type +packet-layouts+)) (error "No packet type ~s." type)))

(defun header-layout (type)
  "TYPE's layout up to and including its Packet Number: what a protected
packet's header is."
  (let ((layout (packet-layout type)))
    (subseq layout 0 (1+ (or (position "Packet Number" layout :key #'first :test #'string=)
                             (1- (length layout)))))))

(defun before-packet-number (type)
  "TYPE's layout before its Packet Number: the fields header protection
leaves alone (bar the first byte's low bits)."
  (let ((layout (packet-layout type)))
    (subseq layout 0 (position "Packet Number" layout :key #'first :test #'string=))))

;;; ── Reading ─────────────────────────────────────────────────────────

(defun long-packet-type (first-byte)
  "§17.2, Table 5: a long header's two type bits."
  (svref #(:initial :0-rtt :handshake :retry) (ldb (byte 2 4) first-byte)))

(defun packet-type (octets &optional (start 0))
  "The type of the packet at START: a long header's (§17.2), a Version
Negotiation packet's (version 0, §17.2.1), or :1-RTT, a short header's."
  (cond ((not (logbitp 7 (aref octets start))) :1-rtt)
        ((zerop (octets-integer octets :start (1+ start) :end (+ start 5))) :version-negotiation)
        (t (long-packet-type (aref octets start)))))

(defun packet-bounds (octets &key (start 0) (end (length octets)) (dcid-length 0))
  "The packet at START in a datagram's OCTETS, still protected: (values
TYPE FIELDS PN-OFFSET PACKET-END), FIELDS those before its Packet Number,
PN-OFFSET where that starts (NIL for Version Negotiation and Retry, which
have none). DCID-LENGTH is the length of this endpoint's connection IDs,
which a short header does not give."
  (let ((type (packet-type octets start))
        (context (list :dcid-length dcid-length)))
    (case type
      ((:version-negotiation :retry)
       (values type (decode-layout (packet-layout type) octets :start start :end end :context context)
               nil end))
      (t
       (multiple-value-bind (fields pn-offset)
           (decode-layout (before-packet-number type) octets :start start :end end :context context)
         (values type fields pn-offset
                 (if (eq type :1-rtt)
                     end
                     (let ((packet-end (+ pn-offset (getf fields :length))))
                       (when (> packet-end end)
                         (quic-error "PROTOCOL_VIOLATION" "a packet's Length runs past its datagram"))
                       packet-end))))))))

(defun datagram-packets (datagram &key (dcid-length 0))
  "§12.2: the packets coalesced in DATAGRAM, each (TYPE START PN-OFFSET
END): every long header packet with a Length is followed by the next; a
short header packet, a Version Negotiation or a Retry packet takes the
rest."
  (let ((start 0) (packets '()))
    (loop while (< start (length datagram))
          do (multiple-value-bind (type fields pn-offset end)
                 (packet-bounds datagram :start start :dcid-length dcid-length)
               (declare (ignore fields))
               (push (list type start pn-offset end) packets)
               (setf start end)))
    (nreverse packets)))

(defun decode-packet-header (header &key (dcid-length 0))
  "The fields of HEADER, a packet's header unprotected, up to and
including its Packet Number (the truncated number the packet carries)."
  (let ((type (packet-type header)))
    (values (decode-layout (header-layout type) header :context (list :dcid-length dcid-length))
            type)))

;;; ── Writing ─────────────────────────────────────────────────────────

(defun encode-packet-header (type fields)
  "The unprotected header of a TYPE packet (:initial, :0-rtt, :handshake
or :1-rtt) from FIELDS, through its Packet Number: what PROTECT-PACKET
takes. A long header's Length must count the packet number, the payload
and the AEAD's tag (§17.2)."
  (encode-layout (header-layout type) fields))

(defun long-header (type &key (version 1) destination-connection-id (source-connection-id (make-octets 0))
                              (token (make-octets 0)) packet-number (packet-number-length 4)
                              payload-length (tag-length 16))
  "The unprotected header of an Initial, 0-RTT or Handshake packet whose
payload, PAYLOAD-LENGTH octets, will be sealed with a TAG-LENGTH tag: its
packet number PACKET-NUMBER-LENGTH octets."
  (encode-packet-header
   type
   (append (list :reserved-bits 0 :packet-number-length (1- packet-number-length) :version version
                 :destination-connection-id destination-connection-id
                 :source-connection-id source-connection-id)
           (and (eq type :initial) (list :token token))
           (list :length (+ packet-number-length payload-length tag-length)
                 :packet-number packet-number))))

(defun short-header (&key destination-connection-id packet-number (packet-number-length 4)
                          (spin-bit 0) (key-phase 0))
  "The unprotected header of a 1-RTT packet (§17.3.1)."
  (encode-packet-header :1-rtt (list :spin-bit spin-bit :reserved-bits 0 :key-phase key-phase
                                     :packet-number-length (1- packet-number-length)
                                     :destination-connection-id destination-connection-id
                                     :packet-number packet-number)))

(defun version-negotiation-packet (destination-connection-id source-connection-id versions
                                   &key (unused (random-below 128)))
  "§17.2.1: a Version Negotiation packet listing VERSIONS, the client's
Source Connection ID as its Destination and the client's Destination as its
Source (§6.1); the unused bits arbitrary."
  (encode-layout (packet-layout :version-negotiation)
                 (list :unused unused :destination-connection-id destination-connection-id
                       :source-connection-id source-connection-id :supported-version versions)))
