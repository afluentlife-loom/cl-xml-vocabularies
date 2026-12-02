;;;; scxml/src/vocabulary.lisp — the SCXML namespace, registered to its
;;;; package by the project's naming rule: com.afluentlife.scxml, global
;;;; nickname scxml, so an SCXML element's NAV:NAME is a symbol homed there.
;;;;
;;;; URI: http://www.w3.org/2005/07/scxml (SCXML 1.0 §3.1)
;;;; Conventional prefix: scxml
;;;; The exports are SCXML 1.0's elements (SCXML 1.0 §3 to §6) and the
;;;; attributes they take.

(cl-xml-xmlns:define-xml-vocabulary scxml
  :full-name "com.afluentlife.scxml"
  :uri "http://www.w3.org/2005/07/scxml"
  :exports ("scxml" "state" "parallel" "transition" "initial" "final" "onentry"
            "onexit" "history" "raise" "if" "elseif" "else" "foreach" "log"
            "datamodel" "data" "assign" "donedata" "content" "param" "script"
            "send" "cancel" "invoke" "finalize"
            "version" "binding" "name" "id" "event" "cond" "target"
            "type" "label" "expr" "array" "item" "index" "location" "src"
            "eventexpr" "targetexpr" "typeexpr" "idlocation" "delay" "delayexpr"
            "namelist" "sendid" "sendidexpr" "srcexpr" "autoforward"))
