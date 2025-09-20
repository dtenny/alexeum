(in-package :cl-user)

(defpackage :alexeum
  (:use :cl)

  (:export 

   ;;
   ;; From Alexandria
   ;;
   #:compose
   #:copy-hash-table
   #:copy-sequence
   #:define-constant
   #:ensure-function
   #:if-let
   #:plist-hash-table
   #:shuffle
   #:when-let
   #:with-gensyms

   ;;
   ;; From Serapeum
   ;;
   #:comment
   #:juxt
   #:partial
   #:reshuffle

   ;; Dicts
   #:dict
   ;;#:pretty-print-hash-table
   ;;#:toggle-pretty-print-hash-table

   ;; Queues
   #:deq
   #:enq
   #:queue
   #:queuep
   #:queue-empty-p
   ;; Queue stuff elided/omitted for now.
   ;;#:clear-queue       ;'qclear' would have been more appropriate
   ;;#:front             ;'qfront`' would have been more appropriate
   ;;#:qappend
   ;;#:qback
   ;;#:qconc
   ;;#:qlen
   ;;#:qlist
   ;;#:qprepend
   ;;#:undeq

   ;; Collectors
   #:with-collector
   #:with-collectors
   )

  (:documentation "Minimal utilites from Alexandria and/or Serapeum,
to streamline dependencies."))

