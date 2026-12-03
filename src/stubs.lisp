(in-package #:template-backend-jinja)

;;; T1 contract stubs. Every stubbed body is (%stub "what").
;;; JINJA-NOT-IMPLEMENTED is internal and is neither a TEMPLATE-ERROR nor a
;;; TYPE-ERROR, so no test passes by accident. (Inside a render,
;;; template-protocol wraps it into a TEMPLATE-RENDER-ERROR without a
;;; message, which no corpus case expects.) The implementation removes this
;;; file's uses; the condition may go.

(define-condition jinja-not-implemented (error)
  ((operation :initarg :operation :reader jinja-not-implemented-operation))
  (:report (lambda (c s)
             (format s "template-backend-jinja: ~A is not implemented (T1 contract stub)"
                     (jinja-not-implemented-operation c)))))

(defun %stub (operation)
  (error 'jinja-not-implemented :operation operation))
