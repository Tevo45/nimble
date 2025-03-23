;;;;

(defpackage :nimble/rpc
  (:export #:handler)
  (:use :nimble/prelude)
  (:import-from :nimble/logging #:verbose))

(in-package :nimble/rpc)



(defmacro handler (name (argument) &body body)
  `(lambda (,argument)
     (log-call ',name ,argument)
     (lret ((value (progn ,@body)))
       (log-return ',name value))))

(defun log-call (function argument)
  (verbose "-> ~a: ~a~%" function argument))

(defun log-return (function argument)
  (verbose "<- ~a: ~a~%~%" function argument))
