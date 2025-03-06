;;;;

(defpackage :gone/rpc
  (:export #:handler)
  (:use :gone/prelude)
  (:import-from :gone/logging #:verbose))

(in-package :gone/rpc)



(defmacro handler (name (argument) &body body)
  `(lambda (,argument)
     (log-call ',name ,argument)
     (lret ((value (progn ,@body)))
       (log-return ',name value))))

(defun log-call (function argument)
  (verbose "-> ~a: ~a~%" function argument))

(defun log-return (function argument)
  (verbose "<- ~a: ~a~%~%" function argument))
