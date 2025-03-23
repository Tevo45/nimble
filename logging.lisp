;;;;

(defpackage :nimble/logging
  (:export #:verbose)
  (:use :nimble/prelude))

(in-package :nimble/logging)



(defparameter *verbose-output* *standard-output*)
(defparameter *verbose* t)

(defun verbose (format-string &rest args)
  (when *verbose*
    (let ((*print-lines* 24)
          (*print-right-margin* 80)
          (*print-miser-width* 40))
      (apply #'format *verbose-output* format-string args))))
