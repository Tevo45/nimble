;;;;

(defpackage :nimble/exports
  (:export #:export-tree #:path->export #:id->export #:exported-paths #:export-id
           #:export-base #:intern-node #:no-such-export #:delete-export
           #:no-such-file #:lookup-file-id)
  (:use :nimble/prelude)
  (:import-from :nimble/share #:node #:node-key #:ensure-valid))

(in-package :nimble/exports)



(defvar *current-id* 0)

(defparameter +maximum-id+ (- (expt 2 64) 1))

(defvar *id->export* (make-hash-table :test #'eql))
(defvar *path->export* (make-hash-table :test #'equal))

(defun next-id ()
  (mod (incf *current-id*) +maximum-id+))

(defclass exported-tree ()
  ((path :initarg :path :initform (required-argument :path) :reader export-path)
   (id :initform (next-id) :reader export-id)

   (base :initarg :base :initform (required-argument :base) :reader export-base)

   (node->file-id :initform (make-hash-table :test #'equal))
   (file-id->node :initform (make-hash-table :test #'eql))
   (current-file-id :initform 0)))

(defmethod initialize-instance :after ((self exported-tree) &key)
  (with-slots (path id) self
    (setf (gethash id *id->export*) self
          (gethash path *path->export*) self)))

(defmethod next-file-id ((self exported-tree))
  ;; Rather than making up an ID, it would be nice to get something from the underlying
  ;; filesystem itself
  (with-slots (current-file-id) self
    (incf current-file-id)))

(defmethod intern-node ((self exported-tree) node)
  (with-slots (node->file-id file-id->node) self
    (ensure2 (gethash (node-key node) node->file-id)
      (lret ((id (next-file-id self)))
        (setf (gethash id file-id->node) node)))))

(define-condition no-such-file ()
  ((export :initarg :export)
   (id :initarg :id))
  (:report (lambda (self stream)
             (with-slots (export id) self
               (format stream "No such file ~a for export ~a" id export)))))

(defmethod lookup-file-id ((self exported-tree) id)
  (with-slots (file-id->node) self
    (or (ensure-valid (gethash id file-id->node))
        (error 'no-such-file :export self :id id))))



(defun export-tree (path base)
  (make-instance 'exported-tree :path (the string path) :base (the node base)))

(define-condition no-such-export ()
  ((key-type :initarg :key-type)
   (key-value :initarg :key-value))
  (:report (lambda (self stream)
             (with-slots (key-type key-value) self
               (format stream "No export with ~a ~a" key-type key-value)))))

(defun path->export (path)
  (or (gethash path *path->export*)
      (error 'no-such-export :key-type :path :key-value path)))

(defun id->export (id)
  (or (gethash id *id->export*)
      (error 'no-such-export :key-type :id :key-value id)))

(defun delete-export (path)
  (when-let (export (path->export path))
    (remhash path *path->export*)
    (remhash (export-id export) *id->export*)))

(defun exported-paths ()
  (hash-table-keys *path->export*))
