;;;;

(defpackage :gone/filesystem
  (:export #:filesystem #:filesystemp
           #:mount #:mount-at #:unmount #:mountedp #:mounts
           #:tree->file-handle #:file-handle->tree
           #:file-handle->wire-array #:wire-array->file-handle)
  (:use :cl :alexandria :serapeum)
  (:import-from :in-nomine #:define-namespace #:symbol-namespace
                #:namespace-binding-table)
  (:import-from :protocols #:defprotocol))

(in-package :gone/filesystem)



(defprotocol filesystem (tree)
  (:method canonicalize ((tree tree))))

(defun filesystemp (value)
  (protocols:instances-implement-p 'filesystem value))

(deftype filesystem ()
  `(satisfies filesystemp))

(define-namespace mount
  :name-type string
  :value-type filesystem
  :hash-table-test equal
  :accessor mount-at
  :makunbound-symbol unmount
  :boundp-symbol mountedp)

(defun mounts ()
  (~> 'mount symbol-namespace namespace-binding-table hash-table-keys))



(defmethod canonicalize ((tree pathname))
  (truename tree))



;; FIXME those never get deallocated
(defvar *tree->file-handle* (make-hash-table :test #'equal))
(defvar *file-handle->tree* (make-hash-table :test #'eql))

(defvar *current-handle* -1)
(defun next-handle () (incf *current-handle*))

(defun tree->file-handle (tree)
  (let ((tree (canonicalize tree)))
    (ensure2 (gethash tree *tree->file-handle*)
      (lret ((handle (next-handle)))
        (setf (gethash handle *file-handle->tree*) tree)))))

(defun file-handle->tree (file-handle)
  (or (gethash file-handle *file-handle->tree*)
      (error "No such file handle: ~a" file-handle)))

(defun file-handle->wire-array (handle)
  (loop with array = (make-array 32 :element-type '(integer 0 255) :initial-element 0)
        for n from 0 below (length array)
        while (< 0 handle)
        do (setf (aref array n) (ldb (byte 8 0) handle)
                 handle (ash handle -8))
        finally
           (return array)))

(defun wire-array->file-handle (array)
  (loop with handle = 0
        for n from 0 below (length array)
        do (setf (ldb (byte 8 (* 8 n)) handle) (aref array n))        
        finally
           (return handle)))

(defalias tree->wire-array (compose #'file-handle->wire-array #'tree->file-handle))
(defalias wire-array->tree (compose #'file-handle->tree #'wire-array->file-handle))
