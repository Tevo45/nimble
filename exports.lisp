;;;;

(defpackage :gone/exports
  (:export #:export-tree #:path->export #:id->export #:exported-paths #:export-id
           #:export-base #:intern-path #:no-such-export #:delete-export
           #:no-such-file #:lookup-file-id
           #:lookup #:file-not-found #:not-a-directory #:not-a-file
           #:is-directory-p #:children #:file-name #:read-chunk #:write-chunk #:apparent-size
           #:create-file #:create-directory #:remove-file #:remove-directory
           #:child-of #:rename)
  (:use :gone/prelude))

(in-package :gone/exports)



(defvar *current-id* 0)

(defparameter +maximum-id+ (- (expt 2 64) 1))

(defvar *id->export* (make-hash-table :test #'eql))
(defvar *path->export* (make-hash-table :test #'equal))

(defun next-id ()
  (mod (incf *current-id*) +maximum-id+))

(defclass exported-tree ()
  ((path :initarg :path :initform (required-argument :base) :reader export-path)
   (id :initform (next-id) :reader export-id)

   (base :initarg :base :initform (required-argument :base) :reader export-base)

   (path->file-id :initform (make-hash-table :test #'equal))
   (file-id->path :initform (make-hash-table :test #'eql))
   (current-file-id :initform 0)))

(defmethod initialize-instance :after ((self exported-tree) &key)
  (with-slots (path id) self
    (setf (gethash id *id->export*) self
          (gethash path *path->export*) self)))

(defmethod next-file-id ((self exported-tree))
  (with-slots (current-file-id) self
    (incf current-file-id)))

(defmethod intern-path ((self exported-tree) path)
  (with-slots (path->file-id file-id->path) self
    (ensure2 (gethash path path->file-id)
      (lret ((id (next-file-id self)))
        (setf (gethash id file-id->path) path)))))

(define-condition no-such-file ()
  ((export :initarg :export)
   (id :initarg :id))
  (:report (lambda (self stream)
             (with-slots (export id) self
               (format stream "No such file ~a for export ~a" id export)))))

(defmethod lookup-file-id ((self exported-tree) id)
  (with-slots (file-id->path) self
    (or (gethash id file-id->path)
        (error 'no-such-file :export self :id id))))



(defun export-tree (path base)
  (make-instance 'exported-tree :path (the string path) :base (pathname base)))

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



(define-condition file-not-found ()
  ((pathname :initarg :pathname))
  (:report (lambda (self stream)
             (with-slots (pathname) self
               (format stream "File not found: ~a" pathname)))))

(define-condition not-a-directory ()
  ((pathname :initarg :pathname))
  (:report (lambda (self stream)
             (with-slots (pathname) self
               (format stream "Not a directory: ~a" pathname)))))

(define-condition not-a-file ()
  ((pathname :initarg :pathname))
  (:report (lambda (self stream)
             (with-slots (pathname) self
               (format stream "Not a file: ~a" pathname)))))

(defun canonicalize (pathname)
  (or (probe-file pathname)
      (error 'file-not-found :pathname pathname)))

(defun is-directory-p (pathname)
  (let ((pathname (canonicalize pathname)))
    (unless (pathname-name pathname)
      pathname)))

(defun as-directory (pathname)
  (or (is-directory-p pathname) (error 'not-a-directory :pathname pathname)))

(defun is-file-p (pathname)
  (unless (is-directory-p pathname)
    pathname))

(defun as-file (pathname)
  (or (is-file-p pathname) (error 'not-a-file :pathname pathname)))

(define-condition file-exists ()
  ((pathname :initarg :pathname))
  (:report (lambda (self stream)
             (with-slots (pathname) self
               (format stream "File exists: ~a" pathname)))))

(defun as-non-file (pathname)
  (if (and (probe-file pathname) (is-file-p pathname))
      (error 'file-exists :pathname pathname)
      pathname))

(defmethod child-of ((parent pathname) child)
  (merge-pathnames (as-directory parent) (uiop:parse-native-namestring child)))

(defmethod lookup ((directory pathname) child)
  (canonicalize (child-of directory child)))

(defmethod children ((directory pathname) &key count skip)
  (let* ((directory (as-directory directory))
         ;; Is the ordering deterministic?
         (children (directory (merge-pathnames
                               (make-pathname :name :wild :type :wild :version :wild)
                               directory)
                              ;; SBCL-only?
                              :resolve-symlinks nil))
         (children (if skip (drop skip children) children))
         (children (if count (take count children) children)))
    children))

(defmethod file-name ((file pathname))
  (if (pathname-name file)
      (file-namestring file)
      (last-elt (pathname-directory file))))

(defmethod read-chunk ((file pathname) offset size)
  (with-open-file (stream (as-file file) :element-type 'octet)
    (lret ((data (make-array size :element-type 'octet :fill-pointer t)))
      (file-position stream offset)
      (setf (fill-pointer data) (read-sequence data stream)))))

(defmethod write-chunk ((file pathname) offset data)
  (with-open-file (stream (as-file file)
                          :element-type 'octet
                          :direction :output
                          :if-exists :overwrite)
    (file-position stream offset)
    (write-sequence data stream)))

(defmethod apparent-size ((file pathname))
  (trivial-file-size:file-size-in-octets file))

(defmethod create-file ((parent pathname) name)
  (let ((file (child-of parent name)))
    (with-open-file (s file :if-does-not-exist :create)
      file)))

(defmethod create-directory ((parent pathname) name)
  (ensure-directories-exist
   (as-non-file
    (merge-pathnames
     (make-pathname :directory (list :relative name))
     (as-directory parent)))))

(defmethod remove-file ((parent pathname) name)
  (~>> name
       (child-of parent)
       (as-file)
       (delete-file)))

(defmethod remove-directory ((parent pathname) name)
  (~>> name
       (child-of parent)
       (as-directory)
       (uiop:delete-empty-directory)))

(defmethod rename ((from pathname) (to pathname))
  (rename-file from to))
