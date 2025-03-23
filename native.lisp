;;;

(defpackage :nimble/native
  (:use :nimble/prelude :nimble/share)
  (:import-from :protocols #:classes-implement-p)
  (:import-from :osicat)
  (:import-from :trivial-indent)
  (:import-from :dynamic-mixins #:%mix #:ensure-mixin))

(in-package :nimble/native)



(defmethod is-file-p ((pathname pathname))
  (pathname-name pathname))

(defmethod is-directory-p ((pathname pathname))
  (not (is-file-p pathname)))

(defun prefer-pathname-as-file (pathname)
  (handler-case (osicat:pathname-as-file pathname)
    (error () pathname))) ; cannot express / as a file

(defun canonicalize (pathname node)
  (or (handler-case
          (when-let* ((file-pathname (prefer-pathname-as-file pathname))
                      (truename (osicat:file-exists-p file-pathname :symbolic-link)))
            (return-from canonicalize
              (values
               (if (is-directory-p truename)
                   (osicat:pathname-as-directory pathname)
                   (prefer-pathname-as-file pathname))
               (nix:readlink file-pathname))))
        (nix:posix-error () 
          (return-from canonicalize nil)))
      (probe-file pathname)
      (error 'file-not-found :node node)))



(defun call-with-posix-error-translation (node thunk)
  (handler-case (funcall thunk)
    (nix:enoent  () (error 'file-not-found :node node))
    (nix:eexist  () (error 'file-exists :node node))
    (nix:einval  () (error 'invalid-operation :node node))
    (nix:eperm   () (error 'not-allowed :node node))
    (nix:enotdir () (error 'not-a-directory :node node))))

(defmacro with-posix-error-translation ((node) &body body)
  (with-thunk (body)
    `(call-with-posix-error-translation ,node ,body)))



(defclass native-node (regular-node-mixin)
  ((pathname :initarg :pathname :initform (required-argument :pathname) :reader node-key)
   (target)))

(defmethod print-object ((node native-node) stream)
  (with-slots (pathname) node
    (print-unreadable-object (node stream :type t)
      (write pathname :stream stream :pretty t))))

(defmethod ensure-valid ((node native-node))
  (with-slots (pathname target) node
    (setf (values pathname target) (canonicalize pathname node))
    (~>> (multiple-value-call #'%mix
           (if target (values 'native-link) (values))
           (if (is-directory-p pathname) 'native-directory 'native-file))
         (ensure-mixin)
         (change-class node))))

(defmethod is-file-p ((node native-node)) nil)
(defmethod is-directory-p ((node native-node)) nil)

(defmethod ensure-not ((node native-node) predicate)
  (with-slots (pathname) node
    (when (when-let (p (probe-file pathname)) (funcall predicate p))
      (error 'file-exists :node node))))

(defmethod make-file ((node native-node))
  (with-slots (pathname) node
    (ensure-not node #'is-directory-p)
    (with-open-file (s pathname :if-does-not-exist :create))
    (ensure-valid node)))

(defmethod make-directory ((node native-node))
  (with-slots (pathname) node
    (ensure-not node #'is-file-p)
    (callf #'uiop:ensure-directory-pathname pathname)
    (ensure-directories-exist pathname)
    (ensure-valid node)))

(defmethod make-symbolic-link ((node native-node) target)
  (with-posix-error-translation (node)
    (with-slots (pathname) node
      (callf #'prefer-pathname-as-file pathname)
      (nix:symlink target pathname)
      (ensure-valid node))))

(defmethod make-link ((node native-node) target)
  (error 'invalid-operation :node node))

(defmethod make-link ((node native-node) (target native-node))
  (with-posix-error-translation (node)
    (with-slots (pathname) node
      (with-slots ((target-pathname pathname)) target
        (nix:link target-pathname pathname)))))

(defmethod attributes ((node native-node))
  (with-slots (pathname) node
    (make-instance 'native-attributes :pathname pathname)))

(defmacro with-accessors* ((&rest accessors) instance &body body)
  ;; We're Lisp-2, might as well take advantage of that
  `(with-accessors
         ,(loop for slot in accessors collect (if (listp slot) slot (list slot slot)))
       ,instance
     ,@body))

(indent:define-indentation with-accessors* (:as with-accessors))

(defun destructure-timestamp (timestamp)
  (values (unix-seconds timestamp) (microseconds timestamp)))

(defmethod (setf attributes) (new (node native-node))
  (with-slots (pathname) node
    (with-accessors* (file-mode owner-id group-id apparent-size access-time modification-time) new
      (with-posix-error-translation (node)
        (let ((attr (attributes node)))
          (when file-mode
            (block :disregard
              (handler-bind ((nix:enoent ; ignore errors when chmod'ing broken symlinks
                               (lambda (e)
                                 (declare (ignore e))
                                 (when (is-symbolic-link-p node)
                                   (return-from :disregard)))))
                (nix:chmod pathname file-mode))))

          (when (or owner-id group-id)
            (nix:fchownat nix:at-fdcwd pathname
                          (or owner-id (owner-id attr))
                          (or group-id (group-id attr))
                          nix:at-symlink-nofollow))

          (when apparent-size
            (nix:truncate pathname apparent-size))

          (when (or access-time modification-time)
            (multiple-value-call #'nix:utimes pathname
              (destructure-timestamp (or access-time (access-time attr)))
              (destructure-timestamp (or modification-time (modification-time attr))))))))))

(defmethod filesystem-statistics ((node native-node))
  (with-slots (pathname) node
    (make-instance 'native-filesystem-statistics :pathname pathname)))

(defmethod rename ((from native-node) to) ; FIXME
  (error "Renaming to an arbitrary node class is not implemented."))

(defmethod rename ((from native-node) (to native-node))
  (rename-file (slot-value from 'pathname) (slot-value to 'pathname)))


(defun construct-node (pathname)
  (make-instance 'native-node :pathname pathname))

(defun make-native-node (pathname)
  (ensure-valid (construct-node pathname)))



(defclass native-file (file-mixin native-node) ())

(defmethod read-chunk ((file native-file) offset size)
  (with-slots (pathname) file
    (with-open-file (stream pathname :element-type 'octet)
      (lret ((data (make-array size :element-type 'octet :fill-pointer t)))
        (file-position stream offset)
        (setf (fill-pointer data) (read-sequence data stream))))))

(defmethod write-chunk ((file native-file) offset data)
  (with-slots (pathname) file
    (with-open-file (stream pathname
                            :element-type 'octet
                            :direction :output
                            :if-exists :overwrite)
      (file-position stream offset)
      (write-sequence data stream))))


(defmethod unlink ((node native-file))
  (with-slots (pathname) node
    (delete-file pathname)))

(defmethod node-name ((node native-file))
  (with-slots (pathname) node
    (uiop:native-namestring
     (make-pathname :host nil :device nil :directory nil :defaults pathname))))


(assert (classes-implement-p 'node 'native-file))



(defclass native-directory (directory-mixin native-node) ())

(defmethod child-of ((parent native-directory) child)
  (with-slots (pathname) parent
    (~>> (uiop:parse-native-namestring child)
         (merge-pathnames pathname)
         (construct-node))))

(defmethod lookup ((parent native-directory) child)
  (ensure-valid (child-of parent child)))

(defmethod children ((parent native-directory) &key count skip)
  (with-slots (pathname) parent
    (let* ((children (~> (make-pathname :name :wild :type :wild :version :wild)
                         (merge-pathnames pathname)
                         ;; Is the ordering deterministic?
                         (uiop:directory*)))
           (children (if skip (drop skip children) children))
           (children (if count (take count children) children)))
      (mapcar #'make-native-node children))))


(defmethod node-name ((node native-directory))
  (with-slots (pathname) node
    (last-elt (pathname-directory pathname))))

(defmethod unlink ((node native-directory))
  (with-slots (pathname) node
    (uiop:delete-empty-directory pathname)))


(assert (classes-implement-p 'node 'native-directory))



(defclass native-link (native-node)
  ((target :reader link-target)))

(defmethod is-symbolic-link-p ((link native-link)) t)



(defclass native-attributes ()
  ((pathname :initarg :pathname)
   (kind :reader file-type)
   (stat :reader attributes-stat)))

(defmethod initialize-instance :after ((self native-attributes) &key)
  (with-slots (pathname) self
    ;; otherwise stat on a directory symlink returns :directory as type
    (callf #'prefer-pathname-as-file pathname)))

(defmethod file-type :before ((self native-attributes))
  (with-slots (kind pathname) self
    (unless (slot-boundp self 'kind)
      ;; this also does a stat, but it is convenient for now.
      (setf kind (osicat:file-kind pathname)))))

(defmethod attributes-stat :before ((self native-attributes))
  (with-slots (stat pathname) self
    (unless (slot-boundp self 'stat)
      (setf stat (nix:lstat pathname)))))

(defclass unix-time ()
  ((sec  :initarg :sec  :initform (required-argument :sec)  :reader unix-seconds)
   (usec :initarg :usec :initform (required-argument :usec) :reader microseconds)))

(assert (classes-implement-p 'timestamp 'unix-time))

(defun ^unix-time (sec nsec struct)
  (make-instance 'unix-time
                 :sec  (max 0 (funcall sec struct))
                 :usec (max 0 (floor (/ (funcall nsec struct) 1000)))))

(local
  (defmacro defaccessor (method function)
    `(let ((function ,function))
       (defmethod ,method ((self native-attributes))
         (funcall function (attributes-stat self)))))

  (defmacro defaccessors (&body body)
    `(progn ,@(loop for (method function) in body collect `(defaccessor ,method ,function))))

  (defaccessors
    (apparent-size           #'nix:stat-size)
    (link-count              #'nix:stat-nlink)
    (file-mode               #'nix:stat-mode)
    (owner-id                #'nix:stat-uid)
    (group-id                #'nix:stat-gid)
    (access-time             (partial #'^unix-time #'nix:stat-atime-sec #'nix:stat-atime-nsec))
    (modification-time       (partial #'^unix-time #'nix:stat-mtime-sec #'nix:stat-mtime-nsec))
    (creation-time           (partial #'^unix-time #'nix:stat-ctime-sec #'nix:stat-mtime-nsec))
    (character-device-number #'nix:stat-rdev)))

(assert (classes-implement-p 'attributes 'native-attributes))



(defclass native-filesystem-statistics ()
  ((pathname :initarg :pathname :initform (required-argument :pathname))
   (optimum-transfer-size :reader optimum-transfer-size)
   (block-size            :reader block-size)
   (block-count           :reader block-count)
   (free-blocks           :reader free-blocks)
   (available-blocks      :reader available-blocks)))

(defmethod initialize-instance :after ((self native-filesystem-statistics) &key)
  (with-slots
        (pathname optimum-transfer-size block-size block-count free-blocks available-blocks) self
    (multiple-value-bind (f_bsize f_frsize f_blocks f_bfree f_bavail) (nix:statvfs pathname)
      (setf optimum-transfer-size f_bsize
            block-size            f_frsize
            block-count           f_blocks
            free-blocks           f_bfree
            available-blocks      f_bavail))))

(assert (classes-implement-p 'filesystem-statistics 'native-filesystem-statistics))
