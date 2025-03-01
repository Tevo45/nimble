;;;;

(defpackage :gone/share
  (:export #:shared-node-condition
           #:file-not-found #:not-a-directory #:not-a-file #:file-exitsts

           #:file
           #:read-chunk #:write-chunk

           #:directory
           #:child-of #:lookup #:children
           #:create-file #:create-directory
           #:remove-file #:remove-directory

           #:node
           #:file-name #:apparent-size #:rename)
  (:use :gone/prelude)
  (:import-from :protocols #:defprotocol))

(in-package :gone/share)



(defcondition shared-node-condition ()
  ((node   :initarg :node :reader condition-node)
   (prefix :initform "Unknown node condition"))
  (:report (lambda (self stream)
             (with-slots (node prefix) self
               (format stream "~a: ~a" prefix node)))))

#.(loop for (name prefix) in '((file-not-found  "File not found")
                               (not-a-directory "Not a directory")
                               (not-a-file      "Not a file")
                               (file-exists     "File exists"))
        collect `(defcondition ,name (shared-node-condition error)
                   ((prefix :initform ,prefix)))
          into forms
        finally (return `(progn ,@forms)))

(defprotocol file (file)
  (:method is-file-p ((node directory))
    (:documentation "Returns T if NODE is a file."))
  #+nil
  (:documentation "The protocol implemented by file nodes. Directories should also implement this protocol, but signal NOT-A-FILE when having any of it's methods called.")
  (:method read-chunk ((file file) offset size))
  (:method write-chunk ((file file) offset data)))

(defprotocol directory (directory)
  (:method is-directory-p ((node directory))
    (:documentation "Returns T if NODE is a directory."))
  #+nil
  (:documentation "The protocol implemented by directory nodes. Files should also implement this protocol, but signal NOT-A-DIRECTORY when having any of it's methods called.")
  (:method child-of ((parent directory) child)
    (:documentation "Return a NODE corresponding to a hypothetical CHILD under PARENT, even if such child does not currently exist."))
  (:method lookup ((parent directory) child)
    (:documentation "Return a NODE corresponding to CHILD under PARENT. Signals FILE-NOT-FOUND if no such node exists"))
  (:method children ((parent directory) &key count skip)
    (:documentation "Returns a list containing every children of NODE. If the current node does not represent a directory, signals NOT-A-DIRECTORY. COUNT and SKIP, when non-NIL, represent the maximum amount of entries to return, and the amount of entries to drop from the start of the enumeration, respectively."))

  (:method create-file ((parent node) name)
    (:documentation "Creates file NAME under PARENT, if it doesn't already exist, and returns the node corresponding to it."))
  (:method create-directory ((parent node) name)
    (:documentation "Creates directory NAME under PARENT, if it doesn't already exist, and returns the node corresponding to it."))

  (:method remove-file ((parent node) name)
    (:documentation "Removes file NAME from under PARENT, if it exists"))
  (:method remove-directory ((parent node) name)
    (:documentation "Removes directory NAME from under PARENT, if it exists.")))

(defprotocol node (node)
  (:implements file node)
  (:implements directory node)
  
  (:method file-name ((node node))
    (:documentation "Returns the name of the current node."))

  (:method apparent-size ((node node)))

  (:method rename ((from node) (to node))))



(defun canonicalize (pathname)
  (or (probe-file pathname)
      (error 'file-not-found :pathname pathname)))

(defmethod is-directory-p ((pathname pathname))
  (let ((pathname (canonicalize pathname)))
    (unless (pathname-name pathname)
      pathname)))

(defun as-directory (pathname)
  (or (is-directory-p pathname) (error 'not-a-directory :pathname pathname)))

(defmethod is-file-p ((pathname pathname))
  (unless (is-directory-p pathname)
    pathname))

(defun as-file (pathname)
  (or (is-file-p pathname) (error 'not-a-file :pathname pathname)))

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
