;;;;

(defpackage :gone/share
  (:export #:shared-node-condition
           #:file-not-found #:not-a-directory #:not-a-file #:file-exitsts

           #:file
           #:read-chunk #:write-chunk

           #:directory
           #:child-of #:lookup #:children
           #:create-file #:create-directory

           #:node
           #:node-name #:node-key #:apparent-size #:rename
           #:make-file #:make-directory
           #:unlink

           #:file-mixin #:directory-mixin)
  (:use :gone/prelude)
  (:import-from :protocols #:defprotocol #:classes-implement-p #:instances-implement-p))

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
  #+nil
  (:documentation "The protocol implemented by file nodes. Directories should also implement this protocol, but signal NOT-A-FILE when having any of it's methods beside IS-FILE-P is called.")
  (:method is-file-p ((node file))
    (:documentation "Returns T if NODE is a file."))
  
  (:method read-chunk ((file file) offset size)
    (:documentation "Read an array of up to SIZE octets from FILE starting at OFFSET."))
  (:method write-chunk ((file file) offset data)
    (:documentation "Write the array of octets DATA into FILE starting at OFFSET.")))

(defprotocol directory (directory)
  #+nil
  (:documentation "The protocol implemented by directory nodes. Files should also implement this protocol, but signal NOT-A-DIRECTORY when having any of it's methods beside IS-DIRECTORY-P is called.")
  (:method is-directory-p ((node directory))
    (:documentation "Returns T if NODE is a directory."))
  
  (:method child-of ((parent directory) child)
    (:documentation "Return a POINTER corresponding to a hypothetical CHILD under PARENT, even if such child does not currently exist."))
  (:method lookup ((parent directory) child)
    (:documentation "Return a NODE corresponding to CHILD under PARENT. Signals FILE-NOT-FOUND if no such node exists"))
  (:method children ((parent directory) &key count skip)
    (:documentation "Returns a list containing every children of NODE. If the current node does not represent a directory, signals NOT-A-DIRECTORY. COUNT and SKIP, when non-NIL, represent the maximum amount of entries to return, and the amount of entries to drop from the start of the enumeration, respectively.")))

(defprotocol pointer (pointer)
  (:method make-file ((pointer pointer))
    (:documentation "Creates a file at the tree position pointed to by POINTER, if one does not already exist. Returns a NODE corresponding to the created file."))
  (:method make-directory ((pointer pointer))
    (:documentation "Creates a directory at the tree position pointed to by POINTER, if one does not already exist. Returns a NODE corresponding to the created directory.")))

(defprotocol node (node)
  (:implements file node)
  (:implements directory node)
  
  (:method node-name ((node node))
    (:documentation "Returns the name of the current node."))

  (:method node-key ((node node)))

  (:method apparent-size ((node node)))

  (:method rename ((from node) to))
  (:method unlink ((node node))
    (:documentation "Removes NODE from it's current tree.")))

(defun nodep (value)
  (instances-implement-p 'node value))

(deftype node ()
  `(satisfies nodep))



(defclass file-mixin () ())

(defmethod is-file-p ((node file-mixin)) t)
(defmethod is-directory-p ((node file-mixin)) nil)

(defmethod child-of ((parent file-mixin) child) (error 'not-a-directory :node parent))
(defmethod lookup ((parent file-mixin) child) (error 'not-a-directory :node parent))
(defmethod children ((parent file-mixin) &key &allow-other-keys) (error 'not-a-directory :node parent))

(defmethod create-file ((parent file-mixin) name) (error 'not-a-directory :node parent))
(defmethod create-directory ((parent file-mixin) name) (error 'not-a-directory :node parent))

(defmethod remove-file ((parent file-mixin) name) (error 'not-a-directory :node parent))
(defmethod remove-directory ((parent file-mixin) name) (error 'not-a-directory :node parent))

(assert (classes-implement-p 'directory 'file-mixin))


(defclass directory-mixin () ())

(defmethod is-file-p ((node directory-mixin)) nil)
(defmethod is-directory-p ((node directory-mixin)) t)

(defmethod read-chunk ((file directory-mixin) offset size) (error 'not-a-file :node file))
(defmethod write-chunk ((file directory-mixin) offset data) (error 'not-a-file :node file))

(assert (classes-implement-p 'file 'directory-mixin))
