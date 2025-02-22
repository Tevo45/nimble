;;;;

(defpackage :gone/mount
  (:use :cl :alexandria :serapeum)
  (:import-from :frpc #:defprogram #:defrpc
                #:defxenum #:defxtype* #:defxstruct #:defxunion
                #:make-xunion)
  (:import-from :trivial-indent)
  (:import-from :gone/nfs #:FHSIZE #:fhandle)
  (:import-from :gone/exports #:path->export #:exported-paths #:export-base #:intern-path))

(in-package :gone/mount)



(defprogram mount 100005)

(defconstant MNTPATHLEN 1024)
(defconstant MNTNAMLEN 255)

(defxunion fhstatus (uint32)
  (0 fhandle)
  (otherwise :void))

(defxtype* dirpath () :string)

(defxtype* name () :string)

(defrpc MOUNTPROC_NULL 0 :void :void
  (:program mount 3)
  (:handler (constantly nil)))

(defrpc MOUNTPROC_MNT 1 dirpath fhstatus
  (:program mount 3)
  (:handler
   (lambda (path)
     (if-let (export (path->export path))
       (make-xunion 0 (intern-path export (export-base export)))
       (make-xunion 2 nil)))))

(defxstruct mountlist-entry ()
  (hostname  name)
  (directory dirpath)
  (nextentry mountlist))

(defxtype* mountlist ()
  (:optional mountlist-entry))

(defrpc MOUNTPROC_DUMP 2 :void mountlist
  (:program mount 3)
  (:handler (constantly nil)))

(defrpc MOUNTPROC_UMNT 3 dirpath :void
  (:program mount 3)
  (:handler (constantly nil)))

(defrpc MOUNTPROC_UMNTALL 4 :void :void
  (:program mount 3)
  (:handler (constantly nil)))

(defxstruct group-entry ()
  (grname name)
  (grnext groups))

(defxtype* groups ()
  (:optional group-entry))

(defxstruct export-entry ()
  (filesys dirpath)
  (groups  groups)
  (next    exportlist))

(defxtype* exportlist ()
  (:optional export-entry))

(defrpc MOUNTPROC_EXPORT 5 :void exportlist
  (:program mount 3)
  (:handler
   (lambda (void)
     (declare (ignore void))
     (reduce (lambda (next export)
               (make-export-entry :filesys export :next next))
             (exported-paths) :initial-value nil))))
