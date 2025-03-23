;;;;

(defpackage :nimble/mount
  (:use :nimble/prelude :nimble/exports)
  (:import-from :frpc #:defprogram #:defrpc
                #:defxenum #:defxtype* #:defxstruct #:defxunion
                #:make-xunion)
  (:import-from :trivial-indent)
  (:import-from :nimble/nfs #:FHSIZE #:fhandle #:make-fhandle)
  (:import-from :nimble/rpc #:handler))

(in-package :nimble/mount)



(defprogram mount 100005)

(defconstant MNTPATHLEN 1024)
(defconstant MNTNAMLEN 255)

(defxenum mount-status
  (:mount-ok 0)
  (:no-such-export 2))

(defxunion fhstatus (mount-status)
  (:mount-ok fhandle)
  (otherwise :void))

(defxtype* dirpath () :string)

(defxtype* name () :string)

(defrpc MOUNTPROC_NULL 0 :void :void
  (:program mount 1)
  (:handler (constantly nil)))

(defrpc MOUNTPROC_MNT 1 dirpath fhstatus
  (:program mount 1)
  (:handler
      (handler MNT (path)
        (handler-case
            (let* ((export (path->export path))
                   (file-id (intern-node export (export-base export))))
              (make-xunion :mount-ok (make-fhandle
                                      :export-number (export-id export)
                                      :file-id file-id)))
          (no-such-export ()
            (make-xunion :no-such-export nil))))))

(defxstruct mountlist-entry ()
  (hostname  name)
  (directory dirpath)
  (nextentry mountlist))

(defxtype* mountlist ()
  (:optional mountlist-entry))

(defrpc MOUNTPROC_DUMP 2 :void mountlist
  (:program mount 1)
  (:handler (constantly nil)))

(defrpc MOUNTPROC_UMNT 3 dirpath :void
  (:program mount 1)
  (:handler (constantly nil)))

(defrpc MOUNTPROC_UMNTALL 4 :void :void
  (:program mount 1)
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
  (:program mount 1)
  (:handler
      (handler EXPORT (void)
        (reduce (lambda (next export)
                  (make-export-entry :filesys export :next next))
                (exported-paths) :initial-value nil))))
