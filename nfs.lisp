;;;;

(defpackage :gone/nfs
  (:use :gone/prelude :gone/exports :gone/share)
  (:import-from :frpc #:defprogram #:defrpc
                #:defxenum #:defxtype* #:defxstruct #:defxunion
                #:make-xunion)
  (:import-from :trivial-indent)
  (:import-from :dissect)
  (:import-from :protocols #:classes-implement-p))

(in-package :gone/nfs)



(indent:define-indentation defxenum (4 &body))

(indent:define-indentation defxunion (:as defclass))



(defprogram nfs 100003)

(defconstant MAXDATA 8192)
(defconstant MAXPATHLEN 1024)
(defconstant MAXNAMELEN 255)
(defconstant COOKIESIZE 4)
(defconstant FHSIZE 32)

;; this seems to be missing from the RFC, but is defined by https://pubs.opengroup.org/onlinepubs/009629799/chap7.htm
#+nil
(defxtype* nfscookie ()
  (:array :octet COOKIESIZE))

(defxtype* nfscookie () :uint32)

;; this... doesn't seem to be specified anywhere?
(defxtype* nfsdata () (:varray* :octet))

(defxenum stat
  (:NFS_OK 0)
  (:NFSERR_PERM 1)
  (:NFSERR_NOENT 2)
  (:NFSERR_IO 5)
  (:NFSERR_NXIO 6)
  (:NFSERR_ACCES 13)
  (:NFSERR_EXIST 17)
  (:NFSERR_NODEV 19)
  (:NFSERR_NOTDIR 20)
  (:NFSERR_ISDIR 21)
  (:NFSERR_FBIG 27)
  (:NFSERR_NOSPC 28)
  (:NFSERR_ROFS 30)
  (:NFSERR_NAMETOOLONG 63)
  (:NFSERR_NOTEMPTY 66)
  (:NFSERR_DQUOT 69)
  (:NFSERR_STALE 70)
  (:NFSERR_WFLUSH 99))

(defxenum ftype
  (:non-file         0)  ; NFNON
  (:regular-file     1)  ; NFREG
  (:directory        2)  ; NFDIR
  (:block-device     3)  ; NFBLK
  (:character-device 4)  ; NFCHR
  (:symbolic-link    5)) ; NFLNK

(defun as-ftype (file-type)
  (case file-type
    ((:pipe :socket) :non-file)
    (t file-type)))

#+nil
(deftype file-type ()
  `(member :NFNON :NFREG :NFDIR :NFBLK :NFCHR :NFLNK))

#+nil
(defxtype* fhandle ()
  (:array :octet FHSIZE))

(defxstruct fhandle ()
  (export-number :uint64)
  (file-id       :uint64)
  (unused-1      :uint64)
  (unused-2      :uint64))

(defxstruct timeval ()
  (seconds  :uint32)
  (useconds :uint32))

#.(loop with self = '#:self
        for (slot method) in '((seconds unix-seconds) (useconds microseconds))
        collect `(defmethod ,method ((,self timeval))
                   (with-slots (,slot) ,self
                     ,slot))
          into methods
        finally (return `(progn ,@methods)))

(defxstruct fattr ()
  (type      ftype)
  (mode      :uint32)
  (nlink     :uint32)
  (uid       :uint32)
  (gid       :uint32)
  (size      :uint32)
  (blocksize :uint32)
  (rdev      :uint32)
  (blocks    :uint32)
  (fsid      :uint32)
  (fileid    :uint32)
  (atime     timeval)
  (mtime     timeval)
  (ctime     timeval))

;; The RFC says:
;;
;;    A "size" of zero means the file should be truncated.  A
;;    value of -1 indicates a field that should be ignored.
;;
;; but... they're all unsigned?
(defxstruct sattr ()
  (mode  :uint32)
  (uid   :uint32)
  (gid   :uint32)
  (size  :uint32)
  (atime timeval)
  (mtime timeval))

(defgeneric dummy-value-p (value)
  (:method ((n integer))
    ;; Assume uint32
    (or (= n -1) (= n #xFFFFFFFF)))
  (:method ((time timeval))
    (with-slots (seconds useconds) time
      (and (dummy-value-p seconds) (dummy-value-p useconds)))))

#.(loop with self = '#:self
        for (slot attr) in '((mode  file-mode)
                             (uid   owner-id)
                             (gid   group-id)
                             (size  apparent-size)
                             (atime access-time)
                             (mtime modification-time))
        collect `(defmethod ,attr ((,self sattr))
                   (with-slots (,slot) ,self
                     (unless (dummy-value-p ,slot)
                       ,slot)))
          into methods
        finally (return `(progn ,@methods)))

(assert (classes-implement-p 'mutable-attributes 'sattr))

(defxtype* filename () :string)
(defxtype* path () :string)

(defxunion attrstat (stat)
  (:NFS_OK fattr)
  (otherwise :void))

(defxstruct diropargs ()
  (dir  fhandle)
  (name filename))

(defxstruct diropres-ok ()
  (file       fhandle)
  (attributes fattr))

(defxunion diropres (stat)
  (:NFS_OK diropres-ok)
  (otherwise :void))



(defun resolve-fhandle (fhandle)
  (let* ((export (~> fhandle fhandle-export-number id->export))
         (file   (lookup-file-id export (fhandle-file-id fhandle))))
    (verbose "   -> referring to ~a:~a~%" export file)
    (values export file)))

(defun as-timeval (timestamp)
  (make-timeval :seconds (unix-seconds timestamp) :useconds (microseconds timestamp)))

(defparameter *fake-block-size* 512) ; maybe we should make an effort to expose the real size instead?

(defun resolve-attributes (export node)
  (let* ((attr (attributes node))
         (type (as-ftype (file-type attr)))
         (size (apparent-size attr)))
    (make-fattr
     :type type
     :mode (file-mode attr)
     :nlink (link-count attr)
     :uid (owner-id attr)
     :gid (group-id attr)
     :size size
     :blocksize *fake-block-size*
     :rdev (character-device-number attr)
     :blocks (ceiling (/ size *fake-block-size*))
     :fsid (export-id export)
     :fileid (intern-node export node)
     :atime (as-timeval (access-time attr))
     :mtime (as-timeval (modification-time attr))
     :ctime (as-timeval (creation-time attr)))))

(defun as-fhandle (export file)
  (make-fhandle
   :export-number (export-id export)
   :file-id (intern-node export file)))

(defxstruct fs-statistics ()
  (tsize  :uint32)
  (bsize  :uint32)
  (blocks :uint32)
  (bfree  :uint32)
  (bavail :uint32))

(defun as-fs-statistics (stats)
  (make-fs-statistics
   :tsize (optimum-transfer-size stats)
   :bsize (block-size stats)
   :blocks (block-count stats)
   :bfree (free-blocks stats)
   :bavail (available-blocks stats)))

(defvar *debug* t)

(deftype error-kind ()
  `(member :union :error-code))

(defun call-with-error-mapping (kind thunk)
  (local
    (defun nfs-error (error-code)
      (lambda (&rest args)
        (declare (ignore args))
        (return-from call-with-error-mapping
          (ecase-of error-kind kind
            (:union (make-xunion error-code nil))
            (:error-code error-code)))))
    
    (handler-bind
        (((or no-such-export no-such-file) (nfs-error :NFSERR_STALE))
         (file-not-found                   (nfs-error :NFSERR_NOENT))
         (not-a-directory                  (nfs-error :NFSERR_NOTDIR))
         (not-a-file                       (nfs-error :NFSERR_ISDIR))
         (not-allowed                      (nfs-error :NFSERR_PERM))
         (file-exists                      (nfs-error :NFSERR_EXIST))
         (invalid-operation                (nfs-error :NFSERR_IO)) ; ?

         (error (lambda (e)
                  (with-simple-restart (continue "Report NFSERR_IO and continue.")
                    (if *debug*
                        (invoke-debugger e)
                        (dissect:present e *error-output*))
                    (fresh-line))
                  (funcall (nfs-error :NFSERR_IO)))))
      (funcall thunk))))

(defmacro with-error-mapping ((&optional (kind :union)) &body body)
  (with-thunk (body)
    `(call-with-error-mapping ',kind ,body)))

(defparameter *verbose-output* *standard-output*)
(defparameter *verbose* t)

(defun verbose (format-string &rest args)
  (when *verbose*
    (let ((*print-lines* 24)
          (*print-right-margin* 80)
          (*print-miser-width* 40))
      (apply #'format *verbose-output* format-string args))))

(defun log-call (function argument)
  (verbose "-> ~a: ~a~%" function argument))

(defun log-return (function argument)
  (verbose "<- ~a: ~a~%~%" function argument))

(defmacro nfs-handler (name (argument) &body body)
  (destructuring-bind (name &optional (kind :union)) (ensure-list name)
    `(lambda (,argument)
       (log-call ',name ,argument)
       (lret ((value (with-error-mapping (,kind) ,@body)))
         (log-return ',name value)))))

(defrpc NFSPROC_NULL 0 :void :void
  (:program nfs 2)
  (:handler (constantly nil)))

(defrpc NFSPROC_GETATTR 1 fhandle attrstat
  (:program nfs 2)
  (:handler
   (nfs-handler GETATTR (fhandle)
     (multiple-value-bind (export file) (resolve-fhandle fhandle)
       (~>> (resolve-attributes export file)
            (make-xunion :NFS_OK))))))

(defxstruct sattrargs ()
  (file       fhandle)
  (attributes sattr))

(defrpc NFSPROC_SETATTR 2 sattrargs attrstat
  (:program nfs 2)
  (:handler
   (nfs-handler SETATTR (sattrargs)
     (with-slots (file attributes) sattrargs
       (multiple-value-bind (export file) (resolve-fhandle file)
         (setf (attributes file) attributes)
         (~>> (resolve-attributes export file)
              (make-xunion :NFS_OK)))))))

(defrpc NFSPROC_ROOT 3 :void :void
  (:program nfs 2)
  (:handler (constantly nil)))

(defrpc NFSPROC_LOOKUP 4 diropargs diropres
  (:program nfs 2)
  (:handler
   (nfs-handler LOOKUP (diropargs)
     (multiple-value-bind (export file) (resolve-fhandle (diropargs-dir diropargs))
       (let ((file (lookup file (diropargs-name diropargs))))
         (~>> (make-diropres-ok
               :file (as-fhandle export file)
               :attributes (resolve-attributes export file))
              (make-xunion :NFS_OK)))))))

(defxunion readlinkres (stat)
  (:NFS_OK path)
  (otherwise :void))

(defrpc NFSPROC_READLINK 5 fhandle readlinkres
  (:program nfs 2)
  (:handler
   (nfs-handler READLINK (fhandle)
     (multiple-value-bind (export file) (resolve-fhandle fhandle)
       (declare (ignore export))
       (make-xunion :NFS_OK (link-target file))))))

(defxstruct readargs ()
  (file       fhandle)
  (offset     :uint32)
  (count      :uint32)
  (totalcount :uint32))

(defxstruct readres-ok ()
  (attributes fattr)
  (data       nfsdata))

(defxunion readres (stat)
  (:NFS_OK readres-ok)
  (otherwise :void))

(defrpc NFSPROC_READ 6 readargs readres
  (:program nfs 2)
  (:handler
   (nfs-handler READ (readargs)
     (with-slots (file offset count) readargs
       (multiple-value-bind (export file) (resolve-fhandle file)
         (~>> (make-readres-ok
               :attributes (resolve-attributes export file)
               :data (read-chunk file offset count))
              (make-xunion :NFS_OK)))))))

(defrpc NFSPROC_WRITECACHE 7 :void :void
  (:program nfs 2)
  (:handler (constantly nil)))

(defxstruct writeargs ()
  (file        fhandle)
  (beginoffset :uint32)
  (offset      :uint32)
  (totalcount  :uint32)
  (data        nfsdata))

(defrpc NFSPROC_WRITE 8 writeargs attrstat
  (:program nfs 2)
  (:handler
   (nfs-handler WRITE (writeargs)
     (with-slots (file offset data) writeargs
       (multiple-value-bind (export file) (resolve-fhandle file)
         (write-chunk file offset data)
         (make-xunion :NFS_OK (resolve-attributes export file)))))))

(defxstruct createargs ()
  (where      diropargs)
  (attributes sattr))

(defun create-entry (createargs constructor)
  (with-slots (dir name) (createargs-where createargs)
    (multiple-value-bind (export directory) (resolve-fhandle dir)
      (let ((entry (funcall constructor (child-of directory name))))
        (setf (attributes entry) (createargs-attributes createargs))
        (~>> (make-diropres-ok
              :file (as-fhandle export entry)
              :attributes (resolve-attributes export entry))
             (make-xunion :NFS_OK))))))

(defrpc NFSPROC_CREATE 9 createargs diropres
  (:program nfs 2)
  (:handler
   (nfs-handler CREATE (createargs)
     (create-entry createargs #'make-file))))

(defun remove-entry (diropargs)
  (with-slots (dir name) diropargs
    (multiple-value-bind (export directory) (resolve-fhandle dir)
      (declare (ignore export))
      (unlink (lookup directory name))
      :NFS_OK)))

(defrpc NFSPROC_REMOVE 10 diropargs stat
  (:program nfs 2)
  (:handler
   (nfs-handler (REMOVE :error-code) (diropargs)
     (remove-entry diropargs))))

(defxstruct renameargs ()
  (from diropargs)
  (to   diropargs))

(defrpc NFSPROC_RENAME 11 renameargs stat
  (:program nfs 2)
  (:handler
   (nfs-handler (RENAME :error-code) (renameargs)
     (with-slots (from to) renameargs
       (multiple-value-bind (from-export from-dir) (resolve-fhandle (diropargs-dir from))
         (declare (ignore from-export))
         (multiple-value-bind (to-export to-dir) (resolve-fhandle (diropargs-dir to))
           (declare (ignore to-export))
           (rename
            (lookup from-dir (diropargs-name from))
            (child-of to-dir (diropargs-name to)))
           :NFS_OK))))))

(defxstruct linkargs ()
  (from fhandle)
  (to   diropargs))

(defrpc NFSPROC_LINK 12 linkargs stat
  (:program nfs 2)
  (:handler
   (nfs-handler (LINK :error-code) (linkargs)
     (with-slots (from to) linkargs
       (with-slots (dir name) to
         (multiple-value-bind (from-export from-file) (resolve-fhandle from)
           (declare (ignore from-export))
           (multiple-value-bind (to-export to-directory) (resolve-fhandle dir)
             (declare (ignore to-export))
             (make-link (child-of to-directory name) from-file)
             :NFS_OK)))))))

(defxstruct symlinkargs ()
  (from       diropargs)
  (to         path)
  (attributes sattr))

(defrpc NFSPROC_SYMLINK 13 symlinkargs stat
  (:program nfs 2)
  (:handler
   (nfs-handler (SYMLINK :error-code) (symlinkargs)
     (with-slots (from to attributes) symlinkargs
       (with-slots (dir name) from
         (multiple-value-bind (export directory) (resolve-fhandle dir)
           (declare (ignore export))
           (let ((link (make-symbolic-link (child-of directory name) to)))
             (setf (attributes link) attributes)
             :NFS_OK)))))))

(defrpc NFSPROC_MKDIR 14 createargs diropres
  (:program nfs 2)
  (:handler
   (nfs-handler MKDIR (createargs)
     (create-entry createargs #'make-directory))))

(defrpc NFSPROC_RMDIR 15 diropargs stat
  (:program nfs 2)
  (:handler
   (nfs-handler (RMDIR :error-code) (diropargs)
     (remove-entry diropargs))))

(defxstruct entry-node ()
  (fileid    :uint32)
  (name      filename)
  (cookie    nfscookie)
  (nextentry entry))

(defxtype* entry ()
  (:optional entry-node))

(defxstruct readdirres-ok ()
  (entries entry)
  (eof     :boolean))

(defxunion readdirres (stat)
  (:NFS_OK readdirres-ok)
  (otherwise :void))

(defxstruct readdirargs ()
  (dir    fhandle)
  (cookie nfscookie)
  (count  :uint32))

(defrpc NFSPROC_READDIR 16 readdirargs readdirres
  (:program nfs 2)
  (:handler
   (nfs-handler READDIR (readdirargs)
     (with-slots (dir cookie count) readdirargs
       (multiple-value-bind (export file) (resolve-fhandle dir)
         (let* ((entries (children file :skip cookie :count count))
                (length (length entries))
                (1st-cookie (1+ cookie))
                (enumerated (mapcar #'list (iota length :start 1st-cookie) entries)))
           (make-xunion
            :NFS_OK
            (if entries
                (make-readdirres-ok
                 :entries (reduce (lambda (next entry)
                                    (destructuring-bind (cookie entry) entry
                                      (make-entry-node
                                       :fileid (intern-node export entry)
                                       :name (node-name entry)
                                       :cookie cookie
                                       :nextentry next)))
                                  (nreverse enumerated) ; FIXME?
                                  :initial-value nil))
                (make-readdirres-ok :entries nil :eof t)))))))))

(defxunion statfsres (stat)
  (:NFS_OK fs-statistics)
  (otherwise :void))

(defrpc NFSPROC_STATFS 17 fhandle statfsres
  (:program nfs 2)
  (:handler
   (nfs-handler STATFS (fhandle)
     (multiple-value-bind (export file) (resolve-fhandle fhandle)
       (declare (ignore export))
       (~>> file filesystem-statistics as-fs-statistics (make-xunion :NFS_OK))))))
