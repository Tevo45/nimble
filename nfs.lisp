;;;;

(defpackage :gone/nfs
  (:use :cl :alexandria :serapeum :gone/filesystem)
  (:import-from :frpc #:defprogram #:defrpc
                #:defxenum #:defxtype* #:defxstruct #:defxunion)
  (:import-from :trivial-indent))

(in-package :gone/nfs)



(trivial-indent:define-indentation defxenum (4 &body))

(trivial-indent:define-indentation defxunion (:as defclass))



(defprogram nfs 100003)

(defconstant MAXDATA 8192)
(defconstant MAXPATHLEN 1024)
(defconstant MAXNAMELEN 255)
(defconstant COOKIESIZE 4)
(defconstant FHSIZE 32)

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
  (:NFNON 0)
  (:NFREG 1)
  (:NFDIR 2)
  (:NFBLK 3)
  (:NFCHR 4)
  (:NFLNK 5))

(defxtype* fhandle ()
  (:array :octet FHSIZE))

(defxstruct timeval ()
  (seconds  :uint32)
  (useconds :uint32))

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

(defxstruct sattr ()
  (mode  :uint32)
  (uid   :uint32)
  (gid   :uint32)
  (size  :uint32)
  (atime timeval)
  (mtime timeval))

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



(defrpc NFSPROC_NULL 0 :void :void
  (:program nfs 2)
  (:handler (constantly nil)))

(defrpc NFSPROC_GETATTR 1 fhandle attrstat
  (:program nfs 2))

(defrpc NFSPROC_SETATTR 2 sattrargs attrstat
  (:program nfs 2))

(defrpc NFSPROC_ROOT 3 :void :void
  (:program nfs 2)
  (:handler (constantly nil)))

(defrpc NFSPROC_LOOKUP 4 diropargs diropres
  (:program nfs 2))

(defrpc NFSPROC_READLINK 5 fhandle readlinkres
  (:program nfs 2))

(defxstruct readargs ()
  (file       fhandle)
  (offset     :uint32)
  (count      :uint32)
  (totalcount :uint32))

(defrpc NFSPROC_READ 6 readargs readres
  (:program nfs 2)
  (:handler
   (lambda (readargs)
     (with-slots (file offset count) readargs
       (if-let ((tree (wire-array->tree file)))
         ()
         (make))))))

(defrpc NFSPROC_WRITECACHE 7 :void :void
  (:program nfs 2)
  (:handler (constantly nil)))

(defrpc NFSPROC_WRITE 8 writeargs attrstat
  (:program nfs 2))

(defrpc NFSPROC_CREATE 9 createargs diropres
  (:program nfs 2))

(defrpc NFSPROC_REMOVE 10 diropargs stat
  (:program nfs 2))

(defrpc NFSPROC_RENAME 11 renameargs stat
  (:program nfs 2))

(defrpc NFSPROC_LINK 12 linkargs stat
  (:program nfs 2))

(defrpc NFSPROC_SYMLINK 13 symlinkargs stat
  (:program nfs 2))

(defrpc NFSPROC_MKDIR 14 createargs diropres
  (:program nfs 2))

(defrpc NFSPROC_RMDIR 15 diropargs stat
  (:program nfs 2))

(defrpc NFSPROC_READDIR 16 readdirargs readdirres
  (:program nfs 2))

(defrpc NFSPROC_STATFS 17 fhandle statfsres
  (:program nfs 2))
