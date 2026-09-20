;;;;

(defpackage :nimble/server
  (:export #:main)
  (:use :nimble/prelude)
  (:import-from :nimble/nfs)
  (:import-from :nimble/mount)
  (:import-from :nimble/exports #:export-tree)
  (:import-from :nimble/native #:make-native-node)
  (:import-from :nimble/logging #:*verbose* #:verbose)
  (:import-from :adopt)
  (:import-from :trivial-indent)
  (:import-from :bordeaux-threads)
  (:import-from :uiop)
  (:import-from :with-user-abort #:with-user-abort #:user-abort))

(in-package :nimble/server)



(indent:define-indentation adopt:make-option (4 &body))



(defparameter *ui*
  (adopt:make-interface
   :name "nimble"
   :summary "serve files over the NFSv2 protocol"
   :usage "[OPTIONS] [EXPORT DIRECTORY]..."
   :help "Nimble is a userspace NFSv2 server. It takes a list of EXPORT and DIRECTORY pairs, specifying the NFS share name and the host directory to serve, respectively, and exposes that to the network as NFS shares, handling nfs v2 and mount v1 RPC calls as appropriate.

If an RPC portmapper is detected to be running, Nimble attempts to register it's mount and nfs services with it, which may silently fail if the required services and versions have already been registered with the server (Linux's mountd in particular is known to register itself as a mount v1 handler even when there are no corresponding nfs v2 shares being served). Nimble may also act as it's own portmapper, if none is detected."
   :contents (list (adopt:make-option 'version
                     :long "version"
                     :help "Display version and exit."
                     :reduce (constantly t))
                   (adopt:make-option 'help
                     :long "help" :short #\h
                     :help "Display help and exit."
                     :reduce (constantly t))
                   (adopt:make-option 'verbose
                     :long "verbose" :short #\v
                     ;; FIXME this isn't exacly true; only non-stub NFS and MOUNT calls are get
                     ;; logged currently.
                     :help "Enable extra diagnostic messages. Among other things, this makes the server log the arguments and return value to every RPC call received."
                     :reduce (constantly t))
                   (adopt:make-option 'quiet
                     :result-key 'verbose
                     :long "quiet" :short #\q
                     :help "Disable extra diagnostic messages (the default)."
                     :reduce (constantly nil))
                   (adopt:make-option 'tcp-port
                     :parameter "PORT"
                     :long "tcp-port" :short #\t
                     :initial-value 0
                     :help "TCP port in which to listen for connections (default to a random port)."
                     :reduce #'adopt:last
                     :key #'parse-integer)
                   (adopt:make-option 'udp-port
                     :parameter "PORT"
                     :long "udp-port" :short #\u
                     :initial-value 0
                     :help "UDP port in which to listen for connections (default to a random port)."
                     :reduce #'adopt:last
                     :key #'parse-integer))))

(defun version ()
  (let ((commit #.(if-let (file (or *compile-file-truename* *load-truename*))
                    (ignore-errors
                      (~>> (uiop:run-program '("git" "rev-parse" "HEAD") :output :string)
                           (string-trim #(#\Newline))
                           (concat "commit ")))
                    "somewhere, hopefully")))
    (format t "The nimble NFSv2 exporter, built from ~a~%" commit)))

(defun run (exports &key (verbose t))
  (let* ((*verbose* verbose)
         (server (frpc:make-rpc-server :programs '("nfs" "mount"))))
    (loop for (export directory) on exports by #'cddr do
      (let ((node (make-native-node (uiop:parse-native-namestring directory))))
        (export-tree export node)
        (verbose "~a -> ~a~%" export node)))
    (verbose "Trying my best!~%")
    (unwind-protect
         (~>> (frpc:start-rpc-server server)
              (frpc::rpc-server-thread)
              (bt:join-thread))
      (verbose "Bye bye.~%")
      (frpc:stop-rpc-server server))))

(defun main ()
  (handler-case
      (with-user-abort
        (multiple-value-bind (arguments options) (adopt:parse-options *ui*)
          (when (gethash 'help options)
            (adopt:print-help-and-exit *ui*))
          (when (gethash 'version options)
            (version)
            (adopt:exit))
          (assert (evenp (length arguments)) nil "Mismatched export-directory pair.")
          (run arguments :verbose (gethash 'verbose options))))
    (error (e)
      (adopt:print-error-and-exit e))
    (user-abort ()
      (adopt:exit 1))))

(defun build ()
  (asdf:make :nimble))
