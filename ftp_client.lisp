;; (load "/home/apple/.emacs.d/packages/slime/swank-loader.lisp")
;; (swank-loader:init)
;; (swank:create-server :port 4005 :style :spawn :dont-close t)

(defpackage :lisp-ftp-bot
  (:use :common-lisp))
(in-package :lisp-ftp-bot)

;; We are using the connection class
(load "connection.lisp")

;;;; Either choose to use select(2) or threads to manage the connection
;; (load "select_code.lisp")
;; (load "concurrent_code.lisp")
(load "event_handler.lisp")

;; Creating an FTP client -- two alternate implementations
;; (load "ftp_version2.lisp")
(load "ftp_version1.lisp")

(defun new-connection ()
  (let ((my-connection (make-instance *default-connection-name*)))
    (establish-connection my-connection)
    (main-loop my-connection)))

(new-connection)
