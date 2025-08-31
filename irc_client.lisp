;; (load "/home/apple/.emacs.d/packages/slime/swank-loader.lisp")
;; (swank-loader:init)
;; (swank:create-server :port 4005 :style :spawn :dont-close t)

(defpackage :lisp-irc-bot
  (:use :common-lisp))
(in-package :lisp-irc-bot)

;; We are using the connection class
(load "connection.lisp")

;;;; Either choose to use select(2) or threads to manage the connection
;; (load "select_code.lisp")
;; (load "concurrent_code.lisp")
(load "event_handler.lisp")

;; Creating an IRC client
(load "irc_code.lisp")

(defun new-connection ()
  (let ((my-connection (make-instance *default-connection-name*)))
    (establish-connection my-connection)
    (main-loop my-connection)))

(new-connection)
