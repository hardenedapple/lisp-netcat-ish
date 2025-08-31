;; Concurrency done with BORDEAUX-THREADS instead of SB-THREAD directly.
;; No better when on SBCL, should be implementation independant, but haven't
;; checked.

;; (load "/home/apple/.emacs.d/packages/slime/swank-loader.lisp")
;; (swank-loader:init)
;; (swank:create-server :port 4005 :style :spawn :dont-close t)

(defpackage :lisp-irc-bot
  (:use :common-lisp)
  (:export #:start-main
           #:threaded-irc-connection
           #:threaded-irc-ssl-connection
           #:establish-connection))

(in-package :lisp-irc-bot)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (ql:quickload :cl+ssl)
  (ql:quickload :usocket)
  (ql:quickload :bordeaux-threads))

(load "connection.lisp")
(load "irc_code.lisp")

;; Subclass for threaded connections
(defclass threaded-irc-connection (irc-connection)
  ((socket-lock :initarg :socket-lock
                :initform (bordeaux-threads:make-lock "socket-lock")
                :accessor socket-lock)))

(defclass threaded-irc-ssl-connection
    (irc-ssl-connection threaded-irc-connection) nil)

(defun write-to-bordeaux-locked-stream (socket-lock output-stream string)
  "Writes STRING to OUTPUT-STREAM, with SOCKET-LOCK held"
  (bordeaux-threads:with-lock-held (socket-lock)
    (format output-stream string)))

(defmethod write-to-connection ((connection-name threaded-irc-connection)
                                message-string)
  (write-to-bordeaux-locked-stream (socket-lock connection-name)
                                   (connection-stream connection-name)
                                   message-string))

;; Make more specific method for threaded connection
(defmethod establish-connection ((connection threaded-irc-connection))
  (let ((irc-socket (usocket:socket-connect (server-name connection)
                                            (server-port connection)
                                            :protocol :stream)))
    (setf (slot-value connection 'connection-socket) irc-socket)
    (setf (connection-stream connection)
          (usocket:socket-stream irc-socket))))


(defun close-connection (connection)
  "Close the stream of the given connection."
  (close (connection-stream connection))
  (usocket:socket-close (slot-value connection 'connection-socket)))

;;;; Do the loop over the input from the server.
;;;; When the server socket closes, return.
;;;; If the main-thread interrupts this one, just let it close.
(defun irc-handler-thread-function (connection finished-thread-condition)
  (unwind-protect
       (loop named main-loop
          do (handler-case
                 (let ((current-line (read-line (connection-stream connection))))
                   (apply-appropriate-actions
                    current-line (server-functions connection)))
               ((or cl+ssl::ssl-error-zero-return end-of-file) ()
                 (format t "~%~%SERVER HAS CLOSED CONNECTION~%~%")
                (loop-finish))))

    ;; With sbcl, this has to be done while holding the lock
    ;; i.e. (bordeaux-threads:with-lock-held  ... )
    (bordeaux-threads:condition-notify finished-thread-condition)))

(defun user-handler-thread-function (connection finished-thread-condition)
  (unwind-protect
       (loop named user-loop
          do (let ((current-line (read-line)))
               (if (string= "stop" current-line)
                   (loop-finish)
                   (apply-appropriate-actions
                    current-line (user-functions connection)))))
    (bordeaux-threads:condition-notify finished-thread-condition)))

(defun clearup-thread (thread-to-close)
  "If the thread is still alive, terminates it. Waits for the thread to return."
  (when (null thread-to-close)
    (return-from clearup-thread))
  (when (bordeaux-threads:thread-alive-p thread-to-close)
    (bordeaux-threads:destroy-thread thread-to-close))
  ;; Would ignore the specific error that would be raised because of
  ;; bordeaux-threads:destroy-thread, but that makes the code sbcl specific.
  (ignore-errors
    (bordeaux-threads:join-thread thread-to-close)))

(defun start-main (connection)
  (let* ((finished-thread-lock (bordeaux-threads:make-lock "end-queue-lock"))
         (finished-thread-condition (bordeaux-threads:make-condition-variable))
         (user-interface-thread
          (bordeaux-threads:make-thread
           #'(lambda ()
               (user-handler-thread-function
                connection finished-thread-condition)
               :name "user-handler")))
         (irc-socket-thread
          (bordeaux-threads:make-thread
           #'(lambda ()
               (irc-handler-thread-function
                connection finished-thread-condition))
           :name "socket-handler")))
    (unwind-protect
         (progn
           ;; Wait for one of the processes to finish then return.
           (bordeaux-threads:acquire-lock finished-thread-lock)
           (bordeaux-threads:condition-wait finished-thread-condition
                                            finished-thread-lock)
           (bordeaux-threads:release-lock finished-thread-lock))
      (progn
        (dolist (subordinate-thread (list irc-socket-thread user-interface-thread))
          (clearup-thread subordinate-thread))
        (close-connection connection)
        (format t "~%Have ended the connection~%")))))
