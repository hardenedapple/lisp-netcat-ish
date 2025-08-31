;;; OUTLINE:
;;;   Multiplex by establishing two threads, one listening for user input, and
;;;   one listening for some input by the server.
;;;   Break out of the loop by signalling a condition that the main thread is
;;;   waiting for.
;;
(eval-when (:compile-toplevel :load-toplevel :execute)
  (ql:quickload :cl+ssl))

(defclass connection (base-connection)
  ((socket-lock :initarg :socket-lock
                :initform (sb-thread:make-mutex :name "socket-lock")
                :accessor socket-lock)
   ;; This slot is only kind of needed.
   ;; The SBCL manual states that CONDITION-WAIT can be woken up spuriously, but
   ;; I've never experianced it.
   ;; This variable is here to mark that a wakeup was done on purpose.
   (really-done :initform nil)))

(defclass ssl-connection (base-ssl-connection connection) nil)

;; When writing to a CONNECTION, make sure the mutex on the socket it held
(defmethod write-to-connection ((connection connection) message-string)
  "Write MESSAGE-STRING to CONNECTION, while holding (SOCKET-LOCK CONNECTION)."
  (sb-thread:with-mutex ((socket-lock connection))
    (format (connection-stream connection) message-string)))

(defun handler-thread-common (stream action finished-thread-function)
  "Reads lines from STREAM, and applies ACTION to them in a loop.

When leaving this function, call FINISHED-THREAD-FUNCTION.

Contains the shared logic for SERVER-HANDLER-THREAD-FUNCTION and
USER-HANDLER-THREAD-FUNCTION."
  (unwind-protect
       (handler-case
           (loop
              (when (funcall action (read-line stream))
                (return)))
         ((or cl+ssl::ssl-error-zero-return end-of-file) ()
           (format t "~%~%SERVER HAS CLOSED CONNECTION~%~%")))
    (funcall finished-thread-function)))

(defun server-handler-thread-function (connection finished-thread-function)
  "Read lines from (CONNECTION-STREAM CONNECTION), and call
APPLY-APPROPRIATE-ACTIONS on each one.

When interrupted, either by something like SB-THREAD:TERMINATE-THREAD or by the
server closing the connection, call FINISHED-THREAD-FUNCTION before returning."
  (handler-thread-common (connection-stream connection)
                         #'(lambda (line) (apply-appropriate-actions
                                           line (server-functions connection)))
                         finished-thread-function))

(defun user-handler-thread-function (connection
                                     finished-thread-function input-stream)
  "Read lines from INPUT-STREAM, and call APPLY-APPROPRIATE-ACTIONS on each one.

When interrupted, either by something like SB-THREAD:TERMINATE-THREAD, reading
the line \"stop\", or by reaching an EOF, call FINISHED-THREAD-FUNCTION before
returning."
  (handler-thread-common
   input-stream
   #'(lambda (line)
       (if (string= "stop" line) t
           (apply-appropriate-actions line (user-functions connection))))
   finished-thread-function))

(defun clearup-thread (thread-to-close)
  "If the thread is still alive, terminates it. Waits for the thread to return."
  (check-type thread-to-close sb-thread:thread)
  (when (sb-thread:thread-alive-p thread-to-close)
    (sb-thread:terminate-thread thread-to-close))
  (handler-case
      (sb-thread:join-thread thread-to-close)
    (sb-thread:join-thread-error ())))

(defun main-loop (connection &optional (input-stream *standard-input*))
  (let* ((finished-thread-lock (sb-thread:make-mutex :name "waitqueue-lock"))
         (finished-thread-condition (sb-thread:make-waitqueue))
         (finished-thread-function
          #'(lambda () (sb-thread:with-mutex (finished-thread-lock)
                         (sb-ext:compare-and-swap
                          (slot-value connection 'really-done) nil t)
                         (sb-thread:condition-notify finished-thread-condition))))
         (user-interface-thread
          (sb-thread:make-thread
           #'(lambda () (user-handler-thread-function
                         connection finished-thread-function input-stream)
                     :name "user-handler")))
         (server-socket-thread
          (sb-thread:make-thread
           #'(lambda () (server-handler-thread-function
                         connection finished-thread-function))
           :name "socket-handler")))
    (unwind-protect
         (progn
           ;; Wait for one of the processes to finish then return.
           (sb-thread:with-mutex (finished-thread-lock)
             (loop :until (slot-value connection 'really-done)
                :do (sb-thread:condition-wait
                     finished-thread-condition finished-thread-lock))))
      (progn
        (dolist (subordinate-thread
                  (list server-socket-thread user-interface-thread))
          (clearup-thread subordinate-thread))
        (close-connection connection)
        (format t "~%Have ended the connection~%")))))
