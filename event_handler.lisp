;;; OUTLINE:
;;;   Instead of creating our own method of event handling, dispatch to the SBCL
;;;   internal event loop.
;;;   This does mean that we have to account for the specifics of how it works,
;;;   creating closures because the event loop calls actions with the file
;;;   descriptor that's become active as the only argument.
;;;   The event loop works on file descriptors, not streams, so we use the
;;;   function DEAL-WITH-CONNECTION-INPUT from select_and_event_shared.lisp
;;;   Break out of the loop must be done with some non-local return mechanism,
;;;   we have the choice of CATCH and THROW vs a CONDITION.
;;;   For this particular case, I've chosen CATCH and THROW.

(load "select_and_event_shared.lisp")

(defun create-user-handler (input-stream functions &aux current-line)
  "Create a user handler function for use in MAIN-LOOP."
  #'(lambda (in-fd) (declare (ignore in-fd))
            (handler-case (setf current-line (read-line input-stream))
              (end-of-file ()
                (format t "~%~%Closing connection~%~%")
                (throw 'end-of-connection :user-eof)))
            (if (string= "stop" current-line)
                (throw 'end-of-connection :user-request-stop)
                (apply-appropriate-actions current-line functions))))

(defun create-server-handler (connection
                              &aux (unprocessed-data (make-string-output-stream)))
  "Create a server handler function for use in MAIN-LOOP."
  #'(lambda (in-fd) (declare (ignore in-fd))
            (handler-case (setf unprocessed-data (deal-with-connection-input
                                                  connection unprocessed-data))
              ((or cl+ssl::ssl-error-zero-return end-of-file) ()
                (format t "~%~%SERVER HAS CLOSED CONNECTION~%~%")
               (throw 'end-of-connection :server-eof)))))

;; Using add-fd-handler functions from sb-sys.
(defun main-loop (connection &optional (input-stream *standard-input*))
  (let ((connection-fd (get-fd (slot-value connection 'connection-socket)))
        (input-fd (get-fd input-stream)))
    (sb-sys:with-fd-handler (input-fd
                             :input
                             (create-user-handler
                              input-stream (user-functions connection)))
      (sb-sys:with-fd-handler (connection-fd
                               :input
                               (create-server-handler connection))
        (unwind-protect
             (catch 'end-of-connection
               (loop (sb-sys:serve-all-events)))
          (progn
            (close-connection connection)
            (format t "~%Have ended the connection~%")))))))
