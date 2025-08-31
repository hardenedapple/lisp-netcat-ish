;;;; Multiplexing code using select(2)
;;;
;;; OUTLINE:
;;;   Multiplex using the select(2) syscall.
;;;   Works on file descriptors, not streams, so we use the function
;;;   DEAL-WITH-CONNECTION-INPUT from select_and_event_shared.lisp
;;;   Break out of the loop is as simple as calling (return).
;;;
;;;
;;;  HARDEN options:
;;;
;;;   MAIN-LOOP calling READ-LINE
;;;     Assumption:
;;;       Always a line to read when there is input from the user.
;;;       Works when reading from *STANDARD-INPUT*, from terminal buffering.
;;;       should also work when reading from file -- EOF would stop READ-LINE.
;;;     Possible Downside:
;;;       Hung program.
;;;     Proposed Solution:
;;;       NONE -- probably won't happen.
;;;

(load "select_and_event_shared.lisp")

;--------------------------------------------------------------------------------
;;; Use the SB-UNIX interface to select to know when input comes.
;;; This package is supposed to be internal, but the program's only for learning
;;; anyway.
;--------------------------------------------------------------------------------
(defun select-readable (stream-fds &optional timeout)
  "Given a list of file descriptors STREAM-FDS, waits until one or more are
available for reading. Returns a list of those which can be read.

If the optional argument TIMEOUT is given, then if no descriptor is ready after
TIMEOUT seconds, returns NIL.

Mainly taken from USOCKET::WAIT-FOR-INPUT-INTERNAL, but making the caller give
us file descriptors instead of assuming we're given sockets."
  (sb-alien:with-alien ((rfds (sb-alien:struct sb-unix:fd-set)))
    (sb-unix:fd-zero rfds)
    (dolist (fd stream-fds)
      (sb-unix:fd-set fd rfds))
    (multiple-value-bind (secs remainder)
        (floor (or timeout 1))
      (multiple-value-bind (count err)
          (sb-unix:unix-fast-select
           (1+ (apply #'max stream-fds))
           (sb-alien:addr rfds) nil nil
           (when timeout secs) (when timeout (floor (* 1000 remainder))))
        (if (null count)
            (unless (= err sb-posix:eintr)
              (error (sb-int:strerror err)))
            (when (< 0 count)
              (flet ((readable (fd) (sb-unix:fd-isset fd rfds)))
                (remove-if-not #'readable stream-fds))))))))

(defun main-loop (connection &optional (input-stream *standard-input*))
  (let ((connection-fd (get-fd (slot-value connection 'connection-socket)))
        (input-fd (get-fd input-stream))
        (unprocessed-data (make-string-output-stream))
        current-line)
    (unwind-protect
         (loop
            (let ((readable-fds (select-readable (list connection-fd input-fd))))
              ;; Server actions
              (when (member connection-fd readable-fds)
                (handler-case (setf unprocessed-data
                                    (deal-with-connection-input
                                     connection unprocessed-data))
                  ((or cl+ssl::ssl-error-zero-return end-of-file) ()
                    (format t "~%~%SERVER HAS CLOSED CONNECTION~%~%")
                   (return))))
              ;; STDIN actions
              (when (member input-fd readable-fds)
                (handler-case (setf current-line (read-line input-stream))
                  (end-of-file ()
                    (format t "~%~%Closing connection~%~%")
                    (return)))
                (when (string= "stop" current-line)
                  (return))
                (apply-appropriate-actions
                 current-line (user-functions connection)))))

      (progn (close-connection connection)
             (format t "~%Have ended the connection~%")))))
