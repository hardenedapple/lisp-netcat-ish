;;; OUTLINE:
;;;   The ftp protocol client implements three user commands, all to do with
;;;   handling the data connection.
;;;   data-to-stdout, data-to-file <file>, and data-from-file <file>
;;;   These commands take the rest of their line, and send that to the server,
;;;   but also account for establishing a data connection with the server, with
;;;   input or output established depending on which command the user requested.
;;;
;;;   To add these commands, we also have to account for the servers reply to
;;;   a PASV request, so a DEFAULT-SERVER-FUNCTION is also implemented.
;;;
;;;   Here we define commands that the user can execute at the prompt, along
;;;   with some helper functions for them.

;;;
;;;   PUT-DATA-TO-CONNECTION function
;;;     Assumption:
;;;       Data on INPUT-STREAM isn't too large
;;;     Possible Downside:
;;;       Run out of RAM, everything goes slow
;;;     Proposed Solution:
;;;       Check for this with FILE-LENGTH, with the alternative of a buffered
;;;       solution.
;;;
;;;   PUT-DATA-TO-CONNECTION function
;;;     Assumption:
;;;       Given a stream that FILE-LENGTH works with.
;;;     Possible Downside:
;;;       Raises an error, and crashes program
;;;     Proposed Solution:
;;;       NONE -- If given something that doesn't make sense, may as well crash
;;;       the program, there's not really much else I can do.
;;;

;-------------------------------------------------------------------------------
;;; Change active/passive connection
;-------------------------------------------------------------------------------
(defgeneric toggle-active-passive-ftp (connection)
  (:documentation
   "Toggle between FTP-PASSIVE-CONNECTION and FTP-ACTIVE-CONNECTION.
Is just a wrapper around CHANGE-CLASS, which works fine with these two classes,
as they have the exact same slots, and should have the same values in them.")
  (:method ((connection ftp-passive-connection))
    (change-class connection 'ftp-active-connection))
  (:method ((connection ftp-active-connection))
    (change-class connection 'ftp-passive-connection)))

;-------------------------------------------------------------------------------
;; Getting data
(let ((data-buffer (make-array 1024 :element-type '(unsigned-byte 8))))
  (defun get-from-data-connection
      (input-stream output-stream
       &aux (conversion-function
             (let ((element-type (stream-element-type output-stream)))
               (cond
                 ((subtypep element-type 'character)
                  (lambda (buffer) (map 'vector #'code-char buffer)))
                 ((subtypep element-type '(unsigned-byte 8))
                  (lambda (buffer) buffer))
                 ;; TODO -- more checks, and eventually do something if there's
                 ;;         something missing.
                 (t (progn
                      (format t "Currently unaccounted for ELEMENT-TYPE ~A~
                                 assuming can write UNSIGNED-BYTEs to it.~%"
                              element-type)
                      (lambda (buffer) buffer)))))))
    "Read from INPUT-STREAM, when reach end of file, return nil"
    ;; Rely on reaching EOF on INPUT-STREAM to return, which means we wait for
    ;; the server to close the connection which takes a little while.
    ;; The IRC server I use for testing sends me the size of the file as the
    ;; connection is opened, which I could use for optimization, but I don't
    ;; see this feature anywhere in the RFC, so I'm not using it on the
    ;; assumption it's not going to be widespread.
    (loop :for sequence-length = (read-sequence data-buffer input-stream)
       :until (= sequence-length 0)
       :do (write-sequence (funcall conversion-function data-buffer)
                           output-stream :start 0 :end sequence-length)
       :finally (close input-stream)
       (finish-output output-stream)
       (unless (interactive-stream-p output-stream)
         (close output-stream)))))

;-------------------------------------------------------------------------------
;; Putting data
(defun put-to-data-connection (output-stream input-stream)
  "Given a INPUT-STREAM to take data from, and the OUTPUT-STREAM
corresponding to the FTP data channel, send all data from OUTPUT-STREAM to
INPUT-STREAM.

OUTPUT-STREAM can either be a SOCKET or a STREAM."
  ;; Relies on only ever being passed an INPUT-STREAM that supports FILE-LENGTH,
  ;; and doesn't have too much data on it to just read it all in one go.
  (check-type input-stream file-stream)
  (let ((my-array (make-array (file-length input-stream)
                              :element-type '(unsigned-byte 8))))
    (read-sequence my-array input-stream)
    (write-sequence my-array output-stream))
  (close input-stream)
  (close output-stream))


(defun parse-user-data-channel-command (groups)
  "Takes a vector of length 2 with \"stdout\" or \"file\" as the first
element, and the second element containing the command for the server.
This command must be preceded by a filename if the first element is \"file\".

Parses this vector into the command to send to the server returns the COMMAND
and FILENAME as a list, both values are NIL if can't parse the input, and
FILENAME is NIL if parsed as going to stdout."
  (flet ((trim-spaces (input-string)
           (string-trim '(#\Space #\return #\linefeed #\Tab) input-string)))
    (cond ((/= (length groups) 2) (list nil nil))
          ((string= "stdout" (elt groups 0))
           (list (trim-spaces (elt groups 1)) nil))
          (t (let* ((command-info (elt groups 1))
                    (first-space (position #\Space command-info)))
               (mapcar #'trim-spaces
                       (list (subseq command-info (1+ first-space))
                             (subseq command-info 0 first-space))))))))


(let ((split-send-info (cl-ppcre:create-scanner "^data-from-\(file\) \(.+\)$"))
      (split-get-info (cl-ppcre:create-scanner "^data-to-\(stdout\|file\) \(.+\)$")))
  (defun passive/active-dispatch (input-line are-receiving)
    "Returns the server command, filename, default stream, and action function
for a data channel connection, depending on whether we're receiving or not"
    (flet ((command-and-filename (regex)
             (parse-user-data-channel-command
              (cadr
               (multiple-value-list
                (cl-ppcre:scan-to-strings regex input-line))))))
      (if are-receiving
          (append (command-and-filename split-get-info)
                  (list *standard-output* #'get-from-data-connection :output))
          (append (command-and-filename split-send-info)
                  (list nil #'put-to-data-connection :input))))))

(defun handle-data-connection (input-line connection receiving)
  "Reads the line the user has given us as a command.
Parses it into some instructions for us, and the instructions for the server.

Creates the data channel between us and the server, using the generic function
ASK-FOR-DATA-CONNECTION, sends the command meant for the server taken from
INPUT-LINE, and starts a separate thread to deal with reading from/writing to
the data channel."
  (destructuring-bind (server-command filename default-stream action direction)
      (passive/active-dispatch input-line receiving)
    (if (and server-command (or filename default-stream))
        (handle-data-connection-different
         connection
         (if filename (open filename
                            :direction direction
                            :if-exists :overwrite
                            :element-type '(unsigned-byte 8)
                            :if-does-not-exist :create)
             default-stream)
         server-command action)
        ;; If can't parse the information, complain loudly.
        (format t "~%server-command ~A~%filename ~A~%default-stream ~A~%~
                     Could not parse request: \"~A~%\""
                server-command filename default-stream input-line))))

(defmethod default-user-functions append ((connection ftp-connection))
  `(
    ;; User wants to send on data channel
    (,(line-starts-with "data-from-")
      ,(function-with-input-line
        (handle-data-connection input-line connection nil)
        nil))
    ;; User wants to receive on data channel
    (,(line-starts-with "data-to-")
      ,(function-with-input-line
        (handle-data-connection input-line connection T)
        nil))
    ;; If user writes PASV, change class to different type, but don't
    ;; send it to the server, otherwise it'll get confused.
    (,(line-is "PASV")
      ,(function-with-input-line
        (toggle-active-passive-ftp connection)
        nil))))
