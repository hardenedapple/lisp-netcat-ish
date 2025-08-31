;;; OUTLINE:
;;;   When multiplexing with file descriptors, but using streams for input and
;;;   output (which we do so we can have ssl encoding), we must make sure we
;;;   account for any buffering in the stream by getting all data from the
;;;   stream whenever there's any available.

(defclass connection (base-connection) nil)
(defclass ssl-connection (base-ssl-connection) nil)

(defgeneric get-fd (stream)
  (:documentation "Returns the file descriptor of the given stream.")
  (:method ((socket sb-bsd-sockets:socket))
    (sb-bsd-sockets:socket-file-descriptor socket))
  (:method ((stream synonym-stream))
    (sb-sys:fd-stream-fd (symbol-value (synonym-stream-symbol stream))))
  (:method ((stream t)) (sb-sys:fd-stream-fd stream)))

;; Helper function -- reads from CONNECTION, calling apply-appropriate-actions on
;; each line, but reads character-wise so we never block waiting for more input.
(defun deal-with-connection-input
    (connection retval &aux (input-stream (connection-stream connection)))
  "Read lines from the stream associated with CONNECTION, call
APPLY-APPROPRIATE-ACTIONS over the SERVER-FUNCTIONS of CONNECTION on each line
that is read.

RETVAL should be a STRING-OUTPUT-STREAM optionally containing an unprocessed,
incomplete line. When the server stops sending data, this function returns
RETVAL containing any unprocessed data i.e. any partial line that has been read."
  (loop :for char = (read-char input-stream)
     ;; Store everything that isn't an end-of-line character in retval
     :unless (or (equal #\linefeed char)
                 (equal #\return char))
     :do (write-char char retval)
     ;; If at the end of a line, deal with the line
     :when (equal char #\return)
     :do (apply-appropriate-actions (get-output-stream-string retval)
                                    (server-functions connection))
     ;; If there is no more data on the stream, but we haven't gotten the
     ;; newline yet, we give the server a little more time, but if no more
     ;; data comes, return with what we have now.
     ;; If there's no more data on the stream and we've just processed a line,
     ;; assume that's all the information the server's sending us at the
     ;; moment.
     :when (and (not (listen input-stream))
                (if (= 0 (sb-impl::string-output-stream-pointer retval))
                    (return retval)
                    t))
     :do (sleep 0.1)
     (unless (listen input-stream)
       (return retval))))
