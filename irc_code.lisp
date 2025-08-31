;;; OUTLINE:
;;;   IRC protocol code.
;;;   Implement one user function, and one server function.
;;;   The user function reads any NICK command given by the user, and before
;;;   letting other functions handle it updates CURRENT-NICK of the
;;;   CONNECTION object.
;;;   The server function replies to any PING request with the appropriate PONG
;;;   reply.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (ql:quickload :cl-utilities))

(defparameter *default-connection-name* 'irc-ssl-connection)

(defclass irc-connection (connection)
  ((server-port :initform 6667)
   (server-name :initform "chat.freenode.net")
   (current-nick :initarg :nick :initform "hardenedapple"
                 :accessor current-nick)
   (connection-stream :accessor connection-stream))
  (:documentation "This class represents one connection to an IRC server."))

;; Subclass for ssl connections
(defclass irc-ssl-connection (irc-connection ssl-connection)
  ((server-port :initform 7000)))

(defmethod  default-user-functions append ((connection irc-connection))
  `(
    ;; If sending a NICK command, update CURRENT-NICK
    (,(line-starts-with "NICK")
      ,(function-with-input-line
        "Returns non-nil, so functions after it are also applied."
        (setf (current-nick connection)
              (second
               (cl-utilities:split-sequence #\Space input-line)))))))

(defmethod default-server-functions append ((connection irc-connection))
  `(
    ;; Deal with all PING requests from the IRC server
    (,(line-starts-with "PING")
      ,(function-with-input-line
        (write-line-to-connection
         connection "PONG ~a"
         (second (cl-utilities:split-sequence #\Space input-line)))))))
