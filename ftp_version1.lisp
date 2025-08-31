;;; OUTLINE:
;;;   ftp_shared.lisp describes the shared parts of ftp (that text is also
;;;   included in ftp_user_functions.lisp),
;;;
;;;   When the user requests a data connection, this version of the FTP protocol
;;;   does that by spawning a new thread to handle it.
;;;   For a PASV connection, we have to wait for the server to send a reply, and
;;;   that reply has to be handled by the multiplexing code.
;;;   To do this, when the user requests the data, we spawn a thread waiting for
;;;   a condition, and when the server gives us some data, the condition is
;;;   signalled, and the reply stored in our connection object.

;;; Things I want to test
;;;   Do servers wait for existing data connections to close before opening new
;;;   ones?
;;;   Do servers allow more than one data connection passive port to be
;;;   listening at once?
;;;
;;;   Both of the above will determine whether there are race conditions.
;;;
;;;   Currently going on the point in the RFC (page 19) which says the server is
;;;   responsible for closing the data connection under the following conditions ...
;;;   and in that list there's the item
;;;     The port specification is changed by a command from the user.
;;;   I'm reading this as saying that if I send either a PORT ... or PASV
;;;   command, the original data connection is closed.
;;;
;;;   Will TEST this in the future.

;;;   There are a few places where I depend on the server doing what I expect,
;;;   would like to make the code more robust.
;;;
;;;   In order of import (by my "reckoning").
;;;
;;;   Calling SOCKET-ACCEPT in DISPATCH-DATA-CONNECTION (on sockets)
;;;     Assumption:
;;;       Server will connect.
;;;     Possible Downside:
;;;       Server doesn't connect, leave a hung background thread
;;;     Proposed Solution:
;;;       Put a timeout on waiting for connection
;;;       Either use a timeout with select(2), or use alarm(2)
;;;
;;;   GET-PASSIVE-DETAILS function
;;;     Assumption:
;;;       Race condition on DATA-CHANNEL-DETAILS never hurts us
;;;        (would also be fine if FTP server never accepts multiple transactions
;;;         at a time -- see if this is the case for FTP)
;;;        currently, it seems the FTP server I test with closes its previous
;;;        opened passive port when a new request is received, must check this
;;;        more thoroughly.
;;;     Possible Downside:
;;;       Multiple receiving passive threads get each others connection info.
;;;       Hence wrong info send/received on each channel.
;;;     Proposed solution:
;;;       Keep an ordered list of requests in the class, and when getting
;;;       passive details wait until it's our turn.
;;;

(defclass ftp-connection (connection)
  ((server-port :initform 21)
   (server-name :initform "192.168.1.254")
   (server-system :accessor server-system)
   (data-channel-details :initform nil
                         :documentation "Stores a list of server connection
details given to us, most recent first.

Should, in normal use only transiently hold a single value, and go back to NIL
very soon, older values are currently stored for debugging purposes.")
   (data-channel-signal :initform (list
                                   (sb-thread:make-mutex)
                                   (sb-thread:make-waitqueue))
                        :accessor data-channel-signal
                        :documentation "Contains a MUTEX / WAITQUEUE pairing to
handle synchronisation between threads.")))

(load "ftp_data_connection_mode.lisp")

(defmacro with-data-channel-signalling ((connection) &body body)
  `(destructuring-bind (dc-mutex dc-condition)
       (data-channel-signal ,connection)
     ,@body))

(defun get-passive-details (connection)
  "Gets details of the passive CONNECTION from the server."
  ;; Wait for the server to send us some details.
  ;; If the passive details aren't given to us, then CONDITION-WAIT returns NIL,
  ;; and we return NIL
  (loop
     :for details = (sb-ext:atomic-pop
                     (slot-value connection 'data-channel-details))
     :until details
     :while (with-data-channel-signalling (connection)
              (sb-thread:with-mutex (dc-mutex)
                (sb-thread:condition-wait dc-condition dc-mutex
                                          :timeout 1)))
     :finally (return details)))

;-------------------------------------------------------------------------------
;;; Data channel functions get or put data to channel
;-------------------------------------------------------------------------------
(defgeneric dispatch-data-connection (remote local-stream action)
  (:documentation "Given an LOCAL-STREAM and a REMOTE, run ACTION with them.

Dispatches on REMOTE, if it's a CONNECTION then acts for a passive command,
which requires waiting for the server to give us its connection info.
If INPUT is a socket, acts for an active command, waiting first for the server
to connect to this socket.")
  (:method ((remote connection) local-stream action)
    (flet ((exit-with-message (message)
             (format t message)
             (return-from dispatch-data-connection)))
      (funcall action
               (multiple-value-bind (data-address data-port)
                   (parse-connection-info
                    (let ((details (get-passive-details remote)))
                      (if details details
                          (exit-with-message "No response to PASV request from server~%"))))
                 (if (not data-port)
                     (exit-with-message "Server sent back invalid PASV port.~%")
                     (handler-case
                         (sb-bsd-sockets:socket-make-stream
                          (sb-bsd-sockets:socket-connect
                           (make-instance 'sb-bsd-sockets:inet-socket
                                          :type :stream :protocol :tcp)
                           data-address data-port)
                          :auto-close t :input t :output t
                          :element-type '(unsigned-byte 8))
                       (sb-bsd-sockets:connection-refused-error ()
                         (exit-with-message "Failed to connect to described PORT!!~%")))))
               local-stream)))
  (:method ((remote sb-bsd-sockets:inet-socket) local-stream action)
    (funcall action
             (sb-bsd-sockets:socket-make-stream
              ;; Harden this -- what if the server doesn't connect?
              (sb-bsd-sockets:socket-accept remote)
              :auto-close t :input t :output t
              :element-type '(unsigned-byte 8))
             local-stream)))


;-------------------------------------------------------------------------------
;;; Create the data connection, whether active or passive
;-------------------------------------------------------------------------------
(defgeneric ask-for-data-connection (ftp-connection)
  (:documentation "Asks the server for a data-channel. Dispatches on the type of
ftp connection, for a passive connection simply sends the request for a
connection to the server, for an active connection creates a listening socket,
and sends the server the information to connect to it.

Returns the original CONNECTION when is passive, returns the created INET-SOCKET
when is active.")
  ;; The different return types have been chosen, as they represent how far we can
  ;; get in connecting before some blocking operation has to take place.
  ;; With an active connection, calling accept(2) to get a STREAM will block, and
  ;; with a passive connection, we can't get read connection details from the
  ;; server (because that's the job of the multiplexing code.
  ;;
  ;; Rather than be confusing, I use this different return types to determine
  ;; how to finish setting up the connection.
  ;;
  ;; We could make the passive and active connections both return the same
  ;; thing, but we would then have to add some logic to distinguish between
  ;; active and passive connections when forming the rest of the connection.
  ;;
  ;; One thought was to store a list of listening sockets for a active
  ;; connections in a class slot, and pass the connection object around.
  ;;
  ;; This usually works (in fact I haven't gotten it to break), but with
  ;; multiple receiving threads running at the same time, there's a race
  ;; condition on which thread gets which socket (similar to the race condition
  ;; we have in GET-PASSIVE-DETAILS (see notes at top)).
  ;;
  ;; Given the choice between returning different data types and using a generic
  ;; function to overload between them VS returning the same data type using a
  ;; generic function to dispatch on the same class hierarchy, but having to
  ;; add more logic to watch out for race conditions, I choose to keep the
  ;; different return types.
  (:method ((connection ftp-passive-connection))
    ;; Say we want a passive connection
    (show-writing connection "PASV")
    connection)
  (:method ((connection ftp-active-connection)
            &aux (listening-socket
                  (make-instance 'sb-bsd-sockets:inet-socket
                                 :type :stream :protocol :tcp)))
    ;; Bind this current socket to our address, with a port chosen by the
    ;; server.
    (sb-bsd-sockets:socket-bind
     listening-socket
     (sb-bsd-sockets:socket-name (slot-value connection 'connection-socket)) 0)
    (sb-bsd-sockets:socket-listen listening-socket 1)
    ;; Send the PORT command with the information of our connection
    (show-writing connection (create-connection-info listening-socket))
    ;; Do the shared part of the work, with new process waiting for a
    ;; connection, ready to read from it when the time comes.
    listening-socket))

(defun handle-data-connection-different (connection local-stream
                                         server-command action)
  "Encapsulate the action when handling a data connection specific to this
implementation of the FTP protocol."
  (sb-thread:make-thread
   #'dispatch-data-connection
   :arguments (list (ask-for-data-connection connection)
                    local-stream action))
  (show-writing connection server-command))

(load "ftp_user_functions.lisp")

(defmethod default-server-functions append ((connection ftp-connection))
  `(
    ;; When reading a servers reply to a PASV request, store the line in the
    ;; connection, and set the condition.
    (,(line-starts-with "227 ")
      ,(function-with-input-line
        (sb-ext:atomic-push
         input-line (slot-value connection 'data-channel-details))
        (with-data-channel-signalling (connection)
          (sb-thread:with-mutex (dc-mutex)
            (sb-thread:condition-notify dc-condition)))))))
