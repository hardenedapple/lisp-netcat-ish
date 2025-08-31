;;;   There are a few places where I depend on the server doing what I expect,
;;;   would like to make the code more robust.
;;;
;;;   In order of import (by my "reckoning").
;;;
;;;   Calling SOCKET-ACCEPT in DISPATCH-DATA-CONNECTION (on sockets)
;;;     Assumption:
;;;       Server will connect.
;;;     Possible Downside:
;;;       Freeze the program
;;;     Proposed Solution:
;;;       Put a timeout on waiting for connection
;;;       Either use a timeout with select(2), or use alarm(2)

(defclass ftp-connection (connection)
  ((server-port :initform 21)
   (server-name :initform "192.168.1.254")
   (server-system :accessor server-system)
   (data-action :initform nil)))

(load "ftp_data_connection_mode.lisp")

;-------------------------------------------------------------------------------
;;; Create the data connection, whether active or passive
;-------------------------------------------------------------------------------
(defgeneric dispatch-data-connection (ftp-connection action)
  (:documentation "Does all DATA-CONNECTION handling that can be done before
returning to the main loop.

For passive CONNECTIONs, this means sending \"PASV\" as a request, and storing
ACTION in CONNECTION to run when the server gets back to us.

For active CONNECTIONs, this means handling the entire request, including
running ACTION.")
  (:method ((connection ftp-passive-connection) action)
    ;; Say we want a passive connection
    (show-writing connection "PASV")
    ;; Store what needs to be done in DATA-ACTION
    (sb-ext:atomic-push action (slot-value connection 'data-action)))
  (:method ((connection ftp-active-connection) action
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
    ;; Run the action we were given
    (funcall action (sb-bsd-sockets:socket-make-stream
                     (sb-bsd-sockets:socket-accept listening-socket)
                     :auto-close t :input t :output t
                     :element-type '(unsigned-byte 8)))))

(defun finish-passive-request (connection data-address data-port)
  "Connect to the socket described by DATA-ADDRESS and DATA-PORT, and runs the
action stored in CONNECTION with the connection."
  (let ((action (sb-ext:atomic-pop (slot-value connection 'data-action))))
    (if action
        (funcall action
              (handler-case
                  (sb-bsd-sockets:socket-make-stream
                   (sb-bsd-sockets:socket-connect
                    (make-instance 'sb-bsd-sockets:inet-socket
                                   :type :stream :protocol :tcp)
                    data-address data-port)
                   :auto-close t :input t :output t
                   :element-type '(unsigned-byte 8))
                (sb-bsd-sockets:connection-refused-error ()
                  (format t "Failed to connect to described PORT!!~%")
                  (return-from finish-passive-request))))
        (format t "Recieved a PASV reply with no action registered!~%"))))

(defun handle-data-connection-different (connection local-stream
                                         server-command action)
  "Encapsulate the action when handling a data connection specific to this
implementation of the FTP protocol."
  (dispatch-data-connection
   connection
   #'(lambda (remote)
       (show-writing connection server-command)
       (funcall action remote local-stream))))

(load "ftp_user_functions.lisp")

(defmethod default-server-functions append ((connection ftp-connection))
  `(
    ;; When reading a servers reply to a PASV request, store the line in the
    ;; connection, and set the condition.
    (,(line-starts-with "227 ")
      ,(function-with-input-line
        (multiple-value-bind (data-address data-port)
            (parse-connection-info input-line)
          (if data-port
              (finish-passive-request connection data-address data-port)
              (format t "Server sent back invalid PASV port.~%")))
        T))))
