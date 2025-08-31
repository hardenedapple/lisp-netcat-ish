;;; OUTLINE:
;;;  Create the base for other code to work upon.
;;;  Alongside some helper functions which I've found useful, defines the
;;;  function which is the nub of the algorithm, taking an string and function
;;;  list and iterating over the function pairs in that list.
;;;  When the first function in a pair returns a non NIL value, calls the second
;;;  function in the pair.
;;;  If that second function returns NIL, ends the iteration, otherwise
;;;  continues.
;;;  Defines a BASE-CONNECTION class, which contains information that is
;;;  generally useful.
;;;  Defines generic functions WRITE-TO-CONNECTION and ESTABLISH-CONNECTION
;;;  along with implementing INITIALIZE-INSTANCE, and defining the
;;;  DEFAULT-USER-FUNCTIONS and DEFAULT-SERVER-FUNCTIONS which all connection
;;;  objects will have as their defaults.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (ql:quickload :cl+ssl))

(defclass base-connection ()
  ((connection-socket)
   (server-port :initarg :port :accessor server-port)
   (server-name :initarg :server :accessor server-name)
   (connection-stream :accessor connection-stream)
   (user-functions :initarg :pure-user-functions :accessor user-functions
                   :documentation "A List of (TEST ACTION) function pairs.

Each TEST takes a single line of text from the user and decides whether ACTION
should be called.

Each ACTION takes the same line of text from the user, and runs some action
based on it.")
   (server-functions :initarg :pure-server-functions :accessor server-functions
                     :documentation "A List of (TEST ACTION) function pairs.

Each TEST takes a single line of text from the server and decides whether ACTION
should be called.

Each ACTION takes the same line of text from the server, and runs some action
based on it."))
  (:documentation "Class representing a connection to some server."))

(defclass base-ssl-connection (connection) nil
  (:documentation "Represent a connection to some server encrypted by ssl."))

(defgeneric write-to-connection (connection message-string)
  (:documentation "Write MESSAGE-STRING over CONNECTION.

Some multiplexing methods want more control over what happens when a line is
written to the CONNECTION, this is here to allow dispatch on connection type.")
  (:method ((connection base-connection) message-string)
    (format (connection-stream connection) message-string)))

;; Function to handle ensuring line endings make sense
(defun write-line-to-connection (output-connection &rest format-parameters)
  "Ensures the string being written has \r\n on the end, then writes to the
output-stream.

Makes sure the buffer is flushed with FINISH-OUTPUT at the end."
  (let* ((my-string (apply #'format nil format-parameters))
         (string-length (length my-string))
         (line-ending (format nil "~C~C" #\return #\linefeed)))
    ;; If the string doesn't end with the line ending we need, add it.
    (unless (and (> string-length 2)
                 (string= (subseq my-string (- string-length 2))
                          line-ending))
      (setf my-string (concatenate 'string my-string line-ending)))
    ;; Write the new string to the output-stream
    (write-to-connection output-connection my-string)
    (finish-output (connection-stream output-connection))))

;-------------------------------------------------------------------------------
;;; Writing/reading helper functions
;-------------------------------------------------------------------------------
(defun show-writing (connection message)
  "Write a line to the connection, but also print it to *STDANDARD-OUTPUT*.

In order to keep the user in touch with the protocol used, whenever a message is
automatically sent, should show the user what's happening."
  (format t "~A~%" message)
  (write-line-to-connection connection message))

(defun line-is (input)
  "Check that the current line, minus whitespace, matches INPUT."
  (check-type input string)
  #'(lambda (input-line)
      (string= (string-trim '(#\return #\linefeed #\Space) input-line) input)))

(defun line-starts-with (beginning)
  "Return a function which takes a string and checks whether the start of said
string matches BEGINNING."
  (check-type beginning string)
  (let ((test-length (length beginning)))
    #'(lambda (input-line)
        (and (>= (length input-line) test-length)
             (string= beginning input-line :end2 test-length)))))

;-------------------------------------------------------------------------------
;;;; Create some default functions for our CONNECTION classes
;-------------------------------------------------------------------------------
;; Helper macros to add functions to the connection classes
(defmacro function-with-input-line (&body body)
  "Return a function with a parameter INPUT-LINE that has BODY as its body."
  `#'(lambda (input-line) (declare (ignorable input-line)) ,@body))

(defmacro add-function ((object slot) test action)
  "Create a list of two functions with INPUT-LINE as their only parameter.

The first has the body of TEST and the second has ACTION as its body.
Add this function pair to the SLOT-VALUE, SLOT of OBJECT.

Within the TEST and ACTION function bodies, INPUT-LINE is bound to the current
string we're processing, and CONNECTION is bound to the OBJECT given."
  `(let ((connection ,object))
     (push (list
            (function-with-input-line ,@test)
            (function-with-input-line ,@action))
           (,slot connection))))

(defgeneric default-user-functions (connection)
  (:documentation "Create the user functions default for this connection type.

This function creates default function pairs to go in the USER-FUNCTIONS slot of
a BASE-CONNECTION inheriting object.

Such functions should in general be built upon rather than displaced.

See the documentation for USER-FUNCTIONS in BASE-CONNECTION for an example of
what this function should return.")
  (:method-combination append)
  (:method append ((connection base-connection))
           `(
             ;; Default - send the message to the server.
             (,(function-with-input-line t)
               ,(function-with-input-line
                 (write-line-to-connection connection input-line))))))

(defgeneric default-server-functions (connection)
  (:documentation "Create the server functions default for this connection type.

This function creates default function pairs to go in the SERVER-FUNCTIONS slot
of a BASE-CONNECTION inheriting object.

Such functions should in general be built upon rather than displaced.

See the documentation for SERVER-FUNCTIONS in BASE-CONNECTION for an example of
what this function should return.")
  (:method-combination append)
  (:method append ((connection base-connection))
           `(
             ;; Default function - print to stdout
             (,(function-with-input-line t)
               ,(function-with-input-line (format t "~a~%" input-line)
                        (finish-output *standard-output*))))))

;; Add in the default functions when the instance is created
(defmethod initialize-instance :after ((connection base-connection)
                                       &key user-functions server-functions)
  ;; Default function lists for the class consists of whatever the user asks for
  ;; appended to these standard functions.
  ;; Checks the user/server-functions haven't been set before setting the
  ;; defaults.
  (unless (slot-boundp connection 'user-functions)
    (setf (user-functions connection)
          (append
           (if (not (functionp (first user-functions)))
               user-functions
               (list user-functions))
           (default-user-functions connection))))
  (unless (slot-boundp connection 'server-functions)
    (setf (server-functions connection)
          (append
           (if (not (functionp (first server-functions)))
               server-functions
               (list server-functions))
           (default-server-functions connection)))))

;-------------------------------------------------------------------------------
;;; Given a line, a CONNECTION object, and a slot to get functions on that
;;; object, iterate over the (test . action) pairs.
;;; When a test matches, apply the action, if the action returns NIL, finish the
;;; loop
;-------------------------------------------------------------------------------
(defun apply-appropriate-actions (current-line function-list)
  "Run all actions where CURRENT-LINE matches the test function in FUNCTION-LIST.
Stop once any action function returns NIL.

FUNCTION-LIST should be a List of (TEST ACTION) function pairs.

Each TEST takes a single line of text decides whether ACTION should be called.

Each ACTION takes the same line of text, and does some useful action based on
it."
  (unless (string= "" current-line)
    (loop :for (test action) :in function-list
       :do (when (and (funcall test current-line)
                      (not (funcall action current-line)))
             (loop-finish)))))

;-------------------------------------------------------------------------------
;;; Given a CONNECTION object, set up the CONNECTION-STREAM and
;;; CONNECTION-SOCKET slots with a connected stream and socket based on the
;;; connections' subtype
;-------------------------------------------------------------------------------
(defgeneric establish-connection (connection)
  (:documentation "Takes a CONNECTION object and populates its STREAM slot
with a connected stream depending on the type of the connection")
  (:method ((connection base-connection))
    (let ((socket (make-instance 'sb-bsd-sockets:inet-socket
                                 :type :stream :protocol :tcp))
          (host (sb-bsd-sockets:host-ent-address
                 (sb-bsd-sockets:get-host-by-name
                  (server-name connection))))
          (port (server-port connection)))
      (setf (slot-value connection 'connection-socket) socket)
      (setf (connection-stream connection)
            (sb-bsd-sockets:socket-make-stream
             socket :auto-close t :input t :output t))
      (sb-bsd-sockets:socket-connect socket host port)))
  (:method :after ((connection base-ssl-connection))
           (setf (connection-stream connection)
                 (cl+ssl:make-ssl-client-stream (connection-stream connection)
                                                :external-format '(:utf-8)))))

;-------------------------------------------------------------------------------
;;; Close the CONNECTIONs' stream
;-------------------------------------------------------------------------------
(defun close-connection (connection)
  "Close the stream of the given connection."
  (close (connection-stream connection)))
