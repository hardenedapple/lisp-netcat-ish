;;; OUTLINE:
;;;   Contains functions to parse and create data connection information for
;;;   communicating the data channel connections with an FTP server.
;;;   Also defines some classes, in order to differentiate between active and
;;;   passive ftp data transfers.

;;; TODO
;;;   Read the FTP RFC
;;;     different data TYPEs -- currently assume get (UNSIGNED-BYTE 8) elements
;;;     different transmission MODEs (including EOF's)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (ql:quickload :cl-utilities)
  (ql:quickload :cl-ppcre))

(defparameter *default-connection-name* 'ftp-passive-connection)

(defclass ftp-passive-connection (ftp-connection) nil)
(defclass ftp-active-connection (ftp-connection) nil)

;-------------------------------------------------------------------------------
;;; Connection info by FTP -- create and parse
;-------------------------------------------------------------------------------
(defun parse-connection-list (input-list)
  "Helper function for PARSE-CONNECTION-INFO.
Takes a list of the numbers sent to us by the server, converts it into an
address and a port, and returns them as multiple values.

Returns (values ADDRESS PORT), e.g. given (list 192 168 1 0 44 19)
returns (values #(192 168 1 0) 11283, where the last two elements in the list
define the port."
  (when (= (length input-list) 6)
    (loop :for count :below 4
       :for (head . rest-list) = input-list :then rest-list
       :collecting head :into address
       :finally
       (return (values (make-array 4 :initial-contents address)
                       (destructuring-bind (left right)
                           rest-list
                         (+ (* left (expt 16 2)) right)))))))

(defun parse-connection-info (input-line)
  "Parse a line from the server containing the passive connection info we
need to connect to.

Return (values ADDRESS PORT), e.g.
given \"some preceding text (192,168,1,0,44,19 )\",
returns (values #(192 168 1 0) 11283),
where the last two numbers in the comma separated values define the part."
  (parse-connection-list
   (mapcar
    (lambda (val) (parse-integer (remove-if-not #'digit-char-p val)))
    (cl-utilities:split-sequence
     #\, (subseq input-line (position #\( input-line))))))

(defun create-connection-info (socket)
  "Create the \"PORT ...\" message describing the listening SOCKET."
  (multiple-value-bind (address port)
      (sb-bsd-sockets:socket-name socket)
    (with-output-to-string (output-string)
      (let ((address (map 'list #'identity address)))
        (format output-string "PORT ~A" (car address))
        (dolist (number (append (cdr address)
                                (multiple-value-list (truncate port (expt 16 2)))))
          (format output-string ",~A" number))))))
