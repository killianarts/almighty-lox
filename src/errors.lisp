(defpackage #:lox/errors
  (:use #:cl)
  (:export
   #:lox-error
   #:report
   #:*lox-errors*
   #:*had-error*))

(in-package #:lox/errors)

(defvar *had-error* nil
  "Global variable that indicates whether an error occured or not.")

(defvar *lox-errors* nil)

(defun lox-error (line message)
  (setf *lox-errors* (append (list (report nil nil message)) *lox-errors*))
  (setf *had-error* t))

(defun report (line location message)
  (setf *had-error* t)
  (format nil "~&Error on line ~s. Location: ~s. ~s.~%" line location message))

