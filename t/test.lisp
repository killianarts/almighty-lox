(defpackage #:lox/test
  (:use #:cl #:lox))

(in-package #:lox/test)

(defun test-scanning-strings ()
  (let* ((test-string "Hello, \"World!")
         (scanner (make-instance 'scanner :source test-string)))
    (scan-tokens test-string scanner)))

#+nil
(test-scanning-strings)

(defun test-scanning-integers ()
  (let* ((test-number "12345.06")
         (scanner (make-instance 'scanner :source test-number)))
    (scan-tokens test-number scanner)))

#+nil
(test-scanning-integers)

(defun test-scanning-identifiers ()
  (let* ((test-identifiers "these are some super fun identifiers")
         (scanner (make-instance 'scanner :source test-identifiers)))
    (scan-tokens test-identifiers scanner)))

#+nil
(test-scanning-identifiers)
