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
  (let* ((test-identifiers " I I like these are some super fun identifiers I like")
         (scanner (make-instance 'scanner :source test-identifiers)))
    (scan-tokens test-identifiers scanner)))

#+nil
(test-scanning-identifiers)

(defun test-ast ()
  (let ((expression (make-binary :left (make-unary :operator (make-token :minus "-" nil 1)
                                                   :right (make-literal :value "123"))
                                 :operator (make-token :star "*" nil 1)
                                 :right (make-grouping :expression (make-literal :value "45.67")))))
    (print-expression expression)))

#+nil
(test-ast)

(defun test-parser ()
  (let* ((source "-123 * 45.67")
         (scanner (make-instance 'scanner :source source))
         (*tokens* (scan-tokens source scanner))
         (expression (parse-expression *tokens*)))
    (print-expression expression)))

#+nil
(test-parser)
