(defpackage #:lox/ast
  (:use #:cl)
  (:local-nicknames (#:tokens #:lox/tokens))
  (:export
   #:print-expression
   #:binary
   #:make-binary
   #:binary-p
   #:copy-binary
   #:binary-left
   #:binary-operator
   #:binary-right
   #:grouping
   #:make-grouping
   #:grouping-p
   #:copy-grouping
   #:grouping-expression
   #:literal
   #:make-literal
   #:literal-p
   #:copy-literal
   #:literal-value
   #:unary
   #:make-unary
   #:unary-p
   #:copy-unary
   #:unary-operator
   #:unary-right
   #:parenthesize))
(in-package #:lox/ast)

(defstruct binary left operator right)
(defstruct grouping expression)
(defstruct literal value)
(defstruct unary operator right)

(defgeneric print-expression (expression-struct)
  (:documentation ""))

(defmethod print-expression ((this binary))
  (with-slots (left operator right) this
    (parenthesize (tokens:token-lexeme operator) left right)))

(defmethod print-expression ((this grouping))
  (parenthesize "group" (grouping-expression this)))

(defmethod print-expression ((this literal))
  (let ((val (or (literal-value this) "nil")))
    (format nil "~a" val)))

(defmethod print-expression ((this unary))
  (with-slots (operator right) this
    (parenthesize (tokens:token-lexeme operator) right)))

#+nil
(print-expression (make-binary :left "hello" :operator "goodbye" :right "goodnight"))

(defun parenthesize (name &rest expressions)
  (with-output-to-string (var)
    (loop
      :initially (format var "(~a" name)
      :for expression :in expressions
      :do (format var " ~a" (print-expression expression))
      :finally (format var ")"))))

#+nil
(parenthesize (make-literal :value "500"))
