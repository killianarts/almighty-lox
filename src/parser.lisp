(defpackage #:lox/parser
  (:use #:cl)
  (:local-nicknames (#:tokens #:lox/tokens)
                    (#:ast #:lox/ast)
                    (#:errors #:lox/errors))
  (:export
   #:parse-expression
   #:*tokens*
   #:peek))
(in-package #:lox/parser)

(defparameter *tokens* nil)
(defparameter *current* 0 "The current token index.")

(defun match (&rest types)
  (loop :for type :in types
        :if (check *tokens* type)
          :do (advance *current*)
              (return t)))

(defun consume (tokens type message)
  (if (check tokens type)
      (advance *current*)
      (lox-parse-error (peek tokens) message)))

(defun lox-parse-error (token message)
  (if (eql (tokens:token-type token) :eof)
      (errors:report (tokens:token-line token) " at the end" message)
      (errors:report (tokens:token-line token) (format nil " at ~a" (tokens:token-lexeme token)) message)))

(defun synchronize (tokens)
  (loop
    :initially (advance *current*)
    :while (not (eof-p tokens))
    :if (eql (tokens:token-type (previous tokens)) :semicolon)
      :do (return t)
    :end
    :do (case (tokens:token-type (peek tokens))
          (:class (return t))
          (:fun (return t))
          (:var (return t))
          (:for (return t))
          (:if (return t))
          (:while (return t))
          (:print (return t))
          (:return (return t)))
    :do (advance tokens)))


(defun check (tokens type)
  (when (eof-p *tokens*)
    (return-from check nil))
  (eql (tokens:token-type (peek tokens)) type))

(defun peek (tokens)
  (nth *current* tokens))

(defun previous (tokens)
  (nth (1- *current*) tokens))

(defun eof-p (tokens)
  (eql (tokens:token-type (peek tokens)) :eof))

(defun advance (index)
  (setf *current* (1+ index)))

(defun expression (tokens)
  (equality tokens))

(defun equality (tokens)
  (let ((expression (comparison tokens)))
    (when (match :bang-equal :equal-equal)
      (let ((operator (previous tokens))
            (right (comparison tokens)))
        (setf expression (ast:make-binary :left expression :operator operator :right right))))
    expression))

(defun comparison (tokens) 
  (let ((expression (term tokens)))
    (when (match :greater :greater-equal :less :less-equal)
      (let ((operator (previous tokens))
            (right (term tokens)))
        (setf expression (ast:make-binary :left expression :operator operator :right right))))
    expression))

(defun term (tokens)
  (let ((expression (factor tokens)))
    (when (match :minus :plus)
      (let ((operator (previous tokens))
            (right (factor tokens)))
        (setf expression (ast:make-binary :left expression :operator operator :right right))))
    expression))

(defun factor (tokens)
  (let ((expression (unary tokens)))
    (when (match :slash :star)
      (let ((operator (previous tokens))
            (right (unary tokens)))
        (setf expression (ast:make-binary :left expression :operator operator :right right))))
    expression))

(defun unary (tokens)
  (if (match :bang :minus)
      (let ((operator (previous tokens))
            (right (unary tokens)))
        (ast:make-unary :operator operator :right right))
      (primary tokens)))

(defun primary (tokens)
  (cond ((match :false) (ast:make-literal :value "false"))
        ((match :true) (ast:make-literal :value "true"))
        ((match :nil) (ast:make-literal :value "nil"))
        ((match :number :string)
         (tokens:token-literal (previous tokens)))
        ((match :left-paren)
         (let ((expression (expression tokens)))
           (consume tokens :right-paren "Expect ')' after expression.")
           (ast:make-grouping :expression expression)))
        (t (lox-parse-error (peek tokens) "Expect expression."))))


(define-condition lox-parse-error ()
  ((line :initarg :line
         :reader lox-parse-error-line)
   (token :initarg :token
          :reader lox-parse-error-token))
  (:report (lambda (c stream)
             (format stream "Parse error on line ~d. Token: ~a"
                     (lox-parse-error-line c)
                     (lox-parse-error-token c)))))

(defun parse-expression (tokens)
  (let ((*current* 0))
    (handler-bind
        ((lox-parse-error
           (lambda (c)
             (format t "Error on line ~a." (lox-parse-error-line c)))))
      (expression tokens))))
