(defpackage #:lox/tokens
  (:use #:cl)
  (:local-nicknames (#:errors #:lox/errors))
  (:export
   #:token
   #:token-type
   #:token-lexeme
   #:token-literal
   #:token-line
   #:make-token
   #:eof))

(in-package #:lox/tokens)

(defvar *single-character-tokens*
  (list :left-paren :right-paren :left-brace :right-brace
        :comma :dot :minus :plus :semicolon :slash :star))

(defvar *one-or-two-character-tokens*
  (list :bang :bang-equal :equal :equal-equal :greater
              :greater-equal :less :less-equal))

(defvar *literals*
  (list :identifier :string :number))

(defvar *keywords*
  (list :and :class :else :false :fun :for :if :nil :or :print
        :return :super :this :true :var :while))

(defvar *token-types* (append *single-character-tokens*
                              *one-or-two-character-tokens*
                              *literals*
                              *keywords*
                              '(:eof)))

(defclass token ()
  ((type :initarg :type :type symbol :accessor token-type)
   (lexeme :initarg :lexeme :type string :accessor token-lexeme)
   (literal :initarg :literal :type literal :accessor token-literal)
   (line :initarg :line :type integer :accessor token-line)))

(defmethod print-object ((this token) stream)
  "Take a token's `type', `lexeme', and `literal' parts are make a string."
  (print-unreadable-object (this stream :type t :identity t)
    (format stream "~s ~s ~s" (token-type this) (token-literal this) (token-lexeme this))))

(defmethod initialize-instance :after ((this token) &key type lexeme literal line)
  (unless (member type *token-types*)
    (errors:lox-error "" (format nil "~a is not a valid token." type))))

(defun make-token (type lexeme literal line)
  (make-instance 'token :type type :lexeme lexeme :literal literal :line line))

(defun eof (&optional (line 1))
  (list (make-token :eof "" nil line)))



(let ((test-string "This, is== !=A-test*string!"))
  (with-input-from-string (s test-string)
    (loop :for c := (read-char s nil nil)
          :while c
          :do (print c))))
