(defpackage #:lox/scanner
  (:use #:cl)
  (:local-nicknames (#:tokens #:lox/tokens)
                    (#:errors #:lox/errors))
  (:export
   #:scanner
   #:scanner-source
   #:scanner-tokens
   #:scanner-start
   #:scanner-current
   #:scanner-line
   #:scan-tokens))

(in-package #:lox/scanner)

(defclass scanner ()
  ((source  :initarg :source    :accessor scanner-source)
   (tokens  :initarg :tokens    :accessor scanner-tokens :initform '())
   (start   :initarg :start     :accessor scanner-start)
   (current :initarg :current   :accessor scanner-current)
   (line    :initarg :line      :accessor scanner-line)))

(defun scan-tokens (characters scanner)
  (with-input-from-string (stream characters)
    (loop :for character := (read-char stream nil nil)
          :while character
          :for type := (scan-token stream character)
          :if (and type (not (eql :error type)))
            :collect (tokens:make-token type character nil nil) :into tokens
          :end
          :finally
             (setf (scanner-tokens scanner)
                   (append tokens (tokens:eof)))
             (return tokens))))


(defun match-next (stream expected)
  (let ((next (peek-char nil stream nil nil)))
    (when (and next (char= next expected))
      (read-char stream)
      t)))


(defun scan-token (stream character)
  (case character
    (#\LEFT_PARENTHESIS :left-paren)
    (#\RIGHT_PARENTHESIS :right-paren)
    (#\LEFT_CURLY_BRACKET :left-brace)
    (#\RIGHT_CURLY_BRACKET :right-brace)
    (#\COMMA :comma)
    (#\PERIOD :dot)
    (#\HYPHEN-MINUS :minus)
    (#\PLUS_SIGN :plus)
    (#\SEMICOLON :semicolon)
    (#\ASTERISK :star)
    (#\EXCLAMATION_MARK (if (match-next stream #\EQUALS_SIGN)
                            :bang-equal
                            :bang))
    (#\EQUALS_SIGN (if (match-next stream #\EQUALS_SIGN)
                       :equal-equal
                       :equal))
    (#\GREATER-THAN_SIGN (if (match-next stream #\EQUALS_SIGN)
                             :greater-equal
                             :greater))
    (#\LESS-THAN_SIGN (if (match-next stream #\EQUALS_SIGN)
                          :less-equal
                          :less))
    (#\SLASH (slash-or-comment stream))
    (#\DOUBLE-QUOTE_MARK)
    (#\NEWLINE
     (incf (scanner-line scanner))
     nil)
    (#\SPACE nil)
    (otherwise
     (errors:lox-error "" (format nil "~a is not a valid token." character))
     :error)))


(defun slash-or-comment (stream)
  "Peek at the next character in the stream. If it's a slash, consume the rest of
the characters until the newline and return nil. Otherwise, return `:slash'."
  (loop
    :named outer
    :for c := (match-next stream #\SLASH)
    :while c
    :if c
      :do (loop :for c := (read-char stream nil nil)
                :while c
                :if (char= c #\Newline)
                  :do (return-from outer))
    :else
      :return :slash))

#+nil
(defparameter *test-string* "(Here {are}) SOME *** really, neat-o tokens. Bang! Bang!=Bang!=
// This is a comment.
This, is. on*a**new line.")

#+nil
(let ((scanner (make-instance 'scanner)))
  (scan-tokens *test-string* scanner)
  (scanner-tokens scanner))

