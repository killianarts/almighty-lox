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
   (line    :initarg :line      :accessor scanner-line :initform 0)))

(defun scan-tokens (characters scanner)
  (with-input-from-string (stream characters)
    (loop :for character := (read-char stream nil nil)
          :while character
          :for (type lexeme literal line) := (scan-token stream character scanner)
          :if (and type (not (eql :error type)))
            :collect (tokens:make-token type lexeme literal line) :into tokens
          :end
          :finally
             (setf (scanner-tokens scanner)
                   (append tokens (tokens:eof)))
             (return (scanner-tokens scanner)))))


(defun match-next (stream expected)
  (let ((next (peek-char nil stream nil nil)))
    (when (and next (char= next expected))
      (read-char stream)
      t)))


(defun scan-token (stream character scanner)
  (case character
    (#\LEFT_PARENTHESIS (list :left-paren character nil (scanner-line scanner)))
    (#\RIGHT_PARENTHESIS (list :right-paren character nil (scanner-line scanner)))
    (#\LEFT_CURLY_BRACKET (list :left-brace character nil (scanner-line scanner)))
    (#\RIGHT_CURLY_BRACKET (list :right-brace character nil (scanner-line scanner)))
    (#\COMMA (list :comma character nil (scanner-line scanner)))
    (#\PERIOD (list :dot character nil (scanner-line scanner)))
    (#\HYPHEN-MINUS (list :minus character nil (scanner-line scanner)))
    (#\PLUS_SIGN (list :plus character nil (scanner-line scanner)))
    (#\SEMICOLON (list :semicolon character nil (scanner-line scanner)))
    (#\ASTERISK (list :star character nil (scanner-line scanner)))
    (#\EXCLAMATION_MARK (if (match-next stream #\EQUALS_SIGN)
                            (list :bang-equal character nil (scanner-line scanner))
                            (list :bang character nil (scanner-line scanner))))
    (#\EQUALS_SIGN (if (match-next stream #\EQUALS_SIGN)
                       (list :equal-equal character nil (scanner-line scanner))
                       (list :equal character nil (scanner-line scanner))))
    (#\GREATER-THAN_SIGN (if (match-next stream #\EQUALS_SIGN)
                             (list :greater-equal character nil (scanner-line scanner))
                             (list :greater character nil (scanner-line scanner))))
    (#\LESS-THAN_SIGN (if (match-next stream #\EQUALS_SIGN)
                          (list :less-equal character nil (scanner-line scanner))
                          (list :less character nil (scanner-line scanner))))
    (#\SLASH (slash-or-comment stream))
    (#\QUOTATION_MARK (consume-string stream scanner))
    (#\NEWLINE
     (incf (scanner-line scanner))
     nil)
    (#\SPACE nil)
    (otherwise
     (cond ((digit-char-p character)
            (consume-number stream scanner))
           ((alpha-or-underscore-p character)
            (consume-identifier stream scanner))
           (t
            (list :error (errors:lox-error "" (format nil "~a is not a valid token." character))))))))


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

(defun consume-string (stream scanner)
  ;; We need to go back and get the position of the first quote.
  (let ((string-start (file-position stream))
        (empty-string (match-next stream #\QUOTATION_MARK)))
    (cond (empty-string
           (list :string ""))
          ((null (peek-char #\QUOTATION_MARK stream nil nil))
           (list :error
                 (errors:lox-error "" "EOF!")))
          (t
           (loop
             :for c := (read-char stream nil :eof)
             :while c
             :if (char= c #\QUOTATION_MARK)
               :do (let ((string-end (1- (file-position stream))))
                     (return-from consume-string (list :string
                                                       nil
                                                       (subseq (scanner-source scanner)
                                                               string-start
                                                               string-end)
                                                       (scanner-line scanner))))
             :end
             :if (char= c #\Newline)
               :do (incf (scanner-line scanner))
             :end)))))

(defun consume-number (stream scanner)
  (loop
    :with number-start := (1- (file-position stream))
    :for n := (read-char stream nil nil)
    :if (or (null n) (and (not (char= n #\PERIOD)) (not (digit-char-p n))))
      :do
         (let* ((number-end (file-position stream))
                (n-as-string (subseq (scanner-source scanner) number-start number-end)))
           (return (list :number nil
                         (if (find #\. n-as-string)
                             (read-from-string n-as-string)
                             (parse-integer n-as-string))
                         (scanner-line scanner))))))

(defun alpha-or-underscore-p (character)
  (or (alpha-char-p character) (eql character #\LOW_LINE)))

(defun consume-identifier (stream scanner)
  (let ((token-start (1- (file-position stream)))
        (next (peek-char nil stream nil nil)))
    ;; If an identifier is one-character long, this `if' will catch the space
    ;; after it before read-char consumes the space.
    (if (and next (alphanumericp next))
        (loop :for c := (read-char stream nil nil)
              :while c
              :if (let ((next (peek-char nil stream nil nil)))
                    (or (not next) (not (alphanumericp (peek-char nil stream nil nil))))) 
                :do (let* ((token-end (file-position stream))
                           (token (subseq (scanner-source scanner) token-start token-end))
                           (lox-keyword (get-lox-keyword token)))
                      (if lox-keyword
                          (return (list lox-keyword token nil))
                          (return (list :identifier token nil)))))
        (list :identifier (subseq (scanner-source scanner) token-start (1+ token-start)) nil (scanner-line scanner)))))

(defparameter *lox-keywords* '(("and"    :and)
                               ("class"  :class)
                               ("else"   :else)
                               ("false"  :false)
                               ("for"    :for)
                               ("fun"    :fun)
                               ("if"     :if)
                               ("nil"    :nil)
                               ("or"     :or)
                               ("print"  :print)
                               ("return" :return)
                               ("super"  :super)
                               ("this"   :this)
                               ("true"   :true)
                               ("var"    :var)
                               ("while"  :while)))

(defparameter *lox-keyword-map* (let ((hash (make-hash-table :test #'equalp)))
                                  (loop :for (key value) :in *lox-keywords*
                                        :do (setf (gethash key hash) value)
                                        :finally (return hash))))

(defun get-lox-keyword (key)
  (gethash key *lox-keyword-map*))
