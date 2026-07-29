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
          :for (type value) := (scan-token stream character scanner)
          :if (and type (not (eql :error type)))
            :collect (tokens:make-token type value nil nil) :into tokens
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


(defun scan-token (stream character scanner)
  (case character
    (#\LEFT_PARENTHESIS (list :left-paren character))
    (#\RIGHT_PARENTHESIS (list :right-paren character))
    (#\LEFT_CURLY_BRACKET (list :left-brace character))
    (#\RIGHT_CURLY_BRACKET (list :right-brace character))
    (#\COMMA (list :comma character))
    (#\PERIOD (list :dot character))
    (#\HYPHEN-MINUS (list :minus character))
    (#\PLUS_SIGN (list :plus character))
    (#\SEMICOLON (list :semicolon character))
    (#\ASTERISK (list :star character))
    (#\EXCLAMATION_MARK (if (match-next stream #\EQUALS_SIGN)
                            (list :bang-equal character)
                            (list :bang character)))
    (#\EQUALS_SIGN (if (match-next stream #\EQUALS_SIGN)
                       (list :equal-equal character)
                       (list :equal character)))
    (#\GREATER-THAN_SIGN (if (match-next stream #\EQUALS_SIGN)
                             (list :greater-equal character)
                             (list :greater character)))
    (#\LESS-THAN_SIGN (if (match-next stream #\EQUALS_SIGN)
                          (list :less-equal character)
                          (list :less character)))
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
                     (return-from consume-string (list :string (subseq (scanner-source scanner)
                                                                       string-start
                                                                       string-end))))
             :end
             :if (char= c #\Newline)
               :do (incf (scanner-line scanner))
             :end)))))

(defun consume-number (stream scanner)
  (let ((number-start (1- (file-position stream))))
    (loop :for n := (read-char stream nil nil)
          :if (or (null n) (and (not (char= n #\PERIOD)) (not (digit-char-p n))))
            :do
               (let* ((number-end (file-position stream))
                      (n-as-string (subseq (scanner-source scanner) number-start number-end)))
                 (return-from consume-number (list :number
                                                   (if (find #\. n-as-string)
                                                       (read-from-string n-as-string)
                                                       (parse-integer n-as-string))))))))

(defun alpha-or-underscore-p (character)
  (or (alpha-char-p character) (eql character #\LOW_LINE)))

(defun consume-identifier (stream scanner)
  (let ((token-start (1- (file-position stream))))
    (loop :for c := (read-char stream nil nil)
          :while c
          :if (let ((next (peek-char nil stream nil nil)))
                (or (not next) (not (alphanumericp (peek-char nil stream nil nil))))) 
            :do (let* ((token-end (file-position stream))
                       (token (subseq (scanner-source scanner) token-start token-end))
                       (lox-keyword (get-lox-keyword token)))
                  (if lox-keyword
                      (return-from consume-identifier (list lox-keyword token))
                      (return-from consume-identifier (list :identifier token)))))))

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
                                  (loop :for (key value) :in *lox-keywords* :by #'cddr
                                        :do (setf (gethash key hash) value)
                                        :finally (return hash))))
(loop :for (key value) :in *lox-keywords* :by #'cddr
      :do (setf (gethash key hash) value)
      :finally (return hash))

(defun get-lox-keyword (key)
  (gethash key *lox-keyword-map*))

(get-lox-keyword "super")
