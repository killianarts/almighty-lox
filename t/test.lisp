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


(let* ((n #\5)
       (parsed (or (digit-char-p n) (null n))))
  (if (or (null n) (and (not (char= n #\PERIOD)) (not (digit-char-p n))))
      'hello
      'goodbye))

(parse-integer "12345.06" :junk-allowed t)
#+nil
(let ((str "Dude."))
  (with-input-from-string (s str)
    (read-char s)
    (read-char s)
    (read-char s)
    (read-char s)
    (read-char s)
    (null (read-char s nil nil))))

