(defpackage #:lox
  (:use #:cl)
  (:local-nicknames (#:scanner #:lox/scanner))
  (:export
   #:main))
(in-package #:lox)

(defun main ()
  (let ((args (uiop:command-line-arguments)))
    (cond ((> (length args) 1)
           (format t "Usage: clox [script]~%"))
          ((= (length args) 1)
           (run-file (first args)))
          (t (run-prompt)))))

(defun run-file (path)
  "Run file input."
  (handle-case
   (with-open-file (s path :direction :input :if-does-not-exist :create)
     (run s))
   (when *had-error*
     (return-from run-file))))

(defun run-prompt ()
  "Run REPL input."
  (let ((input (read-line)))
    (format t "~a~%" input)
    (run input)))

(defun run (source)
  "Interpret either a file or REPL input."
  (let* ((scanner (make-instance 'scanner:scanner))
         (tokens (scanner:scan-tokens source scanner)))
    (format t "~{~a~%~}" tokens)))
