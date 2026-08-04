(defpackage #:lox/main
  (:use #:cl)
  (:local-nicknames (#:scanner #:lox/scanner)
                    (#:errors #:lox/errors)
                    (#:tokens #:lox/tokens)
                    (#:parser #:lox/parser)
                    (#:ast #:lox/ast))
  (:export
   #:main))
(in-package #:lox/main)

(defun main ()
  (let ((args (uiop:command-line-arguments)))
    (cond ((> (length args) 1)
           (format t "Usage: clox [script]~%"))
          ((= (length args) 1)
           (run-file (first args)))
          (t (run-prompt)))))

(defun run-file (path)
  "Run file input."
  (with-open-file (s path :direction :input :if-does-not-exist :create)
    (run s)
    (when errors:*had-error*
      (return-from run-file))))

(defun run-prompt ()
  "Run REPL input."
  (let ((input (read-line)))
    (format t "~a~%" input)
    (run input)))

(defun run (source)
  "Interpret either a file or REPL input."
  (let* ((scanner (make-instance 'scanner:scanner :source source))
         (parser:*tokens* (scanner:scan-tokens source scanner))
         (expression (parser:parse-expression parser:*tokens*)))
    (when errors:*had-error*
      (return-from run))
    (ast:print-expression expression)))
