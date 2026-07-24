(defpackage #:lox
  (:use #:cl)
  (:import-from #:lox/main
                #:main)
  (:import-from #:lox/tokens
                #:token
                #:token-type
                #:token-lexeme
                #:token-literal
                #:token-line
                #:make-token
                #:eof)
  (:import-from #:lox/scanner
                #:scanner
                #:scanner-source
                #:scanner-tokens
                #:scanner-start
                #:scanner-current
                #:scanner-line
                #:scan-tokens)
  (:import-from #:lox/errors
                #:lox-error
                #:report
                #:*lox-errors*
                #:*had-error*)
  (:export
   ;; Main
   #:main
   ;; Tokens
   #:token
   #:token-type
   #:token-lexeme
   #:token-literal
   #:token-line
   #:make-token
   #:eof
   ;; Scanner
   #:scanner
   #:scanner-source
   #:scanner-tokens
   #:scanner-start
   #:scanner-current
   #:scanner-line
   #:scan-tokens
   ;; Errors
   #:lox-error
   #:report
   #:*lox-errors*
   #:*had-error*))

(in-package #:lox)
