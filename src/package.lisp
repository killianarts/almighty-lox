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
  (:import-from #:lox/ast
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
                #:parenthesize)
  (:import-from #:lox/parser
                #:parse-expression
                #:*tokens*
                #:peek)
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
   #:*had-error*
   ;; AST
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
   #:parenthesize
   ;;Parser
   #:parse-expression
   #:*tokens*
   #:peek
   ))

(in-package #:lox)
