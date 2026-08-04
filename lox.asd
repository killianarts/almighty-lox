(defsystem "lox"
  :author "Micah Killian <micah@killianarts.online>"
  :maintainer "Micah Killian <micah@killianarts.online>"
  :description "An implementation of the Lox language interpreter from Crafting Interpreters"
  :license "MIT"
  :version "0.1"
  :build-operation "program-op"
  :build-pathname "lox"
  :entry-point "lox:main"
  :components ((:module "src"
                :serial t
                :components
                ((:file "errors")
                 (:file "tokens")
                 (:file "scanner")
                 (:file "ast")
                 (:file "parser")
                 (:file "main")
                 (:file "package")))))

(defsystem "lox/test"
  :depends-on ("lox")
  :components ((:module "t"
                :components ((:file "test")))))
