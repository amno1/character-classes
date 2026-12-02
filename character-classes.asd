;;;; character-classes.asd -- ASDF system definition for CHARACTER-CLASSES

(asdf:defsystem #:character-classes/package
  :description "Package definition for character-classes."
  :author "Arthur"
  :license "MIT"
  :version "1.0.0"
  :depends-on ()
  :pathname "src/"
  :components ((:file "package")))

(asdf:defsystem #:character-classes
  :description "POSIX and Unicode character classification predicates for Common Lisp."
  :author "Arthur"
  :license "MIT"
  :version "1.0.0"
  :depends-on (#:character-classes/package)
  :pathname "src/"
  :serial t
  :components ((:file "generated-tables")
               (:file "character-classes"))
  :in-order-to ((asdf:test-op (asdf:test-op #:character-classes/tests))))

(asdf:defsystem #:character-classes/tests
  :description "Regression tests for character-classes using SB-RT."
  :depends-on (#:character-classes
               #+sbcl #:sb-rt
               #-sbcl #:rt)
  :pathname "test/"
  :serial t
  :components ((:file "tests"))
  :perform (asdf:test-op (o c)
             (uiop:symbol-call '#:character-classes-tests '#:run-tests)))

(asdf:defsystem #:character-classes/generator
  :description "Offline Unicode table generator for character-classes (SBCL)."
  :depends-on (#:character-classes/package)
  :pathname "tools/"
  :serial t
  :components ((:file "generator")))
