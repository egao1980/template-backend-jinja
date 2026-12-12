(defsystem "template-backend-jinja"
  :version "0.4.0"
  :description "Jinja front end for template-protocol: Jinja 3.1 source to the template IR, Hugging Face chat-template preset (T1)"
  :author "Nikolai Matiushev"
  :license "MIT"
  ;; template-protocol: the IR, registries, conditions and emitters.
  ;; json-protocol: the context data model; tojson through ENCODE :style :python.
  :depends-on ((:version "template-protocol" "0.6.0")
               (:version "json-protocol" "0.3.0"))
  :pathname "src"
  :serial t
  :components ((:file "package")
               (:file "syntax")
               (:file "python")
               (:file "values")
               (:file "lexer")
               (:file "parser")
               (:file "runtime")
               (:file "registry")
               (:file "environment"))
  :in-order-to ((test-op (test-op "template-backend-jinja/tests"))))

(defsystem "template-backend-jinja/tests"
  :description "Sealed T1 contract: parser tables, syntax errors, Jinja 3.1 conformance corpus, Hugging Face chat-template corpus"
  :depends-on ("template-backend-jinja" (:version "rove" "0.11.1"))
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "support")
               (:file "registration-test")
               (:file "parser-test")
               (:file "error-test")
               (:file "value-test")
               (:file "corpus-test")
               (:file "import-test")
               (:file "chat-test")
               (:file "limits-test"))
  :perform (test-op (o c)
                    (unless (symbol-call :rove :run c)
                      (error "tests failed for ~A" (component-name c)))))
