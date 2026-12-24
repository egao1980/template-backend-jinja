(defsystem "template-backend-jinja"
  :version "0.12.0"
  :description "Jinja front end for template-protocol: Jinja 3.1 source to the template IR, jinja2.ext.i18n on i18n-protocol catalogs, Hugging Face chat-template preset (T1)"
  :author "Nikolai Matiushev"
  :license "MIT"
  ;; template-protocol: the IR, registries, conditions and emitters.
  ;; json-protocol: the context data model; tojson through ENCODE :style :python.
  ;; i18n-protocol: message catalogs for jinja2.ext.i18n (MAKE-JINJA-ENVIRONMENT :I18N T).
  :depends-on ((:version "template-protocol" "0.13.0")
               (:version "json-protocol" "0.3.0")
               (:version "i18n-protocol" "0.2.0"))
  :pathname "src"
  :serial t
  :components ((:file "package")
               (:file "syntax")
               (:file "python")
               (:file "values")
               (:file "lexer")
               (:file "parser")
               (:file "runtime")
               (:file "operators")
               (:file "i18n")
               (:file "registry")
               (:file "environment"))
  :in-order-to ((test-op (test-op "template-backend-jinja/tests"))))

(defsystem "template-backend-jinja/tests"
  :description "Sealed T1 contract: parser tables, syntax errors, Jinja 3.1 conformance corpus, Hugging Face chat-template corpus, jinja2.ext.i18n corpus"
  :depends-on ("template-backend-jinja" (:version "rove" "0.15.1")
               (:version "rove-fixtures" "0.1.2")
               (:version "i18n-protocol" "0.2.0"))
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
               (:file "limits-test")
               (:file "i18n-test")
               (:file "review-test")
               (:file "followup-test")
               ;; 0.12.0: Python operator rules (#35)
               (:file "operators-test"))
  :perform (test-op (o c)
                    (unless (symbol-call :rove :run c)
                      (error "tests failed for ~A" (component-name c)))))
