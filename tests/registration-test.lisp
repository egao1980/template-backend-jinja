(in-package #:template-backend-jinja/tests)

;;; Registration: syntaxes, options, environments, registry entries.

(deftest syntaxes-registered
  (testing ":jinja is a jinja-syntax with Jinja's defaults"
    (let ((s (tp:find-syntax :jinja)))
      (ok (typep s 'j:jinja-syntax))
      (ok (typep s 'tp:template-syntax))
      (ok (eq (j:jinja-syntax-keyword s) :jinja))
      (ok (null (j:jinja-syntax-trim-blocks s)))
      (ok (null (j:jinja-syntax-lstrip-blocks s)))
      (ok (null (j:jinja-syntax-keep-trailing-newline s)))
      (ok (null (j:jinja-syntax-loop-controls s)))
      (ok (null (j:jinja-syntax-generation-tag s)))
      (ok (eq (j:jinja-syntax-runtime s) :jinja))))
  (testing ":hf-chat is transformers' environment"
    (let ((s (tp:find-syntax :hf-chat)))
      (ok (typep s 'j:hf-chat-syntax))
      (ok (typep s 'j:jinja-syntax))
      (ok (eq (j:jinja-syntax-keyword s) :hf-chat))
      (ok (j:jinja-syntax-trim-blocks s))
      (ok (j:jinja-syntax-lstrip-blocks s))
      (ok (null (j:jinja-syntax-keep-trailing-newline s)))
      (ok (j:jinja-syntax-loop-controls s))
      (ok (j:jinja-syntax-generation-tag s))
      (ok (eq (j:jinja-syntax-runtime s) :hf-chat)))))

(deftest ir-header
  (testing "the header names the syntax"
    (ok (equal (parse "x") '(:template (:syntax :jinja) (:text "x"))))
    (ok (equal (parse "x" :hf-chat) '(:template (:syntax :hf-chat) (:text "x"))))
    (ok (equal (parse "x" (make-instance 'j:jinja-syntax :trim-blocks t))
               '(:template (:syntax :jinja) (:text "x"))))))

(defparameter +validating-sources+
  '("{{ messages | length }}"
    "{% for m in messages %}{{ m.content.strip() | tojson }}{% endfor %}"
    "{% set ns = namespace(n=0) %}{% set ns.n = ns.n + 1 %}{{ ns.n }}"
    "{% macro f(x) %}{{ x }}{% endmacro %}{{ f(1) | trim }}{% set y = f(2) %}"
    "{% set x | upper %}a{{ b }}{% endset %}{{ x }}"
    "{% macro w() %}{{ caller(1) }}{% endmacro %}{% call(n) w() %}{{ n }}{% endcall %}"
    "{% for n in tree recursive %}{{ n.v }}{{ loop(n.c) if n.c }}{{ loop.depth }}{% endfor %}")
  "Sources whose IR every runtime's validator accepts.")

(deftest ir-validates
  (testing "parsed IR passes the :untrusted profile"
    (dolist (syntax '(:jinja :hf-chat))
      (dolist (src (append +validating-sources+
                           (and (eq syntax :hf-chat)
                                '("{{ raise_exception('no') if false }}{{ strftime_now('%Y') }}"
                                  "{% for x in xs %}{% if x %}{% break %}{% endif %}{% endfor %}"
                                  "{% generation %}{% set y = 1 %}{{ y }}{% endgeneration %}"))))
        (let ((ir (tp:parse-template syntax src))
              (env (if (eq syntax :hf-chat) (j:make-hf-chat-environment) (j:make-jinja-environment))))
          (ok (equal (tp:validate-template ir :profile :untrusted :environment env) ir)
              (format nil "~(~A~): ~A" syntax src)))))))

(deftest runtimes-are-separate
  (testing "transformers' globals are not Jinja's"
    (dolist (src '("{{ raise_exception('no') }}" "{{ strftime_now('%Y') }}"))
      (ok (signals (tp:validate-template (tp:parse-template :jinja src) :profile :untrusted
                                         :environment (j:make-jinja-environment))
                   'tp:template-forbidden-error)
          src)
      (ok (signals (tp:compile-template src :env (j:make-jinja-environment))
                   'tp:template-forbidden-error)
          src)))
  (testing "both runtimes write Jinja's plain names"
    (dolist (syntax '(:jinja :hf-chat))
      (ok (equal (body "{{ x | tojson }}" syntax) `((:value ,(s `(:filter "tojson" ,(v "x")))))))
      (ok (equal (body "{% set ns = namespace() %}" syntax)
                 '((:set "ns" (:global "namespace")))))
      (ok (equal (body "{{ dict(a=1) }}" syntax)
                 `((:value ,(s '(:global "dict" (:dict ("a" 1))))))))
      (ok (equal (body "{{ strftime_now('%Y') }}" syntax)
                 `((:value ,(s '(:global "strftime_now" "%Y")))))))
    (ok (equal (body "{{ raise_exception('no') }}" :hf-chat) '((:raise "no"))))
    (ok (equal (body "{{ raise_exception('no') }}")
               `((:value ,(s '(:global "raise_exception" "no")))))))
  (testing "each environment resolves the names to its own runtime"
    (let ((je (j:make-jinja-environment)) (he (j:make-hf-chat-environment)))
      (flet ((entry (finder name env) (nth-value 0 (funcall finder name env))))
        (ok (functionp (entry #'tp:find-template-filter "tojson" je)))
        (ok (functionp (entry #'tp:find-template-filter "tojson" he)))
        (ok (not (eq (entry #'tp:find-template-filter "tojson" je)
                     (entry #'tp:find-template-filter "tojson" he)))
            "two tojsons")
        (ok (eq (entry #'tp:find-template-filter "tojson" je)
                (entry #'tp:find-template-filter "tojson" nil))
            ":jinja's tojson is Jinja's (the global one)")
        (dolist (name '("namespace" "dict"))
          (ok (not (eq (entry #'tp:find-template-global name je)
                       (entry #'tp:find-template-global name he)))
              name))
        (ok (not (eq (entry #'tp:find-template-global "namespace" je)
                     (entry #'tp:find-template-global "namespace" nil)))
            ":jinja's namespace is not template-protocol's")
        (dolist (name '("raise_exception" "strftime_now"))
          (ok (functionp (entry #'tp:find-template-global name he)) name)
          (ok (null (entry #'tp:find-template-global name je)) name))))))

(deftest compile-template-with-jinja
  (testing "compile-template :syntax :jinja renders"
    (ok (equal (tp:render-template
                (tp:compile-template "Hi {{ name }}!" :syntax :jinja
                                                      :env (j:make-jinja-environment))
                (ctx "name" "Ann"))
               "Hi Ann!")))
  (testing "render-string with :hf-chat"
    (ok (equal (tp:render-string :hf-chat #.(c "{% if true %}\\n  ok\\n{% endif %}\\n") nil
                                 :env (j:make-hf-chat-environment))
               #.(c "  ok\\n"))))
  (testing "an environment's syntax is used for string sources"
    (ok (equal (tp:render-template
                (tp:compile-template "{{ 1 + 1 }}" :env (j:make-jinja-environment))
                nil)
               "2"))))

(deftest environments
  (let ((e (j:make-jinja-environment)) (h (j:make-hf-chat-environment))
        (o (j:make-hf-chat-environment :undefined :strict :profile :trusted)))
    (ok (eq (tp:environment-profile e) :untrusted))
    (ok (eq (tp:environment-undefined e) :shallow))
    (ok (eq (tp:environment-profile h) :untrusted))
    (ok (eq (tp:environment-undefined h) :shallow))
    (ok (equal (tp:render-template (tp:compile-template "{{ 'x' }}" :env h) nil) "x"))
    (ok (eq (tp:environment-undefined o) :strict))
    (ok (eq (tp:environment-profile o) :trusted))))

(defparameter +filters+
  '("abs" "capitalize" "count" "d" "default" "dictsort" "first" "float" "indent"
    "int" "items" "join" "last" "length" "list" "lower" "map" "max" "min" "reject"
    "rejectattr" "replace" "reverse" "round" "safe" "select" "selectattr" "sort"
    "string" "sum" "title" "tojson" "trim" "unique" "upper"
    "wordcount"))

(defparameter +tests+
  '("boolean" "defined" "divisibleby" "eq" "equalto" "==" "even" "false" "float"
    "ge" ">=" "gt" ">" "greaterthan" "in" "integer" "iterable" "le" "<=" "lessthan"
    "lower" "lt" "<" "mapping" "ne" "!=" "none" "number" "odd" "sameas" "sequence"
    "string" "true" "undefined" "upper"))

(defparameter +string-methods+
  '("strip" "lstrip" "rstrip" "startswith" "endswith" "split" "rsplit" "splitlines"
    "lower" "upper" "title" "capitalize" "replace" "find" "count" "join"))

(defparameter +globals+
  '("namespace" "dict" "range" "jinja:undefined")
  "The global registry: \"namespace\" is template-protocol's; the rest are
this system's.")

(defparameter +runtime-entries+
  '((:jinja (:global "namespace"))
    (:hf-chat (:filter "tojson") (:global "namespace") (:global "raise_exception")
              (:global "strftime_now") (:global "dict")))
  "Each runtime's own entries, in its environment's registry.")

(deftest registry-entries
  (flet ((safe (finder name)
           (multiple-value-bind (fn safe-p) (funcall finder name)
             (and (functionp fn) safe-p))))
    (testing "filters, safe"
      (dolist (n +filters+) (ok (safe #'tp:find-template-filter n) n)))
    (testing "tests, safe"
      (dolist (n +tests+) (ok (safe #'tp:find-template-test n) n)))
    (testing "globals, safe"
      (dolist (n +globals+) (ok (safe #'tp:find-template-global n) n)))
    (testing "string methods, safe"
      (dolist (n +string-methods+)
        (ok (safe (lambda (n) (tp:find-template-method "s" n)) n) n)))
    (testing "dict methods on hash tables and template-dicts"
      (dolist (n '("items" "keys" "values" "get"))
        (ok (safe (lambda (n) (tp:find-template-method (make-hash-table) n)) n) n)
        (ok (safe (lambda (n) (tp:find-template-method (tp:template-dict '(:a 1)) n)) n) n)))
    (testing "each runtime's own entries, safe, in its environment"
      (loop for (runtime . entries) in +runtime-entries+
            for env = (if (eq runtime :hf-chat)
                          (j:make-hf-chat-environment)
                          (j:make-jinja-environment))
            do (loop for (kind name) in entries
                     do (ok (safe (lambda (n)
                                    (funcall (ecase kind
                                               (:filter #'tp:find-template-filter)
                                               (:global #'tp:find-template-global))
                                             n env))
                                  name)
                            (format nil "~(~A~) ~(~A~) ~A" runtime kind name)))))
    (testing "the namespaces are template-protocol namespaces"
      (ok (typep (make-instance 'j:jinja-namespace) 'tp:template-namespace))
      (ok (typep (make-instance 'j:hf-chat-namespace) 'j:jinja-namespace)))
    (testing "transformers' globals are not in the global registry"
      (dolist (n '("raise_exception" "strftime_now"))
        (ok (null (tp:find-template-global n nil)) n)))
    (testing "no prefixed runtime names are left"
      (dolist (n '("hf-chat:tojson" "hf-chat:namespace" "hf-chat:raise_exception"
                   "hf-chat:strftime_now"))
        (ok (null (or (tp:find-template-filter n (j:make-hf-chat-environment))
                      (tp:find-template-global n (j:make-hf-chat-environment))))
            n)))
    (testing "keyword arguments exist as keywords"
      (dolist (k '("ensure_ascii" "indent" "separators" "sort_keys" "attribute"
                   "reverse" "case_sensitive" "first" "width" "blank" "boolean"
                   "default" "start" "method" "precision" "maxsplit"))
        (ok (find-symbol (string-upcase k) :keyword) k)))))
