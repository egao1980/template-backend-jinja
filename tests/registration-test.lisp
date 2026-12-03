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
      (ok (null (j:jinja-syntax-generation-tag s)))))
  (testing ":hf-chat is transformers' environment"
    (let ((s (tp:find-syntax :hf-chat)))
      (ok (typep s 'j:hf-chat-syntax))
      (ok (typep s 'j:jinja-syntax))
      (ok (eq (j:jinja-syntax-keyword s) :hf-chat))
      (ok (j:jinja-syntax-trim-blocks s))
      (ok (j:jinja-syntax-lstrip-blocks s))
      (ok (null (j:jinja-syntax-keep-trailing-newline s)))
      (ok (j:jinja-syntax-generation-tag s)))))

(deftest ir-header
  (testing "the header names the syntax"
    (ok (equal (parse "x") '(:template (:syntax :jinja) (:text "x"))))
    (ok (equal (parse "x" :hf-chat) '(:template (:syntax :hf-chat) (:text "x"))))
    (ok (equal (parse "x" (make-instance 'j:jinja-syntax :trim-blocks t))
               '(:template (:syntax :jinja) (:text "x"))))))

(deftest ir-validates
  (testing "parsed IR passes the :untrusted profile"
    (dolist (src '("{{ messages | length }}"
                   "{% for m in messages %}{{ m.content.strip() | tojson }}{% endfor %}"
                   "{% set ns = namespace(n=0) %}{% set ns.n = ns.n + 1 %}{{ ns.n }}"
                   "{% macro f(x) %}{{ x }}{% endmacro %}{{ f(1) | trim }}"
                   "{{ raise_exception('no') if false }}{{ strftime_now('%Y') }}"))
      (let ((ir (tp:parse-template :hf-chat src)))
        (ok (equal (tp:validate-template ir :profile :untrusted) ir) src)))))

(deftest compile-template-with-jinja
  (testing "compile-template :syntax :jinja renders"
    (ok (equal (tp:render-template
                (tp:compile-template "Hi {{ name }}!" :syntax :jinja
                                                      :env (j:make-jinja-environment))
                (ctx "name" "Ann"))
               "Hi Ann!")))
  (testing "render-string with :hf-chat"
    (ok (equal (tp:render-string :hf-chat "{% if true %}\n  ok\n{% endif %}\n" nil
                                 :env (j:make-hf-chat-environment))
               "  ok\n")))
  (testing "an environment's syntax is used for string sources"
    (ok (equal (tp:render-template
                (tp:compile-template "{{ 1 + 1 }}" :env (j:make-jinja-environment))
                nil)
               "2"))))

(deftest environments
  (let ((e (j:make-jinja-environment)) (h (j:make-hf-chat-environment))
        (o (j:make-hf-chat-environment :undefined :strict :profile :trusted)))
    (ok (eq (tp:environment-profile e) :untrusted))
    (ok (eq (tp:environment-undefined e) :lenient))
    (ok (eq (tp:environment-profile h) :untrusted))
    (ok (eq (tp:environment-undefined h) :lenient))
    (ok (equal (tp:render-template (tp:compile-template "{{ 'x' }}" :env h) nil) "x"))
    (ok (eq (tp:environment-undefined o) :strict))
    (ok (eq (tp:environment-profile o) :trusted))))

(defparameter +filters+
  '("abs" "capitalize" "count" "d" "default" "dictsort" "first" "float" "indent"
    "int" "items" "join" "last" "length" "list" "lower" "map" "max" "min" "reject"
    "rejectattr" "replace" "reverse" "round" "safe" "select" "selectattr" "sort"
    "string" "sum" "title" "tojson" "trim" "unique" "upper" "wordcount"))

(defparameter +tests+
  '("boolean" "defined" "divisibleby" "eq" "equalto" "==" "even" "false" "float"
    "ge" ">=" "gt" ">" "greaterthan" "in" "integer" "iterable" "le" "<=" "lessthan"
    "lower" "lt" "<" "mapping" "ne" "!=" "none" "number" "odd" "sameas" "sequence"
    "string" "true" "undefined" "upper"))

(defparameter +string-methods+
  '("strip" "lstrip" "rstrip" "startswith" "endswith" "split" "rsplit" "splitlines"
    "lower" "upper" "title" "capitalize" "replace" "find" "count" "join"))

(defparameter +globals+
  '("namespace" "dict" "range" "raise_exception" "strftime_now"
    "jinja:buffer" "jinja:undefined"))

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
    (testing "the parser's own methods"
      (ok (safe (lambda (n) (tp:find-template-method (make-instance 'j:jinja-namespace) n))
                "jinja:set"))
      (ok (safe (lambda (n) (tp:find-template-method (make-instance 'j:jinja-buffer) n))
                "jinja:write"))
      (ok (safe (lambda (n) (tp:find-template-method (make-instance 'j:jinja-buffer) n))
                "jinja:string")))
    (testing "keyword arguments exist as keywords"
      (dolist (k '("ensure_ascii" "indent" "separators" "sort_keys" "attribute"
                   "reverse" "case_sensitive" "first" "width" "blank" "boolean"
                   "default" "start" "method" "precision" "maxsplit"))
        (ok (find-symbol (string-upcase k) :keyword) k)))))
