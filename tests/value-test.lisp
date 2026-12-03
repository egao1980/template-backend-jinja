(in-package #:template-backend-jinja/tests)

;;; Python value rules (values.lisp), namespaces and the :hf-chat helpers.

(deftest jinja-string-rules
  (let ((d (ctx "a" 1 "b" "it's" "c" (vector :null))))
    (dolist (row `((:null "None") (t "True") (nil "False") (0 "0") (-12 "-12")
                   (1.0d0 "1.0") (0.1d0 "0.1") (1.5d0 "1.5") (1d20 "1e+20")
                   (1d16 "1e+16") (1d15 "1000000000000000.0") (1.5d-5 "1.5e-05")
                   (0.30000000000000004d0 "0.30000000000000004") ("str" "str")
                   (#(1 "a" :null t 1.5d0) "[1, 'a', None, True, 1.5]")
                   (#() "[]") (,d "{'a': 1, 'b': \"it's\", 'c': [None]}")
                   (#("a\"b" "a'b\"c" "\\") "['a\"b', 'a\\'b\"c', '\\\\']")
                   (,(ctx) "{}")
                   (,(make-instance 'tp:template-undefined) "")
                   (,(tp:make-template-namespace (ctx "a" 1 "b" "x")) "<Namespace {'a': 1, 'b': 'x'}>")))
      (destructuring-bind (value expected) row
        (let ((got (handler-case (j:jinja-string value) (error (c) (list :error (princ-to-string c))))))
          (ok (equal got expected) (format nil "~S → ~S, got ~S" value expected got)))))))

(deftest namespaces
  (dolist (mode +modes+)
    (testing (format nil "~(~A~)" mode)
      (dolist (syntax '(:jinja :hf-chat))
        (ok (equal (outcome (lambda ()
                              (render-in mode "{% set ns = namespace(a=1) %}{% set ns.b = 2 %}{{ ns.a }}{{ ns.b }}[{{ ns.c }}]{{ ns }}"
                                         nil :syntax syntax)))
                   '(:expected "12[]<Namespace {'a': 1, 'b': 2}>"))
            (format nil "~(~A~)" syntax)))
      (testing "underscore names are refused under :hf-chat, as transformers does"
        (ok (eq (first (outcome (lambda ()
                                  (render-in mode "{% set ns = namespace() %}{% set ns._x = 1 %}" nil
                                             :syntax :hf-chat))))
                :error)))
      (testing "and when the namespace is made"
        (ok (eq (first (outcome (lambda ()
                                  (render-in mode "{% set ns = namespace(_x=0) %}" nil
                                             :syntax :hf-chat))))
                :error)))
      (testing "CONTINUE skips the refused assignment"
        (ok (equal (handler-bind ((tp:template-render-error
                                    (lambda (c) (declare (ignore c)) (continue))))
                     (render-in mode "{% set ns = namespace(a=0) %}{% set ns._x = 1 %}{{ ns.a }}" nil
                                :syntax :hf-chat))
                   "0"))))))

(deftest strftime-now
  (let ((j:*strftime-now* '(2026 1 5 14 7 9)))
    (ok (equal (tp:render-string :hf-chat "{{ strftime_now('%Y-%m-%d %H:%M:%S %d %B %Y %b %a %A %I%p %j') }}" nil
                                 :env (j:make-hf-chat-environment))
               "2026-01-05 14:07:09 05 January 2026 Jan Mon Monday 02PM 005"))))

(deftest render-chat-template-context
  (let* ((source "{{ bos_token }}{% for m in messages %}<{{ m.role }}>{{ m.content }}{% endfor %}{% if add_generation_prompt %}<assistant>{% endif %}|{{ tools is none }}|{{ documents is none }}|{{ extra_flag }}")
         (messages (vector (ctx "role" "user" "content" "hi")))
         (extra (ctx "bos_token" "<s>" "extra_flag" "on")))
    (ok (equal (j:render-chat-template source messages :add-generation-prompt t :extra extra)
               "<s><user>hi<assistant>|True|True|on"))
    (ok (equal (j:render-chat-template source messages :tools (vector) :extra extra)
               "<s><user>hi|False|True|on"))
    (ok (equal (j:render-chat-template
                (tp:compile-template source :env (j:make-hf-chat-environment))
                messages :extra (ctx "bos_token" "B" "extra_flag" 1 "add_generation_prompt" t))
               "B<user>hi<assistant>|True|True|1"))
    (ok (signals (j:render-chat-template "{{ raise_exception('nope') }}" messages)
                 'tp:template-render-error))))

(deftest startswith-endswith-tuples
  ;; Expected outputs from jinja2 3.1.6 (Python 3.13): a tuple argument is a
  ;; jinja-tuple, read through TEMPLATE-ITEMS (issue #2).
  (let ((rows
          `(("{{ 'hello'.startswith(('x', 'h')) }} {{ 'hello'.startswith(('x', 'y')) }} {{ 'hello'.endswith(('x', 'lo')) }} {{ 'hello'.endswith(('he',)) }} {{ 'hello'.startswith(()) }} {% set t = ('a', 'he') %}{{ 'hello'.startswith(t) }} {{ 'hello'.endswith(t) }}"
             nil (:expected "True False True False False True False"))
            ("{{ s.startswith(p) }} {{ s.endswith(p) }}"
             ,(ctx "s" "a.json" "p" (j::%make-jinja-tuple (vector ".json" ".txt")))
             (:expected "False True"))
            ("{{ 'hello'.startswith(('h', 1)) }}" nil (:expected "True"))
            ("{{ 'hello'.startswith((1, 'h')) }}" nil
             (:error "tuple for startswith must only contain str, not int"))
            ("{{ 'hello'.endswith(1) }}" nil
             (:error "endswith first arg must be str or a tuple of str, not int"))
            ;; A list is not a tuple (issue #7).
            ("{{ 'abc'.startswith(['a']) }}" nil
             (:error "startswith first arg must be str or a tuple of str, not list"))
            ("{{ 'abc'.endswith(['c']) }}" nil
             (:error "endswith first arg must be str or a tuple of str, not list"))
            ("{{ 'abc'.startswith([]) }}" nil
             (:error "startswith first arg must be str or a tuple of str, not list"))
            ("{{ 'abc'.startswith(p) }}" ,(ctx "p" (vector "a"))
             (:error "startswith first arg must be str or a tuple of str, not list"))
            ("{{ 'abc'.endswith(p) }}" ,(ctx "p" (list "c"))
             (:error "endswith first arg must be str or a tuple of str, not list"))
            ("{{ 'abc'.startswith({'a': 1}) }}" nil
             (:error "startswith first arg must be str or a tuple of str, not dict"))
            ("{{ 'abc'.endswith(none) }}" nil
             (:error "endswith first arg must be str or a tuple of str, not NoneType"))
            ("{{ 'abc'.startswith(1.5) }}" nil
             (:error "startswith first arg must be str or a tuple of str, not float"))
            ("{{ 'abc'.startswith(true) }}" nil
             (:error "startswith first arg must be str or a tuple of str, not bool")))))
    (dolist (mode +modes+)
      (dolist (syntax '(:jinja :hf-chat))
        (testing (format nil "~(~A ~A~)" mode syntax)
          (loop for (source context expected) in rows
                do (ok (equal (outcome (lambda () (render-in mode source context :syntax syntax)))
                              expected)
                       source)))))))
