(in-package #:template-backend-jinja/tests)

;;; Python value rules (values.lisp) and the :hf-chat helpers.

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
                   (,(make-instance 'tp:template-undefined) "")))
      (destructuring-bind (value expected) row
        (let ((got (handler-case (j:jinja-string value) (error (c) (list :error (princ-to-string c))))))
          (ok (equal got expected) (format nil "~S → ~S, got ~S" value expected got)))))))

(deftest namespace-and-buffer
  (dolist (mode +modes+)
    (testing (format nil "~(~A~)" mode)
      (ok (equal (outcome (lambda ()
                            (render-in mode "{% set ns = namespace(a=1) %}{% set ns.b = 2 %}{{ ns.a }}{{ ns.b }}[{{ ns.c }}]" nil)))
                 '(:expected "12[]")))
      (testing "underscore names are refused, as transformers does"
        (ok (eq (first (outcome (lambda ()
                                  (render-in mode "{% set ns = namespace() %}{% set ns._x = 1 %}" nil))))
                :error))))))

(deftest strftime-now
  (let ((j:*strftime-now* '(2026 1 5 14 7 9)))
    (ok (equal (tp:render-string :jinja "{{ strftime_now('%Y-%m-%d %H:%M:%S %d %B %Y %b %a %A %I%p %j') }}" nil
                                 :env (j:make-jinja-environment))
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
