(in-package #:template-backend-jinja/tests)

;;; Syntax errors (parser.lisp, "Syntax errors") and raise_exception.

(defparameter +syntax-errors+
  '(;; source                          line column  what
    ("{{ x"                             1 1   "unterminated {{")
    ("a\n{% if x"                       2 1   "unterminated {%")
    ("ab{# c"                           1 3   "unterminated comment")
    ("x\n  {% if a %}\nb"               2 3   "unclosed if")
    ("{% for x in xs %}"                1 1   "unclosed for")
    ("a{% macro f() %}x"                1 2   "unclosed macro")
    ("{% set x %}y"                     1 1   "unclosed block set")
    ("{% raw %}x"                       1 1   "unclosed raw")
    ("{% macro w() %}{% endmacro %}\n{% call w() %}x" 2 1 "unclosed call")
    ("a\nb\n{% endif %}"                3 1   "stray endif")
    ("{% if x %}\n{% endfor %}"         2 1   "end tag of another block")
    ("x\n{% else %}"                    2 1   "stray else")
    ("{% for x in y %}{% elif z %}{% endfor %}" 1 17 "elif in for")
    ("line1\n{% frobnicate %}"          2 1   "unknown tag")
    ("{% generation %}{% endgeneration %}" 1 1 "generation without the tag")
    ("{{ a $ b }}"                      1 6   "bad token")
    ("{{ 'abc }}"                       1 4   "unterminated string")
    ("ok\n{{ 1 + }}"                    2 8   "expression ends at }}")
    ("\n\n{{ (1 + 2 }}"                 3 11  "unclosed parenthesis")
    ("{% if %}"                         1 7   "expression ends at %}")
    ("{{ x | }}"                        1 8   "filter name missing")
    ("{% for in xs %}"                  1 8   "for without a target")))

(deftest syntax-errors
  (dolist (row +syntax-errors+)
    (destructuring-bind (source line column what) row
      (let ((c (handler-case (progn (tp:parse-template :jinja source :name "bad.jinja") nil)
                 (tp:template-syntax-error (c) c)
                 (error (c) c))))
        (ok (typep c 'tp:template-syntax-error) (format nil "~A: ~S signals" what source))
        (when (typep c 'tp:template-syntax-error)
          (ok (equal (list (tp:template-error-line c) (tp:template-error-column c))
                     (list line column))
              (format nil "~A: ~S at ~D:~D, got ~D:~D" what source line column
                      (tp:template-error-line c) (tp:template-error-column c)))
          (ok (equal (tp:template-error-name c) "bad.jinja") (format nil "~A: name" what))
          (ok (stringp (tp:template-error-message c)) (format nil "~A: message" what)))))))

(deftest syntax-error-through-compile-template
  (ok (signals (tp:compile-template "{% if %}" :syntax :jinja :env (j:make-jinja-environment))
               'tp:template-syntax-error)))

(deftest raise-exception
  (dolist (mode +modes+)
    (testing (format nil "~(~A~)" mode)
      (ok (equal (outcome (lambda () (render-in mode "a{{ raise_exception('Bad role') }}b" nil)))
                 '(:error "Bad role")))
      (ok (equal (outcome (lambda ()
                            (render-in mode "{{ 'x' if ok else raise_exception('no: ' ~ n) }}"
                                       (ctx "ok" nil "n" 3))))
                 '(:error "no: 3")))
      (ok (equal (outcome (lambda ()
                            (render-in mode "{{ 'x' if ok else raise_exception('no') }}"
                                       (ctx "ok" t))))
                 '(:expected "x")))
      (testing "CONTINUE skips the :raise op"
        (ok (equal (handler-bind ((tp:template-render-error
                                    (lambda (c) (declare (ignore c)) (continue))))
                     (render-in mode "a{{ raise_exception('skip') }}b" nil))
                   "ab"))))))
