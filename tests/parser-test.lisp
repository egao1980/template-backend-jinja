(in-package #:template-backend-jinja/tests)

;;; Parser tables (src/parser.lisp is the normative text): source → body ops,
;;; positions removed. Syntax :jinja unless a third element names another.

(defun check-table (table)
  (dolist (row table)
    (destructuring-bind (source expected &optional (syntax :jinja)) row
      (let ((got (handler-case (body source syntax)
                   (error (c) (list :error (princ-to-string c))))))
        (ok (equal got expected)
            (format nil "~S~%  expected ~S~%  got      ~S" source expected got))))))

(defun e (source &optional (syntax :jinja))
  "The lowered expression of {{ SOURCE }} (the argument of its :value op)."
  (let ((ops (body (format nil "{{ ~A }}" source) syntax)))
    (if (and (= (length ops) 1) (eq (car (first ops)) :value))
        (second (first ops))
        (list :unexpected ops))))

(defun check-expressions (table)
  (dolist (row table)
    (destructuring-bind (source expected &optional (syntax :jinja)) row
      (let ((got (handler-case (e source syntax)
                   (error (c) (list :error (princ-to-string c))))))
        (ok (equal got expected)
            (format nil "{{ ~A }}~%  expected ~S~%  got      ~S" source expected got))))))

(deftest text-and-whitespace
  (check-table
   `(("Hello" ((:text "Hello")))
     ("" ())
     (#.(c "a\\n") ((:text "a")))
     (#.(c "a\\n\\n") ((:text #.(c "a\\n"))))
     (#.(c "a\\r\\nb") ((:text #.(c "a\\nb"))))
     ("a{# c #}b" ((:text "ab")))
     ("a {# c #} b" ((:text "a  b")))
     ("a {{- x -}} b" ((:text "a") (:value ,(s (v "x"))) (:text "b")))
     (#.(c "a \\n {%- if x -%} \\n b {%- endif %}") ((:text "a") (:if ,(v "x") ((:text "b")))))
     ("{% raw %}{{ x }}{% endraw %}" ((:text "{{ x }}")))
     ("<{% raw %}{%{% endraw %}>" ((:text "<{%>")))
     (#.(c "{% if x %}\\nyes\\n{% endif %}") ((:if ,(v "x") ((:text #.(c "\\nyes\\n"))))))
     (#.(c "{% if x %}\\n  a\\n{% endif %}\\n") ((:if ,(v "x") ((:text #.(c "  a\\n"))))) :hf-chat)
     ("  {% if x %}a{% endif %}" ((:if ,(v "x") ((:text "a")))) :hf-chat)
     ("x  {% if y %}a{% endif %}" ((:text "x  ") (:if ,(v "y") ((:text "a")))) :hf-chat)
     ("  {%+ if x %}a{% endif %}" ((:text "  ") (:if ,(v "x") ((:text "a")))) :hf-chat)
     (#.(c "{% if x +%}\\na{% endif %}") ((:if ,(v "x") ((:text #.(c "\\na"))))) :hf-chat)
     (#.(c "{# c #}\\nb") ((:text "b")) :hf-chat)
     (#.(c "{{ x }}\\nb") ((:value ,(s (v "x"))) (:text #.(c "\\nb"))) :hf-chat))))

(deftest trailing-newline-option
  (ok (equal (body #.(c "a\\n") (make-instance 'j:jinja-syntax :keep-trailing-newline t))
             '((:text #.(c "a\\n")))))
  (ok (equal (body #.(c "{% if x %}\\na{% endif %}") (make-instance 'j:jinja-syntax :trim-blocks t))
             `((:if ,(v "x") ((:text "a"))))))
  (ok (equal (body "  {% if x %}a{% endif %}" (make-instance 'j:jinja-syntax :lstrip-blocks t))
             `((:if ,(v "x") ((:text "a")))))))

(deftest output
  (check-table
   `(("{{ x }}" ((:value ,(s (v "x")))))
     ("{{ 'lit' }}" ((:value "lit")))
     ("a{{ x }}b" ((:text "a") (:value ,(s (v "x"))) (:text "b")))
     ("{{ raise_exception('bad') }}" ((:raise "bad")) :hf-chat)
     ("{{ raise_exception('bad: ' ~ x) }}" ((:raise (:op "~" "bad: " ,(s (v "x"))))) :hf-chat)
     ("{{ raise_exception('bad') }}" ((:value ,(s '(:global "raise_exception" "bad"))))))))

(deftest literals
  (check-expressions
   `(("1" ,(s 1))
     ("-1" ,(s -1))
     ("1.5" ,(s 1.5d0))
     ("- 1.5" ,(s -1.5d0))
     ("1e3" ,(s 1000.0d0))
     ("0.1" ,(s 0.1d0))
     ("true" ,(s :true)) ("True" ,(s :true))
     ("false" ,(s :false)) ("False" ,(s :false))
     ("none" ,(s :none)) ("None" ,(s :none))
     ("'a'" "a")
     ("\"a\"" "a")
     ("'it\\'s'" "it's")
     ("\"say \\\"hi\\\"\"" "say \"hi\"")
     ("'a\\nb\\tc\\\\d'" ,(format nil "a~Cb~Cc\\d" #\Newline #\Tab))
     ("'\\u00e9'" ,(string (code-char #xe9)))
     ("'é世'" ,(coerce (list (code-char #xe9) (code-char #x4e16)) 'string))
     ("[1, 'a']" ,(s '(:list 1 "a")))
     ("(1, 2)" ,(s '(:global "tuple" 1 2)))
     ("(1,)" ,(s '(:global "tuple" 1)))
     ("((x))" ,(s (v "x")))
     ("{'a': 1, 'b': x}" ,(s `(:dict ("a" 1) ("b" ,(v "x")))))
     ("[]" ,(s '(:list)))
     ("{}" ,(s '(:dict))))))

(deftest lookups
  (check-expressions
   `(("x" ,(s (v "x")))
     ("m.role" ,(s `(:get ,(v "m") "role")))
     ("m['role']" ,(s `(:get ,(v "m") "role")))
     ("xs[0]" ,(s `(:get ,(v "xs") 0)))
     ("xs[-1]" ,(s `(:get ,(v "xs") -1)))
     ("xs[i]" ,(s `(:get ,(v "xs") ,(v "i"))))
     ("messages[0]['content']" ,(s `(:get (:get ,(v "messages") 0) "content")))
     ("loop.index0" ,(s `(:get ,(v "loop") "index0")))
     ("xs[1:]" ,(s `(:slice ,(v "xs") 1 :none :none)))
     ("xs[:2]" ,(s `(:slice ,(v "xs") :none 2 :none)))
     ("xs[::-1]" ,(s `(:slice ,(v "xs") :none :none -1)))
     ("xs[a:b:c]" ,(s `(:slice ,(v "xs") ,(v "a") ,(v "b") ,(v "c"))))
     ("xs[1:-1]" ,(s `(:slice ,(v "xs") 1 -1 :none))))))

(deftest operators
  (check-expressions
   `(("a + b * c" ,(s `(:op "+" ,(v "a") (:op "*" ,(v "b") ,(v "c")))))
     ("(a + b) * c" ,(s `(:op "*" (:op "+" ,(v "a") ,(v "b")) ,(v "c"))))
     ("a + b - c" ,(s `(:op "-" (:op "+" ,(v "a") ,(v "b")) ,(v "c"))))
     ("a * b / c // d % e"
      ,(s `(:op "%" (:op "//" (:op "/" (:op "*" ,(v "a") ,(v "b")) ,(v "c")) ,(v "d")) ,(v "e"))))
     ("x ** y ** z" ,(s `(:op "**" (:op "**" ,(v "x") ,(v "y")) ,(v "z"))))
     ("-x ** 2" ,(s `(:op "**" (:neg ,(v "x")) 2)))
     ("-x" ,(s `(:neg ,(v "x"))))
     ("+x" ,(s (v "x")))
     ("a ~ b" ,(s `(:op "~" ,(s (v "a")) ,(s (v "b")))))
     ("'a' ~ b ~ 'c'" ,(s `(:op "~" (:op "~" "a" ,(s (v "b"))) "c")))
     ("a ~ 1" ,(s `(:op "~" ,(s (v "a")) ,(s 1))))
     ("a == b" ,(s `(:op "==" ,(v "a") ,(v "b"))))
     ("a != 'x'" ,(s `(:op "!=" ,(v "a") "x")))
     ("a < b" ,(s `(:op "<" ,(v "a") ,(v "b"))))
     ("a <= b" ,(s `(:op "<=" ,(v "a") ,(v "b"))))
     ("a > b" ,(s `(:op ">" ,(v "a") ,(v "b"))))
     ("a >= b" ,(s `(:op ">=" ,(v "a") ,(v "b"))))
     ("a < b < c" ,(s `(:and (:op "<" ,(v "a") ,(v "b")) (:op "<" ,(v "b") ,(v "c")))))
     ("a in b" ,(s `(:op "in" ,(v "a") ,(v "b"))))
     ("a not in b" ,(s `(:not (:op "in" ,(v "a") ,(v "b")))))
     ("not a" ,(s `(:not ,(v "a"))))
     ("a and b and c" ,(s `(:and ,(v "a") ,(v "b") ,(v "c"))))
     ("a or b or c" ,(s `(:or ,(v "a") ,(v "b") ,(v "c"))))
     ("a and b or c" ,(s `(:or (:and ,(v "a") ,(v "b")) ,(v "c"))))
     ("not a and b" ,(s `(:and (:not ,(v "a")) ,(v "b"))))
     ("a if c else b" ,(s `(:cond ,(v "c") ,(v "a") ,(v "b"))))
     ("a if c" ,(s `(:cond ,(v "c") ,(v "a") (:global "jinja:undefined"))))
     ("'y' if c else 'n'" ,(s `(:cond ,(v "c") "y" "n"))))))

(deftest filters-tests-methods
  (check-expressions
   `(("x | f" ,(s `(:filter "f" ,(v "x"))))
     ("x|length" ,(s `(:filter "length" ,(v "x"))))
     ("x | f(1, k=2) | g" ,(s `(:filter "g" (:filter "f" ,(v "x") 1 (:kw "k" 2)))))
     ("x | tojson(indent=2)" ,(s `(:filter "tojson" ,(v "x") (:kw "indent" 2))))
     ("1 + x | f" ,(s `(:op "+" 1 (:filter "f" ,(v "x")))))
     ("-x | f" ,(s `(:filter "f" (:neg ,(v "x")))))
     ("not x | f" ,(s `(:not (:filter "f" ,(v "x")))))
     ("x | string" ,(s `(:filter "string" ,(v "x"))))
     ("x is defined" ,(s `(:test "defined" ,(v "x"))))
     ("x is not none" ,(s `(:not (:test "none" ,(v "x")))))
     ("x is divisibleby 3" ,(s `(:test "divisibleby" ,(v "x") 3)))
     ("x is divisibleby(3)" ,(s `(:test "divisibleby" ,(v "x") 3)))
     ("m.k is defined and m.k" ,(s `(:and (:test "defined" (:get ,(v "m") "k")) (:get ,(v "m") "k"))))
     ("s.strip()" ,(s `(:method ,(v "s") "strip")))
     ("s.split(',', 1)" ,(s `(:method ,(v "s") "split" "," 1)))
     ("s.startswith(('a', 'b'))" ,(s `(:method ,(v "s") "startswith" (:global "tuple" "a" "b"))))
     ("s.endswith(('a',))" ,(s `(:method ,(v "s") "endswith" (:global "tuple" "a"))))
     ("x.y(1)[0]" ,(s `(:get (:method ,(v "x") "y" 1) 0)))
     ("c.split('</think>')[-1].lstrip('\\n')"
      ,(s `(:method (:get (:method ,(v "c") "split" "</think>") -1) "lstrip" ,(string #\Newline))))
     ("d.items()" ,(s `(:method ,(v "d") "items")))
     ("d.get('k', none)" ,(s `(:method ,(v "d") "get" "k" :none))))))

(deftest globals
  (check-expressions
   `(("range(3)" ,(s '(:global "range" 3)))
     ("range(1, n)" ,(s `(:global "range" 1 ,(v "n"))))
     ("strftime_now('%Y-%m-%d')" ,(s '(:global "strftime_now" "%Y-%m-%d")) :hf-chat)
     ("strftime_now('%Y')" ,(s '(:global "strftime_now" "%Y")))
     ("namespace()" ,(s '(:global "namespace")))
     ("namespace(found=false, n=x)"
      ,(s `(:global "namespace" (:dict ("found" :false) ("n" ,(v "x"))))))
     ("namespace(d, a=1)" ,(s `(:global "namespace" ,(v "d") (:dict ("a" 1)))))
     ("namespace(a=1)" ,(s '(:global "namespace" (:dict ("a" 1)))) :hf-chat)
     ("dict(a=1)" ,(s '(:global "dict" (:dict ("a" 1)))))
     ("dict(a=1)" ,(s '(:global "dict" (:dict ("a" 1)))) :hf-chat)
     ("x if ok else raise_exception('no')"
      ,(s `(:cond ,(v "ok") ,(v "x") (:global "raise_exception" "no"))) :hf-chat)
     ("x | tojson(indent=2)" ,(s `(:filter "tojson" ,(v "x") (:kw "indent" 2))) :hf-chat)
     ("x | tojson(indent=2)" ,(s `(:filter "tojson" ,(v "x") (:kw "indent" 2))))
     ("ns._x" ,(s `(:get ,(v "ns") "_x")))
     ("ns['_x']" ,(s `(:get ,(v "ns") "_x")) :hf-chat)
     ;; A name the parser does not know as a global: the variable, then the
     ;; environment's global (template-protocol 0.7.0 :call-name).
     ("caller()" ,(s '(:call-name "caller" ())))
     ("loop(xs)" ,(s `(:call-name "loop" (,(v "xs")))))
     ("unknown(1)" ,(s '(:call-name "unknown" (1))))
     ("unknown(1, a=2)" ,(s '(:call-name "unknown" (1 (:kw "a" 2))))))))

(deftest if-statements
  (check-table
   `(("{% if a %}x{% endif %}" ((:if ,(v "a") ((:text "x")))))
     ("{% if a %}{% endif %}" ((:if ,(v "a") ())))
     ("{% if a %}x{% else %}y{% endif %}" ((:if ,(v "a") ((:text "x")) ((:text "y")))))
     ("{% if a %}x{% elif b %}y{% else %}z{% endif %}"
      ((:if ,(v "a") ((:text "x")) ((:if ,(v "b") ((:text "y")) ((:text "z")))))))
     ("{% if a %}x{% elif b %}y{% elif c %}z{% endif %}"
      ((:if ,(v "a") ((:text "x"))
            ((:if ,(v "b") ((:text "y")) ((:if ,(v "c") ((:text "z")))))))))
     ("{% if m.role == 'system' %}S{% endif %}"
      ((:if (:op "==" (:get ,(v "m") "role") "system") ((:text "S"))))))))

(defparameter +loop-controls+ (make-instance 'j:jinja-syntax :loop-controls t)
  "Plain Jinja with jinja2.ext.loopcontrols.")

(deftest for-statements
  (check-table
   `(("{% for x in xs %}{{ x }}{% endfor %}" ((:for ("x" ,(v "xs")) ((:value ,(s (v "x")))))))
     ("{% for x in xs %}a{% else %}b{% endfor %}"
      ((:for ("x" ,(v "xs")) ((:text "a")) :else ((:text "b")))))
     ("{% for k, v in d.items() %}{{ k }}{% endfor %}"
      ((:for (("k" "v") (:method ,(v "d") "items")) ((:value ,(s (v "k")))))))
     ("{% for (a, b) in ps %}{% endfor %}" ((:for (("a" "b") ,(v "ps")) ())))
     ("{% for x in xs if x %}{% endfor %}" ((:for ("x" ,(v "xs") :filter ,(v "x")) ())))
     ("{% for m in messages[1:] %}{{ loop.index }}{% endfor %}"
      ((:for ("m" (:slice ,(v "messages") 1 :none :none))
             ((:value ,(s `(:get ,(v "loop") "index")))))))
     ("{% for x in xs %}{% if x %}{% break %}{% endif %}{% continue %}{% endfor %}"
      ((:for ("x" ,(v "xs")) ((:if ,(v "x") ((:break))) (:continue))))
      ,+loop-controls+)
     ("{% for x in xs %}{% break %}{% endfor %}"
      ((:for ("x" ,(v "xs")) ((:break))))
      :hf-chat)
     ;; template-protocol 0.2.2: break / continue may leave a block set
     ("{% for x in xs %}{% set y %}a{% if x %}{% break %}{% endif %}b{% endset %}{% endfor %}"
      ((:for ("x" ,(v "xs"))
             ((:set "y" (:capture (:text "a") (:if ,(v "x") ((:break))) (:text "b"))))))
      ,+loop-controls+)
     ("{% for x in xs %}{% set y %}{% set z %}{% continue %}{% endset %}{% endset %}{% endfor %}"
      ((:for ("x" ,(v "xs"))
             ((:set "y" (:capture (:set "z" (:capture (:continue))))))))
      :hf-chat)
     ("{% for x in xs %}{% set y | upper %}{% break %}{% endset %}{% endfor %}"
      ((:for ("x" ,(v "xs"))
             ((:set "y" (:filter "upper" (:capture (:break)))))))
      ,+loop-controls+))))

(deftest recursive-loops
  (check-table
   `(("{% for n in t recursive %}{{ n.v }}{% endfor %}"
      ((:for ("n" ,(v "t") :recursive t) ((:value ,(s `(:get ,(v "n") "v")))))))
     ("{% for n in t if n recursive %}{{ loop(n.c) }}{% endfor %}"
      ((:for ("n" ,(v "t") :filter ,(v "n") :recursive t)
             ((:value ,(s `(:recurse (:get ,(v "n") "c"))))))))
     ("{% for n in t recursive %}{% if n.c %}[{{ loop(n.c) | trim }}]{% endif %}{{ loop.depth }}{{ loop.depth0 }}{% endfor %}"
      ((:for ("n" ,(v "t") :recursive t)
             ((:if (:get ,(v "n") "c")
                   ((:text "[")
                    (:value ,(s `(:filter "trim" (:recurse (:get ,(v "n") "c")))))
                    (:text "]")))
              (:value ,(s `(:get ,(v "loop") "depth")))
              (:value ,(s `(:get ,(v "loop") "depth0")))))))
     ("{% for n in t recursive %}{% set x %}{{ loop(n.c) }}{% endset %}{% endfor %}"
      ((:for ("n" ,(v "t") :recursive t)
             ((:set "x" (:capture (:value ,(s `(:recurse (:get ,(v "n") "c")))))))))))))

(deftest generation-tag
  (check-table
   `(("{% generation %}a{{ x }}{% endgeneration %}b"
      ((:let () (:text "a") (:value ,(s (v "x")))) (:text "b")) :hf-chat)
     ("{% generation %}{% set y = 1 %}{% endgeneration %}{{ y }}"
      ((:let () (:set "y" 1)) (:value ,(s (v "y")))) :hf-chat)
     ("{% generation %}{% for x in xs %}{% break %}{% endfor %}{% endgeneration %}"
      ((:let () (:for ("x" ,(v "xs")) ((:break))))) :hf-chat)
     ("{% for x in xs %}{% generation %}{{ x }}{% endgeneration %}{% continue %}{% endfor %}"
      ((:for ("x" ,(v "xs")) ((:let () (:value ,(s (v "x")))) (:continue)))) :hf-chat)))
  (ok (signals (tp:parse-template :jinja "{% generation %}a{% endgeneration %}")
               'tp:template-syntax-error)))

(deftest set-statements
  (check-table
   `(("{% set x = 1 %}{{ x }}" ((:set "x" 1) (:value ,(s (v "x")))))
     ("a{% set x = 1 %}" ((:text "a") (:set "x" 1)))
     ("{% set x = 1 %}{% set y = x %}{{ y }}"
      ((:set "x" 1) (:set "y" ,(v "x")) (:value ,(s (v "y")))))
     ("{% set x = xs | length %}" ((:set "x" (:filter "length" ,(v "xs")))))
     ("{% for i in xs %}{% set y = i %}{{ y }}{% endfor %}{{ y }}"
      ((:for ("i" ,(v "xs")) ((:set "y" ,(v "i")) (:value ,(s (v "y")))))
       (:value ,(s (v "y")))))
     ("{% if c %}{% set x = 1 %}{% else %}{% set x = 2 %}{% endif %}{{ x }}"
      ((:if ,(v "c") ((:set "x" 1)) ((:set "x" 2))) (:value ,(s (v "x")))))
     ("{% if a %}{% if b %}{% set x = 1 %}{% endif %}{% endif %}"
      ((:if ,(v "a") ((:if ,(v "b") ((:set "x" 1)))))))
     ("{% set ns.a = 1 %}" ((:set-attr ,(v "ns") "a" 1)))
     ("{% set ns = namespace(n=0) %}{% set ns.n = ns.n + 1 %}{{ ns.n }}"
      ((:set "ns" (:global "namespace" (:dict ("n" 0))))
       (:set-attr ,(v "ns") "n" (:op "+" (:get ,(v "ns") "n") 1))
       (:value ,(s `(:get ,(v "ns") "n")))))
     ("{% if c %}{% set ns.a = 1 %}{% endif %}"
      ((:if ,(v "c") ((:set-attr ,(v "ns") "a" 1)))))
     ("{% set ns = namespace() %}{% set ns.a = 1 %}"
      ((:set "ns" (:global "namespace")) (:set-attr ,(v "ns") "a" 1))
      :hf-chat))))

(deftest block-set
  (check-table
   `(("{% set x %}a{{ y }}{% endset %}{{ x }}"
      ((:set "x" (:capture (:text "a") (:value ,(s (v "y")))))
       (:value ,(s (v "x")))))
     ("{% set x | upper %}a{% endset %}"
      ((:set "x" (:filter "upper" (:capture (:text "a"))))))
     ("{% set x | replace('a', 'b') | upper %}aa{% endset %}"
      ((:set "x" (:filter "upper" (:filter "replace" (:capture (:text "aa")) "a" "b")))))
     ("{% set x %}{% for i in xs %}{{ i }}{% endfor %}{% endset %}"
      ((:set "x" (:capture (:for ("i" ,(v "xs")) ((:value ,(s (v "i")))))))))
     ("{% set a %}<{% set b %}in{% endset %}{{ b }}>{% endset %}"
      ((:set "a" (:capture (:text "<")
                           (:set "b" (:capture (:text "in")))
                           (:value ,(s (v "b")))
                           (:text ">"))))))))

(deftest macros
  (check-table
   `(("{% macro f() %}F{% endmacro %}" ())
     ("{% macro f() %}F{% endmacro %}{{ f() }}" ((:call "f" ())))
     ("{% macro f(x) %}{% endmacro %}{{ f(1, x=2) }}" ((:call "f" (1 (:kw "x" 2)))))
     ("{% macro f(x) %}{% endmacro %}{{ f(1) | trim }}"
      ((:value ,(s '(:filter "trim" (:call-expr "f" (1)))))))
     ("{% macro f(x) %}{% endmacro %}{% set y = f(a=1) %}{{ y }}"
      ((:set "y" (:call-expr "f" ((:kw "a" 1)))) (:value ,(s (v "y")))))
     ("{% macro f(x) %}{% endmacro %}{{ f(1) ~ f(2) }}"
      ((:value ,(s `(:op "~" ,(s '(:call-expr "f" (1))) ,(s '(:call-expr "f" (2))))))))
     ("{% macro f(x) %}{% endmacro %}{{ f(f(1)) }}"
      ((:call "f" ((:call-expr "f" (1))))))
     ("{% macro f(x) %}{% endmacro %}{{ ok and f(1) }}"
      ((:value ,(s `(:and ,(v "ok") (:call-expr "f" (1)))))))
     ("{% macro f() %}{% endmacro %}{% if f().endswith('x') %}y{% endif %}"
      ((:if (:method (:call-expr "f" ()) "endswith" "x") ((:text "y")))))))
  (testing "the header"
    (ok (equal (parse "{% macro f(a, b='B', c=1 + 1) %}<{{ a }}>{% endmacro %}")
               `(:template (:syntax :jinja
                            :macros (("f" ("a" ("b" "B") ("c" (:op "+" 1 1)))
                                          (:text "<") (:value ,(s (v "a"))) (:text ">")))))))
    (ok (equal (parse "{% macro a() %}A{% endmacro %}{% macro b() %}{{ a() }}{% endmacro %}")
               `(:template (:syntax :jinja
                            :macros (("a" () (:text "A"))
                                     ("b" () (:call "a" ())))))))
    (ok (equal (parse "{% macro w() %}[{{ caller() }}|{{ caller(1) | trim }}]{% endmacro %}")
               `(:template (:syntax :jinja
                            :macros (("w" ()
                                          (:text "[")
                                          (:call "caller" ())
                                          (:text "|")
                                          (:value ,(s '(:filter "trim" (:call-expr "caller" (1)))))
                                          (:text "]")))))))
    (ok (equal (parse "{% macro f(x) %}{% if x %}{% set y = x %}{% endif %}{{ y }}{% endmacro %}")
               `(:template (:syntax :jinja
                            :macros (("f" ("x")
                                          (:if ,(v "x") ((:set "y" ,(v "x"))))
                                          (:value ,(s (v "y")))))))))
    (ok (equal (parse "{% macro c(n) %}{{ n }}{% if n %}{{ c(n - 1) }}{% endif %}{% endmacro %}")
               `(:template (:syntax :jinja
                            :macros (("c" ("n")
                                          (:value ,(s (v "n")))
                                          (:if ,(v "n") ((:call "c" ((:op "-" ,(v "n") 1))))))))))))
  (testing "call blocks"
    (check-table
     `(("{% macro w() %}{% endmacro %}{% call w() %}in {{ x }}{% endcall %}"
        ((:call "w" () :caller ((:text "in ") (:value ,(s (v "x")))))))
       ("{% macro w(t) %}{% endmacro %}{% call w('b') %}{% set q = 1 %}{% endcall %}"
        ((:call "w" ("b") :caller ((:set "q" 1)))))
       ("{% macro w() %}{% endmacro %}{% call(a, b=5) w() %}{{ a }}{{ b }}{% endcall %}"
        ((:call "w" () :caller ((:value ,(s (v "a"))) (:value ,(s (v "b"))))
                       :caller-params ("a" ("b" 5)))))))))

(deftest inheritance-and-include
  (check-table
   `(("{% block b %}B{% endblock %}" ((:block "b" :scoped nil (:text "B"))))
     ("{% block b scoped %}B{% endblock b %}" ((:block "b" (:text "B"))))
     ;; No extends: the core signals the undefined (template-protocol 0.7.0).
     ("{% block b %}{{ super() }}{% endblock %}"
      ((:block "b" :scoped nil (:call-super))))
     ("{% block b %}{{ super() | upper }}{% endblock %}"
      ((:block "b" :scoped nil
               (:value ,(s '(:filter "upper" (:capture (:call-super))))))))
     ("{% extends 'p' %}{% block b %}{{ super() | upper }}{% endblock %}"
      ((:include "p" :blocks (("b" (:value ,(s '(:filter "upper" (:capture (:call-super))))))))))
     ("{{ super() }}" ((:value ,(s '(:call-name "super" ())))))
     ("{% block t %}T{% endblock %}{{ self.t() }}"
      ((:block "t" :scoped nil (:text "T")) (:block-ref "t")))
     ("{{ self.t() | lower }}{% block t %}T{% endblock %}"
      ((:value ,(s '(:filter "lower" (:capture (:block-ref "t")))))
       (:block "t" :scoped nil (:text "T"))))
     ("{{ self.x() }}" ((:block-ref "x")))
     ("{% include 'i' %}" ((:include "i" :inherit-blocks nil)))
     ("{% include n ignore missing with context %}"
      ((:include ,(v "n") :ignore-missing t :inherit-blocks nil)))
     ("{% include 'i' without context %}" ((:include "i" :with-context nil)))
     ("{% macro m() %}M{% endmacro %}{% include 'i' %}{% macro n() %}N{% endmacro %}"
      ((:let (("m" (:macro "m"))) (:include "i" :inherit-blocks nil))))
     ("{% macro m() %}M{% endmacro %}{% include 'i' without context %}"
      ((:include "i" :with-context nil)))
     ;; Inside a for (no macro or block between): the loop is hidden.
     ("{% for x in xs %}{% include 'i' %}{% endfor %}"
      ((:for ("x" ,(v "xs")) ((:include "i" :inherit-blocks nil :hide ("loop") :hide-scope :inner)))))
     ("{% for x in xs %}{% if x %}{% include 'i' %}{% endif %}{% else %}{% include 'i' %}{% endfor %}"
      ((:for ("x" ,(v "xs"))
             ((:if ,(v "x") ((:include "i" :inherit-blocks nil :hide ("loop") :hide-scope :inner))))
        :else ((:include "i" :inherit-blocks nil :hide ("loop") :hide-scope :inner)))))
     ("{% for x in xs %}{% include 'i' without context %}{% endfor %}"
      ((:for ("x" ,(v "xs")) ((:include "i" :with-context nil)))))
     ("{% for x in xs %}{% block b scoped %}{% include 'i' %}{% endblock %}{% endfor %}"
      ((:for ("x" ,(v "xs")) ((:block "b" (:include "i" :inherit-blocks nil))))))
     ;; A visible local wins over a macro of the same name.
     ("{% macro m() %}M{% endmacro %}{% for m in xs %}{% include 'i' %}{% endfor %}"
      ((:for ("m" ,(v "xs")) ((:include "i" :inherit-blocks nil :hide ("loop") :hide-scope :inner)))))
     ("{% macro m() %}M{% endmacro %}{% set m = 1 %}{% include 'i' %}"
      ((:set "m" 1) (:include "i" :inherit-blocks nil)))
     ("{% set m = 1 %}{% macro m() %}M{% endmacro %}{% include 'i' %}"
      ((:set "m" 1) (:let (("m" (:macro "m"))) (:include "i" :inherit-blocks nil))))
     ("{% for x in xs %}{% import 'f' as f with context %}{% import 'f' as g %}{% endfor %}"
      ((:for ("x" ,(v "xs")) ((:set "f" (:import "f" :with-context t :hide ("loop") :hide-scope :inner))
                              (:set "g" (:import "f"))))))
     ("{% for x in xs %}{% from 'f' import a with context %}{% endfor %}"
      ((:for ("x" ,(v "xs")) ((:set " m1" (:import "f" :with-context t :hide ("loop") :hide-scope :inner))
                              (:set "a" (:get ,(v " m1") "a"))))))
     ("{% include ['a', 'b'] %}" ((:include (:list "a" "b") :inherit-blocks nil)))
     ("pre{% extends 'p' %}x{{ y }}{% set z = 1 %}{% block b %}B{% endblock %}"
      ((:text "pre") (:set "z" 1) (:include "p" :blocks (("b" (:text "B"))))))
     ("{% extends 'p' %}" ((:include "p")))
     ("{% extends 'p' %}{% block o %}<{% block i %}I{% endblock %}>{% endblock %}"
      ((:include "p" :blocks (("o" (:text "<") (:block "i" :scoped nil (:text "I")) (:text ">"))
                              ("i" (:text "I")))))))))

(deftest inheritance-syntax-errors
  (dolist (row '(("{% extends 'p' %}{% extends 'p' %}" 1 18)
                 ("{% if c %}{% extends 'p' %}{% endif %}" 1 11)
                 ("{% block a %}{% endblock %}{% block a %}{% endblock %}" 1 28)))
    (destructuring-bind (source line column) row
      (let ((c (handler-case (progn (tp:parse-template :jinja source :name "t") nil)
                 (tp:template-syntax-error (c) c))))
        (ok (and c (eql (tp:template-error-line c) line)
                 (eql (tp:template-error-column c) column))
            (format nil "~S at ~A:~A, got ~A" source line column
                    (and c (list (tp:template-error-line c) (tp:template-error-column c)))))))))

(deftest with-statements
  (check-table
   `(("{% with a = 1 %}{{ a }}{% endwith %}" ((:let (("a" 1)) (:value ,(s (v "a"))))))
     ("{% with %}x{% endwith %}" ((:let () (:text "x"))))
     ;; Values are read outside the with: two frames, hidden names.
     ("{% with a = 1, b = a %}x{% endwith %}"
      ((:let ((" w1" 1) (" w2" ,(v "a")))
             (:let (("a" ,(v " w1")) ("b" ,(v " w2"))) (:text "x")))))
     ("{% with loop = 'W' %}x{% endwith %}"
      ((:let ((" w1" "W")) (:let (("loop" ,(v " w1"))) (:text "x")))))
     ;; A with of loop reaches an include, in a for or around it.
     ("{% for x in xs %}{% with loop = 'W' %}{% include 'i' %}{% endwith %}{% endfor %}"
      ((:for ("x" ,(v "xs"))
             ((:let ((" w1" "W"))
                    (:let (("loop" ,(v " w1"))) (:include "i" :inherit-blocks nil)))))))
     ("{% with loop = 'W' %}{% for x in xs %}{% include 'i' %}{% endfor %}{% endwith %}"
      ((:let ((" w1" "W"))
             (:let (("loop" ,(v " w1")))
                   (:for ("x" ,(v "xs"))
                         ((:let (("loop" ,(v " w1"))) (:include "i" :inherit-blocks nil))))))))
     ("{% macro m() %}M{% endmacro %}{% with loop = 'W' %}{% for x in xs %}{% include 'i' %}{% endfor %}{% endwith %}"
      ((:let ((" w1" "W"))
             (:let (("loop" ,(v " w1")))
                   (:for ("x" ,(v "xs"))
                         ((:let (("m" (:macro "m")) ("loop" ,(v " w1")))
                                (:include "i" :inherit-blocks nil))))))))
     ("{% with a = 1 %}{% for x in xs %}{% include 'i' %}{% endfor %}{% endwith %}"
      ((:let (("a" 1))
             (:for ("x" ,(v "xs"))
                   ((:include "i" :inherit-blocks nil :hide ("loop") :hide-scope :inner))))))
     ("{% for x in xs %}{% with %}{% break %}{% endwith %}{% endfor %}"
      ((:for ("x" ,(v "xs")) ((:let () (:break)))))
      :hf-chat))))

(deftest loop-store-syntax-errors
  ;; Sources are FORMAT controls: ~% is a line break.
  (dolist (row '(("{% for loop in xs %}{% endfor %}" 1)
                 ("{% for x in xs %}~%{% set loop = 1 %}{% endfor %}" 2)
                 ("{% for x in xs %}{% set loop %}L{% endset %}{% endfor %}" 1)
                 ("{% for x in xs %}{% macro m() %}~%~%{% set loop = 1 %}{% endmacro %}{% endfor %}" 3)
                 ("{% for x in xs %}{% else %}{% set loop = 1 %}{% endfor %}" 1)
                 ("~%{% with a, b = 1, 2 %}{% endwith %}" 2)
                 ("{% with a = 1 %}x" 1)))
    (destructuring-bind (control line) row
      (let* ((source (format nil control))
             (c (handler-case (progn (tp:parse-template :jinja source :name "t") nil)
                  (tp:template-syntax-error (c) c))))
        (ok (and c (eql (tp:template-error-line c) line))
            (format nil "~S at line ~A, got ~A" source line
                    (and c (tp:template-error-line c))))))))

(deftest positions
  (testing "ops carry (:at line column) of their tag or first character"
    (let ((ir (tp:parse-template :jinja
                                 (format nil "ab~%  {{ x }}~%{% if y %}c{% endif %}{{ raise_exception('e') }}")
                                 :name "p")))
      (destructuring-bind (text value text2 if raise) (cddr ir)
        (ok (equal (car (last text)) '(:at 1 1)) "text")
        (ok (equal (car (last value)) '(:at 2 3)) "value")
        (ok (equal (car (last text2)) '(:at 2 10)) "text after value")
        (ok (equal (car (last if)) '(:at 3 1)) "if")
        (ok (equal (car (last (first (third if)))) '(:at 3 11)) "text in if")
        (ok (equal (car (last raise)) '(:at 3 23)) "raise_exception output"))))
  (testing "for and set"
    (let ((ir (tp:parse-template :jinja (format nil "{% for x in xs %}~%{% set y = x %}{% endfor %}"))))
      (destructuring-bind (for) (cddr ir)
        (ok (equal (car (last for)) '(:at 1 1)) "for")
        (ok (equal (car (last (first (third for)))) '(:at 1 18)) "text in for")
        (ok (equal (car (last (second (third for)))) '(:at 2 1)) "set")))))

(defun text-segments-of (source &optional (syntax :jinja))
  "Each (:text …) op of SOURCE's top-level body (and of an if's first branch)
with its segments: ((STRING SEGMENTS) …)."
  (multiple-value-bind (ir map) (tp:parse-template syntax source :name "s")
    (let ((out '()))
      (labels ((walk (ops)
                 (dolist (op ops)
                   (case (car op)
                     (:text (push (list (second op) (j:text-segments map op)) out))
                     (:if (walk (third op)))))))
        (walk (cddr ir)))
      (nreverse out))))

(deftest text-segments
  (testing "merged text keeps one segment per source run (#19)"
    (dolist (row `(("ab{# c~%d #}ef" (("abef" ((0 1 1) (2 2 5)))))
                   ("x{% raw %}y{% endraw %}z" (("xyz" ((0 1 1) (1 1 11) (2 1 24)))))
                   ("a  {#- c -#}  b" (("ab" ((0 1 1) (1 1 15)))))
                   ("{% if x %}a{# #}b{% endif %}" (("ab" ((0 1 11) (1 1 17)))))
                   ("{% if x %}~%  a{# c #}~%b{% endif %}" (("  ab" ((0 2 1) (3 3 1)))) :hf-chat)
                   ("ab~%  {{ x }}" ((,(format nil "ab~%  ") ((0 1 1)))))))
      (destructuring-bind (source expected &optional (syntax :jinja)) row
        (let ((got (text-segments-of (format nil source) syntax)))
          (ok (equal got expected) (format nil "~S: ~S" source got))))))
  (testing "the first segment is the op's (:at …)"
    (multiple-value-bind (ir map) (tp:parse-template :jinja (format nil "~%  a{# #}b"))
      (let ((op (third ir)))
        (ok (equal (first (j:text-segments map op)) (cons 0 (rest (car (last op)))))))))
  (testing "an op the map does not hold: its (:at …), or NIL"
    (let ((map (nth-value 1 (tp:parse-template :jinja "a"))))
      (ok (equal (j:text-segments map '(:text "q" (:at 4 2))) '((0 4 2))))
      (ok (null (j:text-segments map '(:value (:var "x") (:at 1 1)))))
      (ok (null (j:text-segments map '(:text "q")))))))
