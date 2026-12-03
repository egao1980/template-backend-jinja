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

(defun e (source)
  "The lowered expression of {{ SOURCE }} (the argument of its :value op)."
  (let ((ops (body (format nil "{{ ~A }}" source))))
    (if (and (= (length ops) 1) (eq (car (first ops)) :value))
        (second (first ops))
        (list :unexpected ops))))

(defun check-expressions (table)
  (dolist (row table)
    (destructuring-bind (source expected) row
      (let ((got (handler-case (e source)
                   (error (c) (list :error (princ-to-string c))))))
        (ok (equal got expected)
            (format nil "{{ ~A }}~%  expected ~S~%  got      ~S" source expected got))))))

(deftest text-and-whitespace
  (check-table
   `(("Hello" ((:text "Hello")))
     ("" ())
     ("a\n" ((:text "a")))
     ("a\n\n" ((:text "a\n")))
     ("a\r\nb" ((:text "a\nb")))
     ("a{# c #}b" ((:text "ab")))
     ("a {# c #} b" ((:text "a  b")))
     ("a {{- x -}} b" ((:text "a") (:value ,(s (v "x"))) (:text "b")))
     ("a \n {%- if x -%} \n b {%- endif %}" ((:text "a") (:if ,(v "x") ((:text "b")))))
     ("{% raw %}{{ x }}{% endraw %}" ((:text "{{ x }}")))
     ("<{% raw %}{%{% endraw %}>" ((:text "<{%>")))
     ("{% if x %}\nyes\n{% endif %}" ((:if ,(v "x") ((:text "\nyes\n")))))
     ("{% if x %}\n  a\n{% endif %}\n" ((:if ,(v "x") ((:text "  a\n")))) :hf-chat)
     ("  {% if x %}a{% endif %}" ((:if ,(v "x") ((:text "a")))) :hf-chat)
     ("x  {% if y %}a{% endif %}" ((:text "x  ") (:if ,(v "y") ((:text "a")))) :hf-chat)
     ("  {%+ if x %}a{% endif %}" ((:text "  ") (:if ,(v "x") ((:text "a")))) :hf-chat)
     ("{% if x +%}\na{% endif %}" ((:if ,(v "x") ((:text "\na")))) :hf-chat)
     ("{# c #}\nb" ((:text "b")) :hf-chat)
     ("{{ x }}\nb" ((:value ,(s (v "x"))) (:text "\nb")) :hf-chat))))

(deftest trailing-newline-option
  (ok (equal (body "a\n" (make-instance 'j:jinja-syntax :keep-trailing-newline t))
             '((:text "a\n"))))
  (ok (equal (body "{% if x %}\na{% endif %}" (make-instance 'j:jinja-syntax :trim-blocks t))
             `((:if ,(v "x") ((:text "a"))))))
  (ok (equal (body "  {% if x %}a{% endif %}" (make-instance 'j:jinja-syntax :lstrip-blocks t))
             `((:if ,(v "x") ((:text "a")))))))

(deftest output
  (check-table
   `(("{{ x }}" ((:value ,(s (v "x")))))
     ("{{ 'lit' }}" ((:value "lit")))
     ("a{{ x }}b" ((:text "a") (:value ,(s (v "x"))) (:text "b")))
     ("{{ raise_exception('bad') }}" ((:raise "bad")))
     ("{{ raise_exception('bad: ' ~ x) }}" ((:raise (:op "~" "bad: " ,(s (v "x")))))))))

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
     ("(1, 2)" ,(s '(:list 1 2)))
     ("(1,)" ,(s '(:list 1)))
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
     ("s.startswith(('a', 'b'))" ,(s `(:method ,(v "s") "startswith" (:list "a" "b"))))
     ("x.y(1)[0]" ,(s `(:get (:method ,(v "x") "y" 1) 0)))
     ("c.split('</think>')[-1].lstrip('\\n')"
      ,(s `(:method (:get (:method ,(v "c") "split" "</think>") -1) "lstrip" ,(string #\Newline))))
     ("d.items()" ,(s `(:method ,(v "d") "items")))
     ("d.get('k', none)" ,(s `(:method ,(v "d") "get" "k" :none))))))

(deftest globals
  (check-expressions
   `(("range(3)" ,(s '(:global "range" 3)))
     ("range(1, n)" ,(s `(:global "range" 1 ,(v "n"))))
     ("strftime_now('%Y-%m-%d')" ,(s '(:global "strftime_now" "%Y-%m-%d")))
     ("namespace()" ,(s '(:global "namespace")))
     ("namespace(found=false, n=x)"
      ,(s `(:global "namespace" (:dict ("found" :false) ("n" ,(v "x"))))))
     ("namespace(d, a=1)" ,(s `(:global "namespace" ,(v "d") (:dict ("a" 1)))))
     ("dict(a=1)" ,(s '(:global "dict" (:dict ("a" 1)))))
     ("x if ok else raise_exception('no')"
      ,(s `(:cond ,(v "ok") ,(v "x") (:global "raise_exception" "no"))))
     ("unknown(1)" ,(s '(:global "unknown" 1))))))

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
      ((:for ("x" ,(v "xs")) ((:if ,(v "x") ((:break))) (:continue))))))))

(deftest generation-tag
  (check-table
   `(("{% generation %}a{{ x }}{% endgeneration %}b"
      ((:text "a") (:value ,(s (v "x"))) (:text "b")) :hf-chat)))
  (ok (signals (tp:parse-template :jinja "{% generation %}a{% endgeneration %}")
               'tp:template-syntax-error)))

(deftest set-statements
  (check-table
   `(("{% set x = 1 %}{{ x }}" ((:let (("x" 1)) (:value ,(s (v "x"))))))
     ("a{% set x = 1 %}" ((:text "a") (:let (("x" 1)))))
     ("{% set x = 1 %}{% set y = x %}{{ y }}"
      ((:let (("x" 1)) (:let (("y" ,(v "x"))) (:value ,(s (v "y")))))))
     ("{% for i in xs %}{% set y = i %}{{ y }}{% endfor %}{{ y }}"
      ((:for ("i" ,(v "xs")) ((:let (("y" ,(v "i"))) (:value ,(s (v "y"))))))
       (:value ,(s (v "y")))))
     ("{% set ns.a = 1 %}" (,(stmt `(:method ,(v "ns") "jinja:set" "a" 1))))
     ("{% set ns = namespace(n=0) %}{% set ns.n = ns.n + 1 %}{{ ns.n }}"
      ((:let (("ns" (:global "namespace" (:dict ("n" 0)))))
         ,(stmt `(:method ,(v "ns") "jinja:set" "n" (:op "+" (:get ,(v "ns") "n") 1)))
         (:value ,(s `(:get ,(v "ns") "n"))))))
     ("{% if c %}{% set ns.a = 1 %}{% endif %}"
      ((:if ,(v "c") (,(stmt `(:method ,(v "ns") "jinja:set" "a" 1)))))))))

(defun cell (name) (format nil "jinja:set:~A" name))

(defun cell-binding (name)
  `(,(cell name) (:global "namespace" (:dict ("value" ,(v name))))))

(defun cell-set (name expr &rest rest)
  `(:let ((,name ,expr))
     ,(stmt `(:method ,(v (cell name)) "jinja:set" "value" ,(v name)))
     ,@rest))

(defun cell-read (name)
  `(,name (:get ,(v (cell name)) "value")))

(deftest conditional-assignment
  (check-table
   `(("{% if c %}{% set x = 1 %}{% endif %}{{ x }}"
      ((:let (,(cell-binding "x"))
         (:if ,(v "c") (,(cell-set "x" 1)))
         (:let (,(cell-read "x")) (:value ,(s (v "x")))))))
     ("{% if c %}{% set x = 1 %}{% else %}{% set x = 2 %}{% endif %}"
      ((:let (,(cell-binding "x"))
         (:if ,(v "c") (,(cell-set "x" 1)) (,(cell-set "x" 2)))
         (:let (,(cell-read "x"))))))
     ("{% if c %}{% set x = 1 %}{{ x }}{% endif %}"
      ((:let (,(cell-binding "x"))
         (:if ,(v "c") (,(cell-set "x" 1 `(:value ,(s (v "x"))))))
         (:let (,(cell-read "x"))))))
     ("{% if a %}{% set x = 1 %}{% set y = 2 %}{% elif b %}{% set y = 3 %}{% endif %}{{ x }}{{ y }}"
      ((:let (,(cell-binding "x") ,(cell-binding "y"))
         (:if ,(v "a") (,(cell-set "x" 1 (cell-set "y" 2)))
              ((:if ,(v "b") (,(cell-set "y" 3)))))
         (:let (,(cell-read "x") ,(cell-read "y"))
           (:value ,(s (v "x"))) (:value ,(s (v "y")))))))
     ("{% if a %}{% if b %}{% set x = 1 %}{% endif %}{% endif %}"
      ((:let (,(cell-binding "x"))
         (:if ,(v "a") ((:if ,(v "b") (,(cell-set "x" 1)))))
         (:let (,(cell-read "x"))))))
     ("{% for i in xs %}{% if i %}{% set y = i %}{% endif %}{{ y }}{% endfor %}"
      ((:for ("i" ,(v "xs"))
             ((:let (,(cell-binding "y"))
                (:if ,(v "i") (,(cell-set "y" (v "i"))))
                (:let (,(cell-read "y")) (:value ,(s (v "y"))))))))))))

(defun write-to (target x)
  (stmt `(:method ,(v target) "jinja:write" ,x)))

(defun buffer-string (n)
  `(:method ,(v (buf n)) "jinja:string"))

(deftest block-set
  (check-table
   `(("{% set x %}a{{ y }}{% endset %}{{ x }}"
      ((:let ((,(buf 1) (:global "jinja:buffer")))
         ,(write-to (buf 1) "a")
         ,(write-to (buf 1) (s (v "y")))
         (:let (("x" ,(buffer-string 1))) (:value ,(s (v "x")))))))
     ("{% set x | upper %}a{% endset %}"
      ((:let ((,(buf 1) (:global "jinja:buffer")))
         ,(write-to (buf 1) "a")
         (:let (("x" (:filter "upper" ,(buffer-string 1))))))))
     ("{% set x %}{% for i in xs %}{{ i }}{% endfor %}{% endset %}"
      ((:let ((,(buf 1) (:global "jinja:buffer")))
         (:for ("i" ,(v "xs")) (,(write-to (buf 1) (s (v "i")))))
         (:let (("x" ,(buffer-string 1)))))))
     ("{% set a %}<{% set b %}in{% endset %}{{ b }}>{% endset %}"
      ((:let ((,(buf 1) (:global "jinja:buffer")))
         ,(write-to (buf 1) "<")
         (:let ((,(buf 2) (:global "jinja:buffer")))
           ,(write-to (buf 2) "in")
           (:let (("b" ,(buffer-string 2)))
             ,(write-to (buf 1) (s (v "b")))
             ,(write-to (buf 1) ">")))
         (:let (("a" ,(buffer-string 1))))))))))

(defun call-macro (name n &rest args)
  `(:call ,name (,@args (:kw "jinja:out" ,(v (buf n))))))

(defun new-buffers (&rest ns)
  (mapcar (lambda (n) `(,(buf n) (:global "jinja:buffer"))) ns))

(deftest macros
  (check-table
   `(("{% macro f() %}F{% endmacro %}" ())
     ("{% macro f() %}F{% endmacro %}{{ f() }}"
      ((:let ,(new-buffers 1)
         ,(call-macro "f" 1)
         (:value ,(s (buffer-string 1))))))
     ("{% macro f(x) %}{% endmacro %}{{ f(1) | trim }}"
      ((:let ,(new-buffers 1)
         ,(call-macro "f" 1 1)
         (:value ,(s `(:filter "trim" ,(buffer-string 1)))))))
     ("{% macro f(x) %}{% endmacro %}{% set y = f(a=1) %}{{ y }}"
      ((:let ,(new-buffers 1)
         ,(call-macro "f" 1 '(:kw "a" 1))
         (:let (("y" ,(buffer-string 1))) (:value ,(s (v "y")))))))
     ("{% macro f(x) %}{% endmacro %}{{ f(1) ~ f(2) }}"
      ((:let ,(new-buffers 1 2)
         ,(call-macro "f" 1 1)
         ,(call-macro "f" 2 2)
         (:value ,(s `(:op "~" ,(s (buffer-string 1)) ,(s (buffer-string 2))))))))
     ("{% macro f(x) %}{% endmacro %}{{ f(f(1)) }}"
      ((:let ,(new-buffers 1 2)
         ,(call-macro "f" 2 1)
         ,(call-macro "f" 1 (buffer-string 2))
         (:value ,(s (buffer-string 1))))))
     ("{% macro f() %}{% endmacro %}{% if f().endswith('x') %}y{% endif %}"
      ((:let ,(new-buffers 1)
         ,(call-macro "f" 1)
         (:if (:method ,(buffer-string 1) "endswith" "x") ((:text "y"))))))))
  (testing "the header"
    (ok (equal (parse "{% macro f(a, b='B', c=1 + 1) %}<{{ a }}>{% endmacro %}")
               `(:template (:syntax :jinja
                            :macros (("f" ("a" ("b" "B") ("c" (:op "+" 1 1)) "jinja:out")
                                          ,(write-to "jinja:out" "<")
                                          ,(write-to "jinja:out" (s (v "a")))
                                          ,(write-to "jinja:out" ">")))))))
    (ok (equal (parse "{% macro a() %}A{% endmacro %}{% macro b() %}{{ a() }}{% endmacro %}")
               `(:template (:syntax :jinja
                            :macros (("a" ("jinja:out") ,(write-to "jinja:out" "A"))
                                     ("b" ("jinja:out")
                                      (:let ,(new-buffers 1)
                                        ,(call-macro "a" 1)
                                        ,(write-to "jinja:out" (s (buffer-string 1))))))))))
    (ok (equal (parse "{% macro w() %}[{{ caller() }}]{% endmacro %}")
               `(:template (:syntax :jinja
                            :macros (("w" ("jinja:out")
                                          ,(write-to "jinja:out" "[")
                                          (:call "caller" ())
                                          ,(write-to "jinja:out" "]")))))))
    (ok (equal (parse "{% macro f(x) %}{% if x %}{% set y = x %}{% endif %}{{ y }}{% endmacro %}")
               `(:template (:syntax :jinja
                            :macros (("f" ("x" "jinja:out")
                                          (:let (,(cell-binding "y"))
                                            (:if ,(v "x") (,(cell-set "y" (v "x"))))
                                            (:let (,(cell-read "y"))
                                              ,(write-to "jinja:out" (s (v "y"))))))))))))
  (testing "call blocks"
    (ok (equal (body "{% macro w() %}{% endmacro %}{% call w() %}in {{ x }}{% endcall %}")
               `((:let ,(new-buffers 1)
                   (:call "w" ((:kw "jinja:out" ,(v (buf 1))))
                          :caller (,(write-to (buf 1) "in ")
                                   ,(write-to (buf 1) (s (v "x")))))
                   (:value ,(s (buffer-string 1)))))))))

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
        (ok (equal (car (last raise)) '(:at 3 23)) "raise"))))
  (testing "for and set"
    (let ((ir (tp:parse-template :jinja (format nil "{% for x in xs %}~%{% set y = x %}{% endfor %}"))))
      (destructuring-bind (for) (cddr ir)
        (ok (equal (car (last for)) '(:at 1 1)) "for")
        (ok (equal (car (last (first (third for)))) '(:at 1 18)) "text in for")
        (ok (equal (car (last (second (third for)))) '(:at 2 1)) "set")))))
