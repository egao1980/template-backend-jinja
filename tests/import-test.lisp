(in-package #:template-backend-jinja/tests)

;;; Imports, macro values and computed extends (#11; template-protocol 0.5.0).
;;; Lowering tables (parser.lisp, IMPORTS), the syntax errors, and what the
;;; corpus cannot hold: a list in extends (Jinja 3.1.6 fails on it) and the
;;; restarts of a missing import.

(deftest imports-lowering
  (check-table
   `(("{% import 'forms' as f %}" ((:set "f" (:import "forms"))))
     ("{% import 'forms' as f with context %}" ((:set "f" (:import "forms" :with-context t))))
     ("{% import 'forms' as f without context %}" ((:set "f" (:import "forms"))))
     ("{% import n as f %}" ((:set "f" (:import ,(v "n")))))
     ("{% import 'forms' as f %}{{ f.input('u') }}"
      ((:set "f" (:import "forms")) (:call (:get ,(v "f") "input") ("u"))))
     ("{% import 'forms' as f %}{{ f.input('u') | upper }}"
      ((:set "f" (:import "forms"))
       (:value ,(s `(:filter "upper" (:call-expr (:get ,(v "f") "input") ("u")))))))
     ("{% import 'forms' as f %}{{ f.title.upper() }}"
      ((:set "f" (:import "forms")) (:value ,(s `(:method (:get ,(v "f") "title") "upper")))))
     ("{% import 'forms' as f %}{% call f.dialog('t') %}B{% endcall %}"
      ((:set "f" (:import "forms"))
       (:call (:get ,(v "f") "dialog") ("t") :caller ((:text "B")))))
     ("{% from 'forms' import input as i, dialog %}"
      ((:set " m1" (:import "forms"))
       (:set "i" (:get ,(v " m1") "input"))
       (:set "dialog" (:get ,(v " m1") "dialog"))))
     ("{% from 'a' import x with context %}{% from 'b' import y %}"
      ((:set " m1" (:import "a" :with-context t))
       (:set "x" (:get ,(v " m1") "x"))
       (:set " m2" (:import "b"))
       (:set "y" (:get ,(v " m2") "y"))))
     ("{% from 'forms' import input as i %}{{ i('x') }}"
      ((:set " m1" (:import "forms"))
       (:set "i" (:get ,(v " m1") "input"))
       (:call ,(v "i") ("x"))))
     ("{% macro m() %}{{ i('x') }}{% endmacro %}{% from 'forms' import input as i %}"
      ((:set " m1" (:import "forms"))
       (:set "i" (:get ,(v " m1") "input"))))
     ("{% macro m() %}M{% endmacro %}{% set f = m %}{{ f() }}"
      ((:set "f" (:macro "m")) (:call ,(v "f") ())))
     ("{% macro t(f, x) %}{{ f(x) }}{% endmacro %}" ())
     ("{% for g in gs %}{{ g(1) }}{% endfor %}"
      ((:for ("g" ,(v "gs")) ((:call ,(v "g") (1))))))
     ("{{ ms[0]() }}" ((:call (:get ,(v "ms") 0) ())))
     ("{{ g(1) }}" ((:value ,(s '(:call-name "g" (1))))))
     ("{% extends layout %}" ((:include ,(v "layout"))))
     ("{% extends ['a', 'b'] %}{% block t %}T{% endblock %}"
      ((:include (:list "a" "b") :blocks (("t" (:text "T"))))))
     ("{% set l = 'p' %}{% extends l %}" ((:set "l" "p") (:include ,(v "l"))))))
  (testing "a macro parameter called in the macro body"
    (ok (equal (parse "{% macro t(f, x) %}{{ f(x) }}{% endmacro %}")
               `(:template (:syntax :jinja
                            :macros (("t" ("f" "x") (:call ,(v "f") (,(v "x")))))))))))

(deftest imports-syntax-errors
  (dolist (row `(("{% import 'f' %}" 1 15)
                 ("{% import 'f' as %}" 1 18)
                 (,(format nil "x~%{% from 'f' import _p %}") 2 20)
                 ("{% from 'f' import %}" 1 20)
                 ("{% from 'f' import a, %}" 1 23)
                 ("{% from 'f' %}" 1 13)))
    (destructuring-bind (source line column) row
      (let ((c (handler-case (progn (tp:parse-template :jinja source :name "t") nil)
                 (tp:template-syntax-error (c) c))))
        (ok (and c (eql (tp:template-error-line c) line)
                 (eql (tp:template-error-column c) column))
            (format nil "~S at ~A:~A, got ~A" source line column
                    (and c (list (tp:template-error-line c) (tp:template-error-column c)))))))))

(defparameter +import-templates+
  '(("base.html" . "<title>{% block title %}Site{% endblock %}</title>")
    ("forms" . "{% macro input(n) %}<input name={{ n }}>{% endmacro %}")))

(deftest extends-a-list
  (dolist (mode +modes+)
    (ok (equal (render-in mode "{% extends ['missing', 'base.html'] %}{% block title %}L{% endblock %}"
                          nil :templates +import-templates+)
               "<title>L</title>")
        (format nil "first name the loader has (~(~A~))" mode))
    (ok (equal (outcome (lambda ()
                          (render-in mode "{% extends names %}" (ctx "names" #("m1" "m2"))
                                     :templates +import-templates+)))
               '(:not-found "m1"))
        (format nil "none found (~(~A~))" mode))))

(deftest import-missing-restarts
  (dolist (mode +modes+)
    (ok (equal (handler-bind ((tp:template-not-found
                                (lambda (c)
                                  (declare (ignore c))
                                  (use-value "{% macro input(n) %}[{{ n }}]{% endmacro %}"))))
                 (render-in mode "{% import 'nope' as f %}{{ f.input('a') }}" nil
                            :templates +import-templates+))
               "[a]")
        (format nil "use-value supplies the source (~(~A~))" mode))
    (ok (equal (handler-bind ((tp:template-not-found
                                (lambda (c) (declare (ignore c)) (continue))))
                 (render-in mode "a{% import 'nope' as f %}[{{ f is defined }}]b" nil
                            :templates +import-templates+))
               "a[False]b")
        (format nil "continue: the module is undefined (~(~A~))" mode))))

(deftest calling-a-non-macro
  (dolist (mode +modes+)
    (ok (eq (first (outcome (lambda ()
                              (render-in mode "{% set x = 1 %}{{ x() }}" nil))))
            :error)
        (format nil "a number is not callable (~(~A~))" mode))
    ;; Jinja: calling an undefined raises UndefinedError (template-protocol#27).
    (ok (equal (outcome (lambda ()
                          (render-in mode "{% import 'forms' as f %}{{ f.nope() }}" nil
                                     :templates +import-templates+)))
               '(:undefined-error "nope"))
        (format nil "a missing export is undefined (~(~A~))" mode))))
