(in-package #:template-backend-jinja/tests)

;;; 0.12.0 on template-protocol 0.13.0: #35, Python's operator rules on
;;; plain data, owned by the Jinja syntax (src/operators.lisp). Parity rows
;;; against Jinja 3.1.6: the corpus group expressions, "bools-as-ints" to
;;; "percent-mapping". Here: every preset, and no leak into another syntax.

(deftest python-operators-in-every-preset
  (dolist (mode +modes+)
    (dolist (syntax +presets+)
      (ok (equal (render-with mode syntax "{{ true + 1 }} {{ 1 == true }} {{ true * 3 }} {{ '%d' % 3 }} {{ '%(a)s' % d }}"
                              :context (tp:template-dict (list :d (tp:template-dict '(:a "x")))))
                 "2 True 3 3 x")
          (format nil "~(~A~) ~(~A~): bools as ints, str % any" mode syntax)))))

(deftest python-operators-stay-in-jinja
  (dolist (mode +modes+)
    (let ((tp:*template-compile-mode* mode))
      (ok (handler-case
              (progn (tp:render-template (tp:compile-template '((:value (:op "+" :true 1)))) nil)
                     nil)
            (tp:template-render-error () t))
          (format nil "~(~A~): Lisp syntax IR keeps the core rules (true + 1 is an error)" mode))
      (ok (equal (tp:render-template
                  (tp:compile-template '((:value (:op "==" 1 :true)))) nil)
                 "False")
          (format nil "~(~A~): Lisp syntax IR: 1 == true is false" mode)))))
