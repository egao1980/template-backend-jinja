(in-package #:template-backend-jinja/tests)

;;; Default limits of the untrusted environments (environment.lisp, LIMITS;
;;; template-backend-jinja#4). Every case runs compiled and interpreted, in
;;; both presets, under the defaults unless it says otherwise. The corpora
;;; (corpus-test, chat-test) render under the same defaults.

(defparameter +presets+ '(:jinja :hf-chat))

(defun preset-env (syntax &rest args)
  (apply (if (eq syntax :hf-chat) #'j:make-hf-chat-environment #'j:make-jinja-environment)
         :cache nil args))

(defun render-with (mode syntax source &key env limits context)
  (let ((tp:*template-compile-mode* mode))
    (apply #'tp:render-template
           (tp:compile-template source :syntax syntax :env (or env (preset-env syntax)))
           context
           (and limits (list :limits limits)))))

(defun first-condition (thunk type)
  "The first condition of TYPE THUNK signals (unwinding), or NIL; another
error is NIL too, so the assertions after it still run."
  (handler-case
      (block nil
        (handler-bind ((condition (lambda (c) (when (typep c type) (return c)))))
          (funcall thunk)
          nil))
    (error () nil)))

(defun limit-hit (source &rest args)
  "For each preset and mode: the TEMPLATE-LIMIT-EXCEEDED rendering SOURCE
signals, as (limit value) or NIL."
  (loop for syntax in +presets+
        append (loop for mode in +modes+
                     collect (let ((c (first-condition
                                       (lambda () (apply #'render-with mode syntax source args))
                                       'tp:template-limit-exceeded)))
                               (and c (list (tp:template-error-limit c)
                                            (tp:template-error-limit-value c)))))))

(defun every-hit-p (hits expected)
  (every (lambda (h) (equal h expected)) hits))

(defparameter +untrusted-sources+
  '(("nested loops (10^10 iterations)"
     "{% for i in range(100000) %}{% for j in range(100000) %}{% endfor %}{% endfor %}"
     (:loop-iterations 100000))
    ("endless macro recursion"
     "{% macro f(n) %}{{ f(n + 1) }}{% endmacro %}{{ f(0) }}"
     (:recursion 64))
    ("recursion through a call block"
     "{% macro f() %}{% call f() %}x{% endcall %}{% endmacro %}{{ f() }}"
     (:recursion 64))
    ("string repetition"
     "{{ 'a' * 10 ** 9 }}"
     (:value-size 16000000))
    ("doubling a string in a loop"
     "{% set ns = namespace(s='ab') %}{% for i in range(40) %}{% set ns.s = ns.s ~ ns.s %}{% endfor %}{{ ns.s | length }}"
     (:value-size 16000000))
    ("doubling a list in a loop"
     "{% set ns = namespace(s=[1]) %}{% for i in range(40) %}{% set ns.s = ns.s + ns.s %}{% endfor %}{{ ns.s | length }}"
     (:value-size 16000000))
    ("huge power"
     "{{ 10 ** (10 ** 10) }}"
     (:integer-digits 4300))
    ("squaring in a loop"
     "{% set ns = namespace(n=10) %}{% for i in range(40) %}{% set ns.n = ns.n * ns.n %}{% endfor %}{{ ns.n > 0 }}"
     (:integer-digits 4300))
    ("output flood"
     "{% for i in range(100000) %}{{ 'x' * 1000 }}{% endfor %}"
     (:output-size 16000000))
    ("join of a huge separator"
     "{{ range(100000) | join('x' * 1000) | length }}"
     (:value-size 16000000))
    ("str.join"
     "{{ ('x' * 1000).join(range(100000) | map('string')) | length }}"
     (:value-size 16000000))
    ("indent width"
     "{{ 'a\nb' | indent(10 ** 9) | length }}"
     (:value-size 16000000))
    ("replace with an empty needle"
     "{{ ('a' * 100000).replace('', 'x' * 1000) | length }}"
     (:value-size 16000000))
    ("replace filter"
     "{{ ('a' * 100000) | replace('a', 'x' * 1000) | length }}"
     (:value-size 16000000))
    ("tojson indent"
     "{{ [[1]] | tojson(indent=10 ** 9) | length }}"
     (:value-size 16000000)))
  "(description source (limit value)): each stops under the defaults.")

(deftest untrusted-templates-stop-under-the-defaults
  (dolist (case +untrusted-sources+)
    (destructuring-bind (description source expected) case
      (ok (every-hit-p (limit-hit source) expected)
          (format nil "~A: ~S" description expected)))))

(deftest self-include-stops-under-the-defaults
  (testing "a template including itself hits :include-depth, not the control stack"
    (dolist (syntax +presets+)
      (dolist (mode +modes+)
        (let* ((env (preset-env syntax :loader (tp:make-string-loader
                                                '(("self" . "x{% include 'self' %}")))))
               (c (first-condition (lambda () (render-with mode syntax "{% include 'self' %}"
                                                           :env env))
                                   'tp:template-limit-exceeded)))
          (ok (and c (eq (tp:template-error-limit c) :include-depth)
                   (eql (tp:template-error-limit-value c) 64))
              (format nil "~(~A ~A~)" syntax mode)))))))

(deftest sum-concatenation-is-limited
  ;; sum's start must be a list to concatenate lists (Python's sum).
  (ok (every-hit-p (limit-hit "{{ [range(100000), range(100000)] | sum(start=[]) | length }}"
                              :env nil :limits '(:value-size 150000))
                   '(:value-size 150000))))

(deftest huge-range-is-a-render-error
  (dolist (syntax +presets+)
    (dolist (mode +modes+)
      (ok (equal (render-with mode syntax "{{ range(100000) | length }}") "100000")
          (format nil "~(~A ~A~): MAX_RANGE items" syntax mode))
      (let ((c (first-condition (lambda () (render-with mode syntax "{{ range(10 ** 6) | length }}"))
                                'tp:template-render-error)))
        (ok (and c (search "Range too big" (tp:template-error-message c)))
            (format nil "~(~A ~A~): Jinja's sandbox OverflowError" syntax mode))))))

(deftest continue-lifts-a-limit
  (dolist (syntax +presets+)
    (dolist (mode +modes+)
      (let ((signals 0))
        (ok (equal (handler-bind ((tp:template-limit-exceeded
                                    (lambda (c) (declare (ignore c)) (incf signals) (continue))))
                     (render-with mode syntax
                                  "{% for i in range(15) %}x{% endfor %}{{ 'y' * 3 }}"
                                  :env (preset-env syntax :limits '(:loop-iterations 10
                                                                    :value-size 2))))
                   "xxxxxxxxxxxxxxxyyy")
            (format nil "~(~A ~A~): CONTINUE renders the rest" syntax mode))
        (ok (= signals 2)
            (format nil "~(~A ~A~): once per limit, for the rest of the render" syntax mode))))))

(deftest overriding-the-defaults
  (testing "the defaults"
    (dolist (syntax +presets+)
      (ok (equal (tp:environment-limits (preset-env syntax)) j:*default-limits*)
          (format nil "~(~A~)" syntax))))
  (testing "per environment, key by key"
    (let ((env (j:make-hf-chat-environment :limits '(:loop-iterations 5))))
      (ok (eql (getf (tp:environment-limits env) :loop-iterations) 5))
      (ok (eql (getf (tp:environment-limits env) :recursion) 64) "the other keys stay")
      (ok (every-hit-p (limit-hit "{% for i in range(6) %}{% endfor %}"
                                  :limits '(:loop-iterations 5))
                       '(:loop-iterations 5)))
      (ok (equal (render-with :compile :hf-chat "{% for i in range(10) %}{% endfor %}ok"
                              :env (j:make-hf-chat-environment :limits '(:loop-iterations 500000)))
                 "ok")
          "raised")))
  (testing "per render"
    (dolist (mode +modes+)
      (let ((tp:*template-compile-mode* mode))
        (ok (equal (j:render-chat-template
                    "{% for m in messages %}{{ m.content }}{% endfor %}"
                    (vector (ctx "role" "user" "content" "hi") (ctx "role" "user" "content" "yo")))
                   "hiyo")
            (format nil "~(~A~): defaults" mode))
        (ok (first-condition
             (lambda ()
               (j:render-chat-template
                "{% for m in messages %}{{ m.content }}{% endfor %}"
                (vector (ctx "role" "user" "content" "hi") (ctx "role" "user" "content" "yo"))
                :limits '(:loop-iterations 1)))
             'tp:template-limit-exceeded)
            (format nil "~(~A~): render-chat-template :limits" mode)))))
  (testing "no limit needs the trusted profile"
    (ok (signals (j:make-jinja-environment :limits '(:output-size nil)) 'type-error)
        "an untrusted NIL limit is refused")
    (ok (signals (j:render-chat-template "x" #() :limits '(:recursion nil)) 'type-error)
        "per render too")
    (let ((env (j:make-jinja-environment :profile :trusted)))
      (ok (null (tp:environment-limits env)) "a trusted environment gets no defaults")
      (ok (equal (tp:environment-limits
                  (j:make-jinja-environment :profile :trusted :limits '(:value-size 50)))
                 '(:value-size 50))
          "only its own limits")
      (ok (equal (tp:environment-limits
                 (j:make-jinja-environment :profile :trusted :limits '(:output-size nil)))
                 '(:output-size nil))
          "a trusted NIL"))))
