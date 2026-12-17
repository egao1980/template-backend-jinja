(in-package #:template-backend-jinja/tests)

;;; Findings of the 2026-12-17 review (cl-stack#892): template-backend-jinja
;;; #28 to #35. Jinja's outputs for the same cases are in the corpus
;;; (expressions, filters: the cases after the "2026-12-17 review" comment
;;; in tools/gen_corpus.py); these are the checks Jinja cannot show: the
;;; profile, limits, time and depth bounds.

(defun render-timed (source &rest args)
  "(values OUTCOME MILLISECONDS) of rendering SOURCE compiled (RENDER-WITH
:compile :jinja), OUTCOME as OUTCOME gives it, or (:limit KEY) for a
TEMPLATE-LIMIT-EXCEEDED."
  (let* ((start (get-internal-real-time))
         (outcome (handler-case (outcome (lambda () (apply #'render-with :compile :jinja source args)))
                    (tp:template-limit-exceeded (c) (list :limit (tp:template-error-limit c))))))
    (values outcome
            (round (* 1000 (- (get-internal-real-time) start)) internal-time-units-per-second))))

(defun render-error-type (thunk)
  "The type of the condition THUNK signals as an ERROR, or :OK."
  (handler-case (progn (funcall thunk) :ok)
    (error (c) (type-of c))))

;;; #28: map / select / reject / selectattr / rejectattr by name

(defvar *called* nil)

(defun unsafe-env ()
  (j:make-jinja-environment
   :cache nil
   :filters (list (list "secret" (lambda (x) (push :secret *called*) (format nil "S(~A)" x))))
   :tests (list (list "probe" (lambda (x) (declare (ignore x)) (push :probe *called*) t)))))

(deftest unsafe-entries-by-name-are-forbidden
  (dolist (mode +modes+)
    (dolist (source '("{{ ['a'] | map('secret') | list }}"
                      "{{ [7] | select('probe') | list }}"
                      "{{ [7] | reject('probe') | list }}"
                      "{{ [{'a': 7}] | selectattr('a', 'probe') | list }}"
                      "{{ [{'a': 7}] | rejectattr('a', 'probe') | list }}"))
      (let ((*called* '()))
        (ok (eq (render-error-type (lambda () (render-with mode :jinja source :env (unsafe-env))))
                'tp:template-forbidden-error)
            (format nil "~(~A~): ~A" mode source))
        (ok (null *called*) "the entry is not called"))))
  (testing "safe entries by name still work"
    (ok (equal (render-with :compile :jinja "{{ ['a'] | map('upper') | join }}{{ [1, 2] | select('odd') | list }}")
               "A[1]")))
  (testing "the trusted profile calls them"
    (let ((*called* '()))
      (ok (equal (render-with :compile :jinja "{{ ['a'] | map('secret') | join }}"
                              :env (j:make-jinja-environment
                                    :profile :trusted :cache nil
                                    :filters (list (list "secret" (lambda (x) (format nil "S(~A)" x))))))
                 "S(a)")))))

;;; #29, #30: time bounds of number parsing and round / int / unique

(deftest number-parsing-is-bounded
  (dolist (case '(("{{ '1e300000' | float }}" "inf")
                  ("{{ '-1e300000' | float }}" "-inf")
                  ("{{ '1e-300000' | float }}" "0.0")
                  ("{{ '1e-300000' | int }}" "0")
                  ("{{ '1e99999999999999999999' | float }}" "inf")
                  ("{{ 1e300000 }}" "inf")
                  ("{{ 1e-300000 }}" "0.0")
                  ("{{ 1.5 | round(300000) }}" "1.5")
                  ("{{ 1.5 | round(-300000) }}" "0.0")
                  ("{{ 1 | round(-300000) }}" "0")
                  ("{{ ('9' * 100000) | float }}" "inf")
                  ("{{ ('9' * 100000) | int }}" "0")))
    (destructuring-bind (source expected) case
      (multiple-value-bind (outcome ms) (render-timed source)
        (ok (equal outcome (list :expected expected)) (format nil "~A → ~S" source outcome))
        (ok (< ms 500) (format nil "~A in ~D ms" source ms))))))

(deftest integer-digits-limit
  (testing "int() of more digits than :integer-digits is Python's ValueError: the default"
    (ok (equal (render-timed "{{ ('9' * 5000) | int }}") '(:expected "0")))
    (ok (equal (render-timed "{{ ('9' * 4300) | int | string | length }}") '(:expected "4300")))
    (ok (equal (render-timed "{{ ('9' * 50) | int }}" :limits '(:integer-digits 20))
               '(:expected "100000000000000007629769841091887003294964970946560"))))
  (testing "a longer integer literal is refused at compile time, as Python's int()"
    (ok (eq (render-error-type (lambda () (tp:compile-template
                                          (format nil "{{ ~A }}" (make-string 4301 :initial-element #\9))
                                          :env (preset-env :jinja))))
            'tp:template-syntax-error))
    (ok (equal (render-with :compile :jinja (format nil "{{ ~A|string|length }}" (make-string 4300 :initial-element #\9)))
               "4300"))))

(deftest round-precision-is-bounded
  (dolist (case '(("{{ 1.5 | round(309, 'ceil') }}" "int too large to convert to float")
                  ("{{ 1.5 | round(-324, 'floor') }}" "division by zero")))
    (destructuring-bind (source message) case
      (multiple-value-bind (outcome ms) (render-timed source)
        (ok (and (eq (first outcome) :error) (search message (second outcome)))
            (format nil "~A → ~S" source outcome))
        (ok (< ms 500))))))

(deftest unique-is-linear
  (multiple-value-bind (outcome ms) (render-timed "{{ range(100000) | unique | list | length }}")
    (ok (equal outcome '(:expected "100000")))
    (ok (< ms 1000) (format nil "~D ms" ms))))

;;; #31: :value-size of tojson and format

(deftest json-and-format-sizes-are-limited
  (dolist (source '("{{ range(100) | list | tojson(indent=900) | length }}"
                    "{{ [[[[1]]]] | tojson(indent='abcdefghij' * 90) | length }}"
                    "{{ '%2000s' | format(1) | length }}"
                    "{{ '%.2000f' | format(1) | length }}"))
    (ok (every-hit-p (limit-hit source :limits '(:value-size 1000)) '(:value-size 1000)) source))
  (dolist (mode +modes+)
    (let ((c (first-condition
              (lambda ()
                (render-with mode :hf-chat "{{ d | tojson(separators=(',' * 900, ':')) | length }}"
                                  :limits '(:value-size 1000) :context (ctx "d" (vector 1 2 3))))
              'tp:template-limit-exceeded)))
      (ok (and c (eq (tp:template-error-limit c) :value-size))
          (format nil "~(~A~): transformers' tojson separators" mode))))
  (ok (equal (render-with :compile :jinja "{{ range(10) | list | tojson(indent=2) | length }}"
                          :limits '(:value-size 1000))
             "52")
      "under the limit"))

;;; #32: cycles and depth when printing and encoding

(deftest deep-values-are-bounded
  (dolist (source '("{% set ns = namespace(x=1) %}{% for i in range(3000) %}{% set ns.x = namespace(y=ns.x) %}{% endfor %}{{ ns }}"
                    "{% set ns = namespace(x=1) %}{% for i in range(3000) %}{% set ns.x = [ns.x] %}{% endfor %}{{ ns.x }}"
                    "{% set ns = namespace(x=1) %}{% for i in range(3000) %}{% set ns.x = {'y': ns.x} %}{% endfor %}{{ ns.x | tojson }}"))
    (dolist (mode +modes+)
      (let ((outcome (outcome (lambda () (render-with mode :jinja source)))))
        (ok (and (eq (first outcome) :error) (search "maximum recursion depth" (second outcome)))
            (format nil "~(~A~): ~S" mode outcome)))))
  (testing "the trusted profile too, and :hf-chat"
    (ok (equal (render-with :compile :hf-chat "{% set ns = namespace() %}{% set ns.x = ns %}{{ ns }}")
               "<Namespace {'x': <Namespace {...}>}>"))
    (ok (equal (render-with :compile :jinja "{% set ns = namespace() %}{% set ns.x = ns %}{{ ns }}"
                            :env (j:make-jinja-environment :profile :trusted :cache nil))
               "<Namespace {'x': <Namespace {...}>}>"))))

;;; #33: keywords in the data are values

(deftest keywords-in-data-are-values
  (dolist (mode +modes+)
    (dolist (d (list (tp:template-dict '(:name "Ada"))
                     (let ((h (make-hash-table :test 'equal))) (setf (gethash :name h) "Ada") h)))
      (ok (equal (render-with mode :jinja "{% for k in d %}[{{ k }}|{{ k | upper }}|{{ k | replace('a', 'A') }}]{% endfor %}"
                              :context (ctx "d" d))
                 "[name|NAME|nAme]")
          (format nil "~(~A~): for over ~(~A~)" mode (type-of d))))
    (ok (equal (render-with mode :jinja "{{ xs | first | upper }} {{ xs | join(',') }} {{ xs | sort | join(',') }} {{ xs | map('upper') | join }}"
                            :context (ctx "xs" (vector :b :a)))
               "B b,a a,b BA")
        (format nil "~(~A~): a vector of keywords" mode))
    (ok (equal (render-with mode :jinja "{{ [3, 1] | sort(reverse=true) }} {{ 'a,b,c'.split(',', maxsplit=1) }}")
               "[3, 1] ['a', 'b,c']")
        (format nil "~(~A~): keyword arguments still bind" mode))
    (ok (eq (render-error-type (lambda () (render-with mode :jinja "{{ [3, 1] | sort(Reverse=true) }}")))
            'tp:template-render-error)
        (format nil "~(~A~): keyword names are case-sensitive, as in Python" mode))))

;;; #34: the parser's nesting

(defun nested-source (depth open close &optional (inner "1"))
  (with-output-to-string (s)
    (dotimes (i depth) (write-string open s))
    (write-string inner s)
    (dotimes (i depth) (write-string close s))))

(deftest parser-nesting-is-limited
  (dolist (source (list (format nil "{{ ~A }}" (nested-source 20000 "(" ")"))
                        (format nil "{{ ~A }}" (nested-source 20000 "[" "]"))
                        (format nil "{{ ~A }}" (nested-source 20000 "{'a': " "}"))
                        (format nil "{{ ~A }}" (nested-source 20000 "- " ""))
                        (format nil "{{ ~A }}" (nested-source 30000 "not " ""))
                        (format nil "{{ 1~A }}" (nested-source 20000 "" " if 0 else 1" ""))
                        (nested-source 20000 "{% if 1 %}" "{% endif %}" "x")
                        (format nil "{% if 0 %}~A{% endif %}" (nested-source 20000 "{% elif 0 %}" "" ""))))
    (let ((c (first-condition (lambda () (tp:compile-template source :env (preset-env :jinja)))
                              'tp:template-syntax-error)))
      (ok (and c (search "nested deeper than" (tp:template-error-message c)))
          (subseq source 0 (min 30 (length source))))))
  (testing "depth under the limit compiles"
    (ok (equal (render-with :compile :jinja (format nil "{{ ~A }}" (nested-source 200 "(" ")"))) "1"))
    (ok (equal (render-with :compile :jinja (nested-source 100 "{% if 1 %}" "{% endif %}" "x")) "x"))))
