(in-package #:template-backend-jinja/tests)

;;; 0.11.0 on template-protocol 0.12.0: #31 (the per-render value budget),
;;; template-protocol#49 (keyword keys iterate as names), #37 (backend values
;;; through the protocol's length / items; the center filter is in the
;;; corpus), and no other system's internals.

;;; ---- #31: many values each under :value-size ----

(deftest aggregate-values-are-limited
  (let ((source "{{ range(1000)|map('string')|map('indent', 400, true)|map('length')|sum }}"))
    (ok (every-hit-p (limit-hit source :limits '(:value-size 1000 :total-value-size 100000))
                     '(:total-value-size 100000))
        "400 x the value limit stops at the render's total")
    (ok (equal (render-with :compile :jinja source
                            ;; each indent counts its indention string and its result
                            :limits '(:value-size 1000 :total-value-size 2000000))
               "402890")
        "under the total it renders"))
  (dolist (syntax +presets+)
    (ok (integerp (getf (tp:environment-limits (preset-env syntax)) :total-value-size))
        (format nil "~(~A~): the preset names :total-value-size" syntax))))

;;; ---- template-protocol#49: a keyword key is its name ----

(deftest keyword-keys-compare-as-names
  (dolist (mode +modes+)
    (dolist (d (list (tp:template-dict '(:name "Ada"))
                     (let ((h (make-hash-table :test 'equal))) (setf (gethash :name h) "Ada") h)))
      (ok (equal (render-with mode :jinja "{% for k in d %}{{ k == 'name' }} {{ k is string }} {{ d[k] }}{% endfor %}"
                              :context (ctx "d" d))
                 "True True Ada")
          (format nil "~(~A~): ~(~A~)" mode (type-of d))))))

;;; ---- #37: values of another system go through the protocol's GFs ----

(defclass boxed ()
  ((items :initarg :items :reader boxed-items))
  (:documentation "A backend value outside Python's data model."))

(defmethod tp:template-items ((x boxed)) (boxed-items x))

(defclass opaque () ())

(deftest backend-values-have-length-and-items
  (dolist (mode +modes+)
    (let ((context (ctx "b" (make-instance 'boxed :items '("x" "y" "z"))
                        "o" (make-instance 'opaque))))
      (ok (equal (render-with mode :jinja "{{ b|length }} {{ b|count }} {{ b|first }} {{ b|last }} {{ b|list }} {{ b|join('-') }} {% for i in b %}{{ i }}{% endfor %}"
                              :context context)
                 "3 3 x z ['x', 'y', 'z'] x-y-z xyz")
          (format nil "~(~A~): length, first, last, list, join, for" mode))
      (ok (equal (outcome (lambda () (render-with mode :jinja "{{ o|length }}" :context context)))
                 '(:error "object of type 'opaque' has no len()"))
          (format nil "~(~A~): no method is still Python's TypeError" mode))
      (ok (eq (first (outcome (lambda () (render-with mode :jinja "{{ o|list }}" :context context))))
              :error)
          (format nil "~(~A~): not iterable" mode)))))

;;; ---- no internals of another system (public-api-only) ----

(defun foreign-internals (dir)
  "Every package-qualified internal symbol (two colons) in DIR's .lisp and
.asd files whose package is not this system's own (template-backend-jinja,
nickname j)."
  (let ((out '()))
    (dolist (file (append (directory (merge-pathnames "**/*.lisp" dir))
                          (directory (merge-pathnames "*.asd" dir)))
                  out)
      (let ((text (uiop:read-file-string file)))
        (loop with start = 0
              for pos = (search "::" text :start2 start)
              while pos
              do (let* ((from (or (position-if-not
                                   (lambda (c) (or (alphanumericp c) (find c "-/.*%+")))
                                   text :end pos :from-end t)
                                  -1))
                        (pkg (string-downcase (subseq text (1+ from) pos))))
                   (unless (member pkg '("" "j" "template-backend-jinja"
                                         "template-backend-jinja/tests")
                                   :test #'string=)
                     (pushnew (format nil "~A: ~A" (file-namestring file)
                                      (subseq text (1+ from) (min (length text) (+ pos 40))))
                              out :test #'equal))
                   (setf start (+ pos 2))))))))

(deftest no-internals-of-other-systems
  (let ((root (asdf:system-source-directory "template-backend-jinja")))
    (ok (null (foreign-internals root))
        (format nil "internals of another system: ~S" (foreign-internals root)))))
