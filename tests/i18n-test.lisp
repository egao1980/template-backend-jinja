(in-package #:template-backend-jinja/tests)

;;; jinja2.ext.i18n (template-backend-jinja#21; brief: template.md "i18n for
;;; Jinja"). The corpus tests/corpus/i18n/cases.sexp was made once by
;;; tools/gen_corpus.py i18n with Jinja 3.1.6, jinja2.ext.i18n and newstyle
;;; gettext over the catalogs written at its top. Every case runs compiled
;;; and interpreted. :autoescape cases render with ESCAPING-EMITTER below, a
;;; stand-in for an HTML emitter (markupsafe's escapes), so the newstyle
;;; escaping rule is checked without template-backend-html.

;;; ---- an escaping emitter (test stand-in) ----

(defstruct (escaped (:constructor escaped (string))) string)

(defun markup-escape (string)
  "markupsafe.escape: & < > \" ' as entities."
  (with-output-to-string (out)
    (loop for ch across string
          do (case ch
               (#\& (write-string "&amp;" out))
               (#\< (write-string "&lt;" out))
               (#\> (write-string "&gt;" out))
               (#\" (write-string "&#34;" out))
               (#\' (write-string "&#39;" out))
               (t (write-char ch out))))))

(defclass escaping-emitter (tp:text-emitter) ()
  (:documentation "Literal text as is; a value escaped unless ESCAPED."))

(defmethod tp:emitter-inline-code ((e escaping-emitter) event emitter-form arg-forms)
  (declare (ignore event emitter-form arg-forms))
  nil)

(defmethod tp:emit-value ((e escaping-emitter) value position)
  (declare (ignore position))
  (write-string (if (escaped-p value)
                    (escaped-string value)
                    (markup-escape (tp:template-string value)))
                (tp:text-emitter-stream e))
  nil)

(defmethod tp:emitter-capture-result ((e escaping-emitter))
  (escaped (tp:emitter-result e)))

(defmethod tp:emitter-result ((e escaping-emitter))
  (call-next-method))

;;; ---- corpus ----

(defun i18n-corpus ()
  "(values CATALOGS CASES): CATALOGS an alist locale → :messages list."
  (let ((forms (read-forms (merge-pathnames "i18n/cases.sexp" *corpus*))))
    (values (loop for f in forms
                  when (eq (first f) :catalog)
                    collect (cons (second f) (getf (cddr f) :messages)))
            (loop for f in forms when (eq (first f) :case) collect (rest f)))))

(defun corpus-catalog (catalogs locale)
  "A fresh memory catalog of LOCALE (:null: an empty one, Jinja's
NullTranslations)."
  (if (eq locale :null)
      (stack-i18n:make-memory-catalog)
      (stack-i18n:make-memory-catalog :locale locale
                                      :messages (cdr (assoc locale catalogs :test #'equal)))))

(defun syntax-i18n (syntax)
  "JINJA-SYNTAX-I18N of SYNTAX: an exported reader of template-backend-jinja.
Looked up at run time, so this file compiles before the reader exists."
  (multiple-value-bind (symbol status)
      (find-symbol "JINJA-SYNTAX-I18N" '#:template-backend-jinja)
    (unless (and (eq status :external) (fboundp symbol))
      (error "template-backend-jinja exports no reader JINJA-SYNTAX-I18N"))
    (funcall symbol syntax)))

(defun i18n-env (&rest args)
  (apply #'j:make-jinja-environment :i18n t :cache nil args))

(defun render-i18n (mode source context &rest env-args)
  (let ((tp:*template-compile-mode* mode))
    (tp:render-template (tp:compile-template source :env (apply #'i18n-env env-args))
                        context)))

(deftest i18n-corpus
  (multiple-value-bind (catalogs cases) (i18n-corpus)
    (ok (= (length catalogs) 2) "de and ru catalogs")
    (ok (>= (length cases) 45))
    (dolist (c cases)
      (destructuring-bind (&key ((:case name)) locale autoescape template context
                             (expected nil expected-p) (syntax-error nil syntax-error-p))
          (cons :case c)
        (multiple-value-bind (kind value)
            (cond (expected-p (values :expected expected))
                  (syntax-error-p (values :syntax-error syntax-error)))
          (dolist (mode +modes+)
            (let ((got (outcome
                        (lambda ()
                          (apply #'render-i18n mode template (data context)
                                 :catalog (corpus-catalog catalogs locale)
                                 (and (eq autoescape :true)
                                      (list :emitter 'escaping-emitter)))))))
              (ok (same-outcome-p got kind value)
                  (format nil "~A (~(~A~))~%  template ~S~%  expected ~S ~S~%  got      ~S"
                          name mode template kind value got)))))))))

;;; ---- the opt-in ----

(deftest i18n-off-by-default
  (dolist (mode +modes+)
    (let ((tp:*template-compile-mode* mode))
      (testing "make-jinja-environment without :i18n"
        (ok (signals (tp:compile-template "{% trans %}Hello{% endtrans %}"
                                          :env (j:make-jinja-environment :cache nil))
                     'tp:template-syntax-error))
        (ok (signals (tp:render-template
                      (tp:compile-template "{{ _('Hello') }}"
                                           :env (j:make-jinja-environment :cache nil))
                      nil)
                     'tp:template-error))
        (ok (signals (tp:render-template
                      (tp:compile-template "{{ gettext('Hello') }}"
                                           :env (j:make-jinja-environment :cache nil))
                      nil)
                     'tp:template-error)))
      (testing ":hf-chat never has it"
        (ok (signals (tp:compile-template "{% trans %}Hello{% endtrans %}"
                                          :env (j:make-hf-chat-environment :cache nil))
                     'tp:template-syntax-error))
        (ok (signals (tp:render-template
                      (tp:compile-template "{{ _('Hello') }}"
                                           :env (j:make-hf-chat-environment :cache nil))
                      nil)
                     'tp:template-error)))))
  (ok (null (syntax-i18n (make-instance 'j:jinja-syntax))))
  (ok (null (syntax-i18n (make-instance 'j:hf-chat-syntax))))
  (ok (null (syntax-i18n (tp:find-syntax :jinja))) "the registered :jinja stays as Jinja's default")
  (ok (syntax-i18n (make-instance 'j:jinja-syntax :i18n t)))
  (let ((env (i18n-env)))
    (ok (typep (tp:environment-syntax env) 'j:jinja-syntax))
    (ok (syntax-i18n (tp:environment-syntax env))
        "an :i18n environment's syntax parses trans")))

(deftest i18n-explicit-syntax
  (testing "a :syntax given to an :i18n environment is kept"
    (let ((env (i18n-env :syntax (make-instance 'j:jinja-syntax :i18n t :trim-blocks t)
                         :catalog (stack-i18n:make-memory-catalog
                                   :locale "de" :messages '(("Hello" "Hallo"))))))
      (ok (j:jinja-syntax-trim-blocks (tp:environment-syntax env)))
      (ok (equal (tp:render-template
                  (tp:compile-template (format nil "{% if true %}~%{% trans %}Hello{% endtrans %}{% endif %}")
                                       :env env)
                  nil)
                 "Hallo")))))

;;; ---- catalog from the environment or per render ----

(defun de () (stack-i18n:make-memory-catalog :locale "de" :messages '(("Hello" "Hallo"))))
(defun ru () (stack-i18n:make-memory-catalog :locale "ru" :messages '(("Hello" "Привет"))))

(deftest i18n-catalog-source
  (dolist (mode +modes+)
    (let ((tp:*template-compile-mode* mode)
          (src "{% trans %}Hello{% endtrans %} {{ _('Hello') }}"))
      (testing "the environment's :catalog"
        (ok (equal (render-i18n mode src nil :catalog (de)) "Hallo Hallo")))
      (testing "per render: *message-catalog* when the environment has none"
        (let ((template (tp:compile-template src :env (i18n-env))))
          (ok (equal (stack-i18n:with-catalog (de) (tp:render-template template nil))
                     "Hallo Hallo"))
          (ok (equal (stack-i18n:with-catalog (ru) (tp:render-template template nil))
                     "Привет Привет")
              "one compiled template, two locales")))
      (testing "the environment's catalog wins over *message-catalog*"
        (ok (equal (stack-i18n:with-catalog (ru) (render-i18n mode src nil :catalog (de)))
                   "Hallo Hallo"))))))

(deftest i18n-no-catalog
  (dolist (mode +modes+)
    (let ((tp:*template-compile-mode* mode)
          (stack-i18n:*message-catalog* nil))
      (testing "no catalog anywhere: a render error caused by i18n-catalog-error"
        (let ((cause nil))
          (ok (equal (handler-bind ((tp:template-render-error
                                      (lambda (c)
                                        (setf cause (tp:template-error-cause c))
                                        (use-value "Hi"))))
                       (render-i18n mode "[{% trans %}Hello{% endtrans %}]" nil))
                     "[Hi]")
              "USE-VALUE gives the expression's value")
          (ok (typep cause 'stack-i18n:i18n-catalog-error)))
        (ok (signals (render-i18n mode "{{ _('Hello') }}" nil) 'tp:template-render-error))))))

;;; ---- newstyle escaping: the value is the emitter's capture result ----

(defvar *probe* nil)

(deftest i18n-escaping-value
  (dolist (mode +modes+)
    (let ((tp:*template-compile-mode* mode)
          (*probe* nil))
      (render-i18n mode "{% set r = gettext('Hi <b>%(name)s</b>', name=n) %}{{ probe(r) }}"
                   (ctx "n" "<i>")
                   :catalog (stack-i18n:make-memory-catalog
                             :messages '(("Hi <b>%(name)s</b>" "Hallo <b>%(name)s</b> & Co")))
                   :emitter 'escaping-emitter
                   :globals (list (list "probe" (lambda (x) (setf *probe* x) "") :safe t)))
      (ok (escaped-p *probe*) "under an escaping emitter: its safe capture value")
      (ok (equal (and (escaped-p *probe*) (escaped-string *probe*))
                 "Hallo <b>&lt;i&gt;</b> & Co")
          "translation text kept, variables escaped")
      (ok (equal (render-i18n mode "{{ gettext('Hi <b>%(name)s</b>', name=n) }}" (ctx "n" "<i>")
                              :catalog (stack-i18n:make-memory-catalog))
                 "Hi <b><i></b>")
          "text emitter: a plain string, nothing escaped"))))

;;; ---- #26: a template variable named _ / gettext wins over the global ----
;;; Expected values from Jinja 3.1.6 (jinja2.ext.i18n, newstyle null
;;; translations): a variable of that name, bound anywhere a name lookup
;;; sees it (render data, set, import, an includer's variables), is what the
;;; call calls; trans calls gettext / ngettext the same way.

(defparameter +i18n-shadow-templates+
  '(("lib" . "{% macro up(s) %}{{ s|upper }}{% endmacro %}")
    ("inner" . "{{ _('a') }}|{% trans %}b{% endtrans %}")))

(defparameter +i18n-shadow-cases+
  ;; (source data expected) ; expected :error: a template error (Python TypeError)
  '(("{{ _('a') }}" nil "a")
    ("{% from 'lib' import up as _ %}{{ _('a') }}" nil "A")
    ("{% from 'lib' import up as gettext %}{% trans %}b{% endtrans %}" nil "B")
    ("{% import 'lib' as l %}{% set _ = l.up %}{% include 'inner' %}" nil "A|b")
    ("{% macro _(s) %}M{{ s }}{% endmacro %}{{ _('a') }}" nil "Ma")
    ("{% for _ in ['q'] %}{{ _ }}{% endfor %}{{ _('a') }}" nil "qa")
    ("{% set _ = 'x' %}{{ _ }}" nil "x")
    ("{{ _('a') }}" ("_" "x") :error)
    ("{{ gettext('a') }}" ("gettext" 1) :error)
    ("{% trans %}b{% endtrans %}" ("gettext" "x") :error)
    ("{% include 'inner' %}" ("_" 1) :error)
    ("{{ _('Hi %(n)s', n=1) }}" nil "Hi 1")))

(deftest i18n-shadowing
  (dolist (mode +modes+)
    (let ((tp:*template-compile-mode* mode)
          (env (i18n-env :catalog (stack-i18n:make-memory-catalog)
                         :loader (tp:make-string-loader +i18n-shadow-templates+))))
      (loop for (source data expected) in +i18n-shadow-cases+
            for got = (handler-case
                          (tp:render-template (tp:compile-template source :env env)
                                              (apply #'ctx data))
                        (tp:template-error () :error)
                        (error (c) (format nil "#<~A ~A>" (type-of c) c)))
            do (ok (equal got expected)
                   (format nil "~(~A~): ~A ~S → ~S (got ~S)" mode source data expected got))))))

;;; ---- #26: :catalog without :i18n ----

(deftest i18n-catalog-implies-i18n
  (dolist (mode +modes+)
    (let ((tp:*template-compile-mode* mode))
      (ok (equal (handler-case
                     (tp:render-template
                      (tp:compile-template "{{ _('Hello') }} {% trans %}Hello{% endtrans %}"
                                           :env (j:make-jinja-environment :cache nil :catalog (de)))
                      nil)
                   (error (c) (format nil "#<~A ~A>" (type-of c) c)))
                 "Hallo Hallo")
          (format nil "~(~A~): :catalog alone turns i18n on" mode))))
  (ok (signals (j:make-jinja-environment :i18n nil :catalog (de)) 'error)
      ":i18n nil with a :catalog: an error, not a catalog silently ignored")
  (ok (signals (tp:compile-template "{% trans %}Hello{% endtrans %}"
                                    :env (j:make-jinja-environment :i18n nil :cache nil))
               'tp:template-syntax-error)
      ":i18n nil alone: off"))
