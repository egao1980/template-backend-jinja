(in-package #:template-backend-jinja)

;;; jinja2.ext.i18n, newstyle gettext (template-backend-jinja#21; brief:
;;; template.md "i18n for Jinja"). MAKE-JINJA-ENVIRONMENT :I18N T (or a
;;; :CATALOG, #26) registers the globals below with template-protocol 0.10.0
;;; :REST-KEYWORDS T, so Jinja's **kwargs reach them as one string-keyed table.
;;; The parser (I18N syntax) lowers trans tags to
;;;
;;;   (:value (:call-name NAME (POSITIONAL ... (:kw KEY EXPR) ...)) AT)
;;;
;;; and a call of _ / gettext / ... is any call: (:call-name NAME ARGS). So a
;;; template variable of that name (render data, set, import, an includer's
;;; variables) wins over the global, as in Jinja (#26).
;;;
;;;   _ / gettext (s)            pgettext (c, s)         context defaults to c
;;;   ngettext (s, p, n)         npgettext (c, s, p, n)  num defaults to n
;;;
;;; Catalog: the environment's :catalog, else i18n-protocol's *MESSAGE-CATALOG*
;;; at the call (one compiled template, several locales). Lookup only through
;;; CATALOG-MESSAGE; a missing entry is the msgid (plural: the singular when
;;; n = 1, else the plural), as gettext. No catalog at all: I18N-CATALOG-ERROR,
;;; which template-protocol's call guard reports as TEMPLATE-RENDER-ERROR with
;;; it as the cause (USE-VALUE / CONTINUE).
;;;
;;; Newstyle: the translation is always %-formatted with the variables
;;; (%PY-FORMAT-INTO), into a capture emitter of the environment's emitter:
;;; translation text through EMIT-TEXT, each variable through EMIT-VALUE at
;;; :text; the value is EMITTER-CAPTURE-RESULT (Markup(rv) % variables under
;;; autoescape; a plain string with the text emitter).

(defun %i18n-catalog (catalog)
  (or catalog
      i18n-protocol:*message-catalog*
      (error 'i18n-protocol:i18n-catalog-error
             :message "no message catalog: give make-jinja-environment :catalog or bind *message-catalog*")))

(defun %i18n-capture-emitter ()
  "A capture emitter of the emitter of the environment in progress."
  (let* ((env (template-protocol:current-template-environment))
         (e (template-protocol:find-emitter
             (if env (template-protocol:environment-emitter env) :text))))
    (template-protocol:emitter-capture-emitter
     (if (typep e 'template-protocol:emitter) e (make-instance e)))))

(defun %i18n-string (function what value)
  (if (stringp value)
      value
      (%python-error "~A() argument '~A' must be str, not ~A"
                     function what (%py-type-name value))))

(defun %i18n-call (catalog function args context-p plural-p)
  "The newstyle FUNCTION over ARGS: ([CONTEXT] SINGULAR [PLURAL N] :REST-KEYWORDS
VARIABLES), VARIABLES the call's keyword arguments (template-protocol 0.10.0
:rest-keywords)."
  (multiple-value-bind (variables positionals)
      (if (eq (first (last args 2)) :rest-keywords)
          (values (first (last args)) (butlast args 2))
          (values nil args))
    (let ((fixed (+ 1 (if context-p 1 0) (if plural-p 2 0))))
      (unless (= (length positionals) fixed)
        (return-from %i18n-call
          (%python-error "~A() takes ~D positional argument~:P but ~D ~:[were~;was~] given"
                         function fixed (length positionals) (= (length positionals) 1)))))
    (let* ((context (and context-p (%i18n-string function "context" (pop positionals))))
           (singular (%i18n-string function "message" (pop positionals)))
           (plural (and plural-p (%i18n-string function "plural" (pop positionals))))
           (n (and plural-p
                   (let ((x (first positionals)))
                     (or (%number-value x)
                         (return-from %i18n-call
                           (%python-error "~A() count must be a number, not ~A"
                                          function (%py-type-name x)))))))
           (message (or (i18n-protocol:catalog-message (%i18n-catalog catalog) singular
                                                       :context context :count n)
                        (if (and plural-p (/= n 1)) plural singular)))
           (entries (and variables (%mapping-entries variables)))
           (emitter (%i18n-capture-emitter)))
      (%py-format-into
       emitter message
       (lambda (key)
         (let ((entry (assoc key entries :test #'string=)))
           (cond (entry (values (cdr entry) t))
                 ((and plural-p (string= key "num")) (values n t))
                 ((and context-p (string= key "context")) (values context t))
                 (t (values nil nil))))))
      (template-protocol:emitter-capture-result emitter))))

(defun %i18n-globals (catalog)
  "The i18n globals of an environment with CATALOG (NIL: *MESSAGE-CATALOG* at
the call), as MAKE-TEMPLATE-ENVIRONMENT takes them; all :safe."
  (flet ((entry (name function context-p plural-p)
           (list name
                 (lambda (&rest args) (%i18n-call catalog function args context-p plural-p))
                 :safe t :rest-keywords t)))
    (list (entry "_" "gettext" nil nil)
          (entry "gettext" "gettext" nil nil)
          (entry "ngettext" "ngettext" nil t)
          (entry "pgettext" "pgettext" t nil)
          (entry "npgettext" "npgettext" t t))))
