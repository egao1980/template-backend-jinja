(in-package #:template-backend-jinja)

;;; The Jinja runtime: filters, tests, methods and globals in the
;;; template-protocol registries. Given: the names, their :safe marks (all
;;; are :safe, so the :untrusted profile allows them) and their Python
;;; signatures. Stubbed: the bodies.
;;;
;;; Semantics are Jinja 3.1.6's builtins with Python's value rules
;;; (values.lisp). Calling convention (template-protocol registries.lisp):
;;; positional arguments, then keyword arguments as keywords named by
;;; STRING-UPCASE of the Jinja name, e.g. tojson(indent=2) → :INDENT 2. Every
;;; keyword a signature below names exists in the KEYWORD package once this
;;; system is loaded (+KEYWORD-ARGUMENTS+). A Python TypeError (bad or
;;; unknown argument, wrong type) is a TEMPLATE-RENDER-ERROR.
;;;
;;; RUNTIMES (template-protocol 0.2.1 per-environment registries). The
;;; global registry holds Jinja's builtins, the ones both runtimes share
;;; (+FILTERS+, +TESTS+, +METHODS+, +GLOBALS+, Jinja's own tojson among
;;; them). Each runtime's environment (environment.lisp) registers its own
;;; entries under their plain Jinja names, and the environment's registry is
;;; read before the global one (validator, compiled code, interpreter):
;;;   :jinja    +JINJA-RUNTIME+: "namespace" (JINJA-NAMESPACE, values.lisp)
;;;   :hf-chat  +HF-CHAT-RUNTIME+: transformers' "tojson", "namespace"
;;;             (HF-CHAT-NAMESPACE), "raise_exception", "strftime_now",
;;;             "dict"
;;; So `x | tojson` is Jinja's under :jinja and transformers' under :hf-chat,
;;; and raise_exception / strftime_now exist only in an :hf-chat environment
;;; (the validator refuses them elsewhere, as Jinja has no such globals). The
;;; one name the parser writes for itself, "jinja:undefined", is global and
;;; cannot be written in template source (":" is not an identifier
;;; character). RUNTIME-ENTRIES gives a runtime's entries in
;;; MAKE-TEMPLATE-ENVIRONMENT's format.
;;;
;;; tojson (Jinja's do_tojson with the default policies):
;;;   htmlsafe_json_dumps(x, sort_keys=True, indent=indent): json.dumps with
;;;   ensure_ascii=True and sort_keys=True, then "<" ">" "&" "'" replaced by
;;;   \u003c \u003e \u0026 \u0027. Only INDENT is accepted.
;;; tojson under :hf-chat (transformers):
;;;   json.dumps(x, ensure_ascii=False, indent=indent, separators=separators,
;;;   sort_keys=sort_keys); keys in the dict's own order unless SORT_KEYS.
;;; Both encode through json-protocol 0.3.0 (ENCODE :style :python, or
;;; WRITE-PYTHON-JSON): never a private encoder. json-protocol writes hash
;;; tables in sorted key order, so a mapping is handed over as an alist in
;;; its own order (an empty one stays an empty hash table), recursively;
;;; namespaces and undefined are not JSON (TEMPLATE-RENDER-ERROR, as
;;; Python's TypeError).

(defparameter +keyword-arguments+
  '(:attribute :base :blank :boolean :case_sensitive :chars :default :default_value
    :ensure_ascii :first
    :indent :maxsplit :method :precision :reverse :separators :sep :sort_keys
    :start :width :by)
  "The keyword arguments the signatures below accept (interned here).")

(defparameter +filters+
  '(("abs" "abs(x)")
    ("capitalize" "capitalize(s)")
    ("count" "count(x): length")
    ("d" "d(value, default_value='', boolean=False): default")
    ("default" "default(value, default_value='', boolean=False)")
    ("dictsort" "dictsort(value, case_sensitive=False, by='key', reverse=False)")
    ("first" "first(seq)")
    ("float" "float(value, default=0.0)")
    ("indent" "indent(s, width=4, first=False, blank=False)")
    ("int" "int(value, default=0, base=10)")
    ("items" "items(value): dict items as (key, value) pairs")
    ("join" "join(value, d='', attribute=None)")
    ("last" "last(seq)")
    ("length" "length(obj)")
    ("list" "list(value)")
    ("lower" "lower(s)")
    ("map" "map(seq, filter_name, *args, **kwargs) / map(seq, attribute=, default=)")
    ("max" "max(value, case_sensitive=False, attribute=None)")
    ("min" "min(value, case_sensitive=False, attribute=None)")
    ("reject" "reject(seq, test_name, *args)")
    ("rejectattr" "rejectattr(seq, attr, test_name, *args)")
    ("replace" "replace(s, old, new, count=None)")
    ("reverse" "reverse(value)")
    ("round" "round(value, precision=0, method='common')")
    ("safe" "safe(value)")
    ("select" "select(seq, test_name, *args)")
    ("selectattr" "selectattr(seq, attr, test_name, *args)")
    ("sort" "sort(value, reverse=False, case_sensitive=False, attribute=None)")
    ("string" "string(value): Python str(), JINJA-STRING")
    ("sum" "sum(iterable, attribute=None, start=0)")
    ("title" "title(s)")
    ("tojson" "tojson(x, indent=None): Jinja's, HTML-safe, sorted keys (file header)")
    ("trim" "trim(value, chars=None)")
    ("unique" "unique(value, case_sensitive=False, attribute=None)")
    ("upper" "upper(s)")
    ("wordcount" "wordcount(s)"))
  "(name python-signature) of every filter.")

(defparameter +tests+
  '(("boolean") ("defined") ("divisibleby") ("eq") ("equalto") ("==") ("even")
    ("false") ("float") ("ge") (">=") ("gt") (">") ("greaterthan") ("in")
    ("integer") ("iterable") ("le") ("<=") ("lessthan") ("lower") ("lt") ("<")
    ("mapping") ("ne") ("!=") ("none") ("number") ("odd") ("sameas")
    ("sequence") ("string") ("true") ("undefined") ("upper"))
  "Every test, as Jinja 3.1's tests of the same name.")

(defparameter +methods+
  '((string "strip" "str.strip(chars=None)")
    (string "lstrip" "str.lstrip(chars=None)")
    (string "rstrip" "str.rstrip(chars=None)")
    (string "startswith" "str.startswith(prefix): prefix a str or a tuple (list) of str")
    (string "endswith" "str.endswith(suffix): suffix a str or a tuple (list) of str")
    (string "split" "str.split(sep=None, maxsplit=-1)")
    (string "rsplit" "str.rsplit(sep=None, maxsplit=-1)")
    (string "splitlines" "str.splitlines()")
    (string "lower" "str.lower()")
    (string "upper" "str.upper()")
    (string "title" "str.title()")
    (string "capitalize" "str.capitalize()")
    (string "replace" "str.replace(old, new, count=-1)")
    (string "find" "str.find(sub)")
    (string "count" "str.count(sub)")
    (string "join" "str.join(iterable)")
    (hash-table "items" "dict.items()")
    (hash-table "keys" "dict.keys()")
    (hash-table "values" "dict.values()")
    (hash-table "get" "dict.get(key, default=None)")
    (template-protocol:template-dict "items" "dict.items()")
    (template-protocol:template-dict "keys" "dict.keys()")
    (template-protocol:template-dict "values" "dict.values()")
    (template-protocol:template-dict "get" "dict.get(key, default=None)"))
  "(type name description) of every method.")

(defparameter +globals+
  '(("dict" "dict(*dicts): a fresh dict (EQUAL hash table) of their entries, in order")
    ("range" "range(stop) / range(start, stop, step=1): a list of integers")
    ("jinja:undefined" "(): a TEMPLATE-UNDEFINED (the else of a conditional expression without one)"))
  "(name description) of every global this system registers globally.")

(defparameter +jinja-runtime+
  '((:global "namespace" "namespace(*dicts): a JINJA-NAMESPACE holding the entries of the dicts (values.lisp)"))
  "(kind name description) of the :jinja environment's own entries.")

(defparameter +hf-chat-runtime+
  '((:filter "tojson" "tojson(x, ensure_ascii=False, indent=None, separators=None, sort_keys=False): transformers' json.dumps (file header)")
    (:global "namespace" "namespace(*dicts): an HF-CHAT-NAMESPACE holding the entries of the dicts; a key starting with _ is a TEMPLATE-RENDER-ERROR (values.lisp)")
    (:global "raise_exception" "raise_exception(message): TEMPLATE-RENDER-ERROR, message (JINJA-STRING message)")
    (:global "strftime_now" "strftime_now(format): *STRFTIME-NOW* (or now) formatted as Python's strftime")
    (:global "dict" "dict(*dicts): transformers' TemplateDict, called: as Jinja's dict"))
  "(kind name description) of the :hf-chat environment's own entries.")

(defun %stub-entry (kind name)
  (lambda (&rest args)
    (declare (ignore args))
    (%stub (format nil "the ~(~A~) ~S" kind name))))

(dolist (f +filters+)
  (template-protocol:register-template-filter (first f) (%stub-entry :filter (first f))
                                              :safe t))
(dolist (test +tests+)
  (template-protocol:register-template-test (first test) (%stub-entry :test (first test))
                                            :safe t))
(dolist (m +methods+)
  (template-protocol:register-template-method (first m) (second m)
                                              (%stub-entry :method (second m))
                                              :safe t))
(dolist (g +globals+)
  (template-protocol:register-template-global (first g) (%stub-entry :global (first g))
                                              :safe t))

(defun runtime-entries (runtime kind)
  "The entries of RUNTIME (:jinja or :hf-chat) of KIND (:filter or :global)
as MAKE-TEMPLATE-ENVIRONMENT takes them: ((name function :safe t)...)."
  (loop for (k name) in (ecase runtime
                          (:jinja +jinja-runtime+)
                          (:hf-chat +hf-chat-runtime+))
        when (eq k kind)
          collect (list name (%stub-entry kind name) :safe t)))
