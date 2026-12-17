(in-package #:template-backend-jinja)

;;; The Jinja runtime: filters, tests, methods and globals in the
;;; template-protocol registries. Given: the names, their :safe marks (all
;;; are :safe, so the :untrusted profile allows them) and their Python
;;; signatures. The bodies are in runtime.lisp.
;;;
;;; Semantics are Jinja 3.1.6's builtins with Python's value rules
;;; (values.lisp). Calling convention (template-protocol registries.lisp):
;;; every entry is registered :REST-KEYWORDS T (0.10.0, #33), so it is called
;;; with the positional arguments, then :REST-KEYWORDS and one table of the
;;; keyword arguments by their Jinja names, e.g. tojson(indent=2) → (x
;;; :REST-KEYWORDS {"indent": 2}). A keyword in the data is then a plain
;;; positional value. DEFPY binds the names case-sensitively, as Python does.
;;; Lisp callers may still pass keywords (:INDENT 2), the names in
;;; +KEYWORD-ARGUMENTS+. A Python TypeError (bad or unknown argument, wrong
;;; type) is a TEMPLATE-RENDER-ERROR.
;;;
;;; RUNTIMES (template-protocol 0.2.1 per-environment registries). The
;;; global registry holds Jinja's builtins, the ones both runtimes share
;;; (+FILTERS+, +TESTS+, +METHODS+, +GLOBALS+, Jinja's own tojson among
;;; them). Each runtime's environment (environment.lisp) registers its own
;;; entries under their plain Jinja names, and the environment's registry is
;;; read before the global one (validator, compiled code, interpreter):
;;;   :jinja    +JINJA-RUNTIME+: "namespace" (JINJA-NAMESPACE, values.lisp),
;;;             "tuple" (JINJA-TUPLE, python.lisp)
;;;   :hf-chat  +HF-CHAT-RUNTIME+: transformers' "tojson", "namespace"
;;;             (HF-CHAT-NAMESPACE), "raise_exception", "strftime_now",
;;;             "dict", "tuple"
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
    ("center" "center(value, width=80)")
    ("count" "count(x): length")
    ("d" "d(value, default_value='', boolean=False): default")
    ("default" "default(value, default_value='', boolean=False)")
    ("dictsort" "dictsort(value, case_sensitive=False, by='key', reverse=False)")
    ("first" "first(seq)")
    ("float" "float(value, default=0.0)")
    ("format" "format(value, *args, **kwargs): value % (kwargs or args)")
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
    (string "startswith" "str.startswith(prefix): prefix a str or a tuple of str")
    (string "endswith" "str.endswith(suffix): suffix a str or a tuple of str")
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
    ((and sequence (not string)) "count" "list.count(x)")
    (jinja-tuple "count" "tuple.count(x)")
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
  '((:global "namespace" "namespace(*dicts): a JINJA-NAMESPACE holding the entries of the dicts (values.lisp)")
    (:global "tuple" "tuple(*items): a JINJA-TUPLE of the items (python.lisp); the parser's (a, b)"))
  "(kind name description) of the :jinja environment's own entries.")

(defparameter +hf-chat-runtime+
  '((:filter "tojson" "tojson(x, ensure_ascii=False, indent=None, separators=None, sort_keys=False): transformers' json.dumps (file header)")
    (:global "namespace" "namespace(*dicts): an HF-CHAT-NAMESPACE holding the entries of the dicts; a key starting with _ is a TEMPLATE-RENDER-ERROR (values.lisp)")
    (:global "raise_exception" "raise_exception(message): TEMPLATE-RENDER-ERROR, message (JINJA-STRING message)")
    (:global "strftime_now" "strftime_now(format): *STRFTIME-NOW* (or now) formatted as Python's strftime")
    (:global "dict" "dict(*dicts): transformers' TemplateDict, called: as Jinja's dict")
    (:global "tuple" "tuple(*items): a JINJA-TUPLE of the items (python.lisp); the parser's (a, b)"))
  "(kind name description) of the :hf-chat environment's own entries.")

(defparameter +entry-functions+
  '((:filter
     ("abs" . %f-abs) ("capitalize" . %f-capitalize) ("center" . %f-center) ("count" . %f-length)
     ("d" . %f-default) ("default" . %f-default) ("dictsort" . %f-dictsort)
     ("first" . %f-first) ("float" . %f-float) ("format" . %f-format) ("indent" . %f-indent) ("int" . %f-int)
     ("items" . %f-items) ("join" . %f-join) ("last" . %f-last) ("length" . %f-length)
     ("list" . %f-list) ("lower" . %f-lower) ("map" . %f-map) ("max" . %f-max)
     ("min" . %f-min) ("reject" . %f-reject) ("rejectattr" . %f-rejectattr)
     ("replace" . %f-replace) ("reverse" . %f-reverse) ("round" . %f-round)
     ("safe" . %f-safe) ("select" . %f-select) ("selectattr" . %f-selectattr)
     ("sort" . %f-sort) ("string" . %f-string) ("sum" . %f-sum) ("title" . %f-title)
     ("tojson" . %f-tojson) ("trim" . %f-trim) ("unique" . %f-unique)
     ("upper" . %f-upper) ("wordcount" . %f-wordcount))
    (:test
     ("boolean" . %t-boolean) ("defined" . %t-defined) ("divisibleby" . %t-divisibleby)
     ("eq" . %t-eq) ("equalto" . %t-eq) ("==" . %t-eq) ("even" . %t-even)
     ("false" . %t-false) ("float" . %t-float) ("ge" . %t-ge) (">=" . %t-ge)
     ("gt" . %t-gt) (">" . %t-gt) ("greaterthan" . %t-gt) ("in" . %t-in)
     ("integer" . %t-integer) ("iterable" . %t-iterable) ("le" . %t-le) ("<=" . %t-le)
     ("lessthan" . %t-lt) ("lower" . %t-lower) ("lt" . %t-lt) ("<" . %t-lt)
     ("mapping" . %t-mapping) ("ne" . %t-ne) ("!=" . %t-ne) ("none" . %t-none)
     ("number" . %t-number) ("odd" . %t-odd) ("sameas" . %t-sameas)
     ("sequence" . %t-sequence) ("string" . %t-string) ("true" . %t-true)
     ("undefined" . %t-undefined) ("upper" . %t-upper))
    (:method
     ("strip" . %m-strip) ("lstrip" . %m-lstrip) ("rstrip" . %m-rstrip)
     ("startswith" . %m-startswith) ("endswith" . %m-endswith) ("split" . %m-split)
     ("rsplit" . %m-rsplit) ("splitlines" . %m-splitlines) ("lower" . %m-lower)
     ("upper" . %m-upper) ("title" . %m-title) ("capitalize" . %m-capitalize)
     ("replace" . %m-replace) ("find" . %m-find) ("count" . %m-count) ("join" . %m-join)
     ("items" . %m-items) ("keys" . %m-keys) ("values" . %m-values) ("get" . %m-get))
    (:global
     ("dict" . %g-dict) ("range" . %g-range) ("jinja:undefined" . %g-undefined)))
  "kind → (name . function) of the shared global registry (runtime.lisp).")

(defparameter +runtime-functions+
  '((:jinja (:global "namespace" . %g-namespace-jinja)
            (:global "tuple" . %g-tuple))
    (:hf-chat (:filter "tojson" . %f-tojson-hf-chat)
              (:global "namespace" . %g-namespace-hf-chat)
              (:global "raise_exception" . %g-raise-exception)
              (:global "strftime_now" . %g-strftime-now)
              (:global "dict" . %g-dict-hf-chat)
              (:global "tuple" . %g-tuple)))
  "runtime → (kind name . function) of each runtime's own entries.")

(defun %entry-function (kind name)
  (fdefinition (cdr (assoc name (cdr (assoc kind +entry-functions+)) :test #'string=))))

(dolist (f +filters+)
  (template-protocol:register-template-filter (first f) (%entry-function :filter (first f))
                                              :safe t :rest-keywords t))
(dolist (test +tests+)
  (template-protocol:register-template-test (first test) (%entry-function :test (first test))
                                            :safe t :rest-keywords t))
(dolist (m +methods+)
  (template-protocol:register-template-method (first m) (second m)
                                              (%entry-function :method (second m))
                                              :safe t :rest-keywords t))
(dolist (g +globals+)
  (template-protocol:register-template-global (first g) (%entry-function :global (first g))
                                              :safe t :rest-keywords t))

(defun runtime-entries (runtime kind)
  "The entries of RUNTIME (:jinja or :hf-chat) of KIND (:filter or :global)
as MAKE-TEMPLATE-ENVIRONMENT takes them: ((name function :safe t
:rest-keywords t)...)."
  (loop for (k name) in (ecase runtime
                          (:jinja +jinja-runtime+)
                          (:hf-chat +hf-chat-runtime+))
        when (eq k kind)
          collect (list name
                        (fdefinition
                         (cddr (find-if (lambda (e) (and (eq (first e) k) (string= (second e) name)))
                                        (cdr (assoc runtime +runtime-functions+)))))
                        :safe t :rest-keywords t)))
