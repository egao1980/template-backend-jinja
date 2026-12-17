(in-package #:template-backend-jinja)

;;; Environments and chat templates (brief: "Jinja for chat templates").
;;;
;;; MAKE-JINJA-ENVIRONMENT &rest args → TEMPLATE-ENVIRONMENT with syntax
;;;   :jinja, profile :untrusted, undefined :shallow (Jinja's default
;;;   Undefined, which transformers uses too: a missing name renders empty,
;;;   attribute or item access on it signals TEMPLATE-UNDEFINED-ERROR),
;;;   emitter :text, and the :jinja runtime's own registry entries
;;;   (registry.lisp, RUNTIMES); ARGS (MAKE-TEMPLATE-ENVIRONMENT's keys)
;;;   override. :FILTERS / :GLOBALS / :TESTS / :METHODS in ARGS are
;;;   registered after the runtime's entries, so a same-named one replaces
;;;   the runtime's. :LOADER (template-protocol 0.3.0) gives the templates
;;;   that {% extends %} and {% include %} reach (parser.lisp, INHERITANCE).
;;;   Limits: see LIMITS below.
;;; MAKE-HF-CHAT-ENVIRONMENT &rest args → the same with syntax :hf-chat and
;;;   the :hf-chat runtime's entries (transformers' tojson, namespace,
;;;   raise_exception, strftime_now, dict). This is the :hf-chat preset:
;;;   what transformers' apply_chat_template uses (syntax.lisp), untrusted.
;;; The runtime comes from the constructor, not from the :syntax: a
;;; JINJA-SYNTAX instance with :loop-controls t compiled in a
;;; MAKE-JINJA-ENVIRONMENT gets Jinja's tojson.
;;;
;;; RENDER-CHAT-TEMPLATE template messages &key tools documents
;;;                      add-generation-prompt extra env limits → string
;;;   transformers' render_jinja_template for one conversation. TEMPLATE a
;;;   source string, compiled with ENV (default: an :hf-chat preset
;;;   environment), or a compiled TEMPLATE. The context is a dict
;;;   with "messages" MESSAGES (a sequence of dicts), "tools" TOOLS and
;;;   "documents" DOCUMENTS (default :null, Python None),
;;;   "add_generation_prompt" ADD-GENERATION-PROMPT (T / NIL), then every
;;;   entry of EXTRA (a hash table: bos_token, eos_token, enable_thinking …;
;;;   an entry of EXTRA with one of the names above replaces it). The caller
;;;   has already normalized the messages as transformers does (no None
;;;   values, reasoning fields aliased). A raise_exception in the template:
;;;   TEMPLATE-RENDER-ERROR whose message is the template's message. LIMITS
;;;   (a plist) replaces the environment's limits key by key for this render
;;;   (template-protocol 0.2.4 RENDER-TEMPLATE :LIMITS), with the same rule
;;;   for NIL as below.
;;;
;;; LIMITS (template-backend-jinja#4). Templates from model files and users
;;; are untrusted, so both constructors give every environment whose profile
;;; is not :trusted *DEFAULT-LIMITS*, with the :LIMITS of ARGS replacing
;;; them key by key:
;;;   :loop-iterations 100000    loop iterations over the whole render
;;;   :recursion 64              depth of macro calls and recursive loops
;;;   :output-size 16000000      characters written
;;;   :value-size 16000000       characters / elements of one string or
;;;                              sequence built by "*", "+", "~", join,
;;;                              str.join, indent, replace, sum, tojson's
;;;                              indent (checked before building it)
;;;   :total-value-size 64000000 0.11.0 (#31, template-protocol 0.12.0):
;;;                              the sum of every :value-size count of one
;;;                              render (map over many values)
;;;   :integer-digits 4300       digits of an integer built by "*" or "**"
;;;   :include-depth 64          nesting of include and extends (0.3.0; a
;;;                              template including itself stops here, not
;;;                              on the control stack)
;;; Crossing one signals TEMPLATE-LIMIT-EXCEEDED (limit and value as slots);
;;; CONTINUE lifts that limit for the rest of the render. The 15 committed
;;; chat templates and the Jinja corpus need at most 25 loop iterations,
;;; recursion 4, 2249 output characters, a 1556-character value and 4-digit
;;; integers. The defaults sit far above that, sized for real
;;; conversations: 100000 iterations is a template walking a 10000-message
;;; conversation several times; 64 levels is 16x the deepest macro nesting
;;; used; 16 million characters is a 1M-token prompt (about 4 characters a
;;; token) four times over, and one message may be that whole prompt;
;;; 4300 digits is Python's own int_max_str_digits, past which Python will
;;; not print an integer. range() keeps Jinja's sandbox rule: more than
;;; MAX_RANGE (100000) items is a TEMPLATE-RENDER-ERROR ("Range too big"),
;;; as SandboxedEnvironment's OverflowError. (Jinja's sandbox does not
;;; guard "*" or "**"; these limits do.)
;;; A NIL value means no limit for that key and is accepted only with
;;; :profile :trusted (a TYPE-ERROR otherwise). A :trusted environment gets
;;; no defaults: its :LIMITS as given.
;;;
;;; *STRFTIME-NOW*: NIL (strftime_now reads the local clock) or a list
;;;   (YEAR MONTH DAY HOUR MINUTE SECOND), a naive local time, read instead.
;;;   Tests fix it. strftime_now formats with Python's (C locale) strftime:
;;;   %Y %m %d %H %M %S %I %p %y %j %a %A %b %B %e %% at least.

(defvar *strftime-now* nil
  "NIL or (YEAR MONTH DAY HOUR MINUTE SECOND): the time strftime_now formats.")

(defvar *default-limits*
  '(:loop-iterations 100000 :recursion 64 :output-size 16000000
    :value-size 16000000 :total-value-size 64000000 :integer-digits 4300
    :include-depth 64)
  "The limits of an untrusted Jinja or :hf-chat environment (file header).")

(defun %check-limits (profile limits)
  "Refuse a NIL limit in LIMITS unless PROFILE is :trusted. Returns LIMITS."
  (unless (eq profile :trusted)
    (loop for (key value) on limits by #'cddr
          unless value
            do (error 'simple-type-error
                      :datum value :expected-type '(integer 0)
                      :format-control "Limit ~S of NIL (no limit) needs :profile :trusted; ~
                                       profile ~S"
                      :format-arguments (list key profile))))
  limits)

(defun %merge-limits (base overrides)
  "BASE (a limits plist) with every key of OVERRIDES replacing BASE's."
  (append (loop for (key value) on base by #'cddr
                append (list key (getf overrides key value)))
          (loop for (key value) on overrides by #'cddr
                unless (nth-value 2 (get-properties base (list key)))
                  append (list key value))))

(defun %environment-limits (profile limits)
  (if (eq profile :trusted)
      limits
      (%merge-limits *default-limits* (%check-limits profile limits))))

(defun %runtime-environment (runtime syntax args &optional extra-globals)
  "A template environment of RUNTIME's entries, EXTRA-GLOBALS (the i18n ones),
then ARGS's own :filters / :globals; ARGS's :syntax beats SYNTAX."
  (destructuring-bind (&key filters globals limits (profile :untrusted) &allow-other-keys) args
    (apply #'template-protocol:make-template-environment
           :filters (append (runtime-entries runtime :filter) filters)
           :globals (append (runtime-entries runtime :global) extra-globals globals)
           :limits (%environment-limits profile limits)
           (append args (list :syntax syntax :profile :untrusted
                              :undefined :shallow :emitter :text)))))

(defun make-jinja-environment (&rest args &key (i18n nil i18n-p) catalog &allow-other-keys)
  "A template environment for Jinja (file header). I18N T: jinja2.ext.i18n
(i18n.lisp), the default syntax a JINJA-SYNTAX with :I18N T, CATALOG an
i18n-protocol MESSAGE-CATALOG (NIL: *MESSAGE-CATALOG* at render time). A
CATALOG with no :I18N turns i18n on; with :I18N NIL it is an error (#26)."
  (check-type catalog (or null i18n-protocol:message-catalog))
  (when (and catalog i18n-p (not i18n))
    (error "make-jinja-environment: :catalog given with :i18n nil; drop one of them"))
  (let ((args (loop for (key value) on args by #'cddr
                    unless (member key '(:i18n :catalog))
                      append (list key value))))
    (if (or i18n catalog)
        (%runtime-environment :jinja (make-instance 'jinja-syntax :i18n t) args
                              (%i18n-globals catalog))
        (%runtime-environment :jinja :jinja args))))

(defun make-hf-chat-environment (&rest args &key &allow-other-keys)
  "The :hf-chat preset environment (file header)."
  (%runtime-environment :hf-chat :hf-chat args))

(defun render-chat-template (template messages &key (tools :null) (documents :null)
                                                    add-generation-prompt extra env
                                                    (limits nil limits-p))
  "Render a chat template over one conversation (file header)."
  (let ((context (make-hash-table :test 'equal)))
    (setf (gethash "messages" context) messages
          (gethash "tools" context) tools
          (gethash "documents" context) documents
          (gethash "add_generation_prompt" context) (and add-generation-prompt t))
    (when extra
      (maphash (lambda (k v) (setf (gethash k context) v)) extra))
    (let ((template (if (stringp template)
                        (template-protocol:compile-template
                         template :env (or env (make-hf-chat-environment)))
                        template)))
      (if limits-p
          (template-protocol:render-template
           template context
           :limits (%check-limits (template-protocol:environment-profile
                                   (or (template-protocol:template-environment template)
                                       template-protocol:*template-environment*))
                                  limits))
          (template-protocol:render-template template context)))))
