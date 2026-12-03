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
;;;   the runtime's.
;;; MAKE-HF-CHAT-ENVIRONMENT &rest args → the same with syntax :hf-chat and
;;;   the :hf-chat runtime's entries (transformers' tojson, namespace,
;;;   raise_exception, strftime_now, dict). This is the :hf-chat preset:
;;;   what transformers' apply_chat_template uses (syntax.lisp), untrusted.
;;; The runtime comes from the constructor, not from the :syntax: a
;;; JINJA-SYNTAX instance with :loop-controls t compiled in a
;;; MAKE-JINJA-ENVIRONMENT gets Jinja's tojson.
;;;
;;; RENDER-CHAT-TEMPLATE template messages &key tools documents
;;;                      add-generation-prompt extra env → string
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
;;;   TEMPLATE-RENDER-ERROR whose message is the template's message.
;;;
;;; *STRFTIME-NOW*: NIL (strftime_now reads the local clock) or a list
;;;   (YEAR MONTH DAY HOUR MINUTE SECOND), a naive local time, read instead.
;;;   Tests fix it. strftime_now formats with Python's (C locale) strftime:
;;;   %Y %m %d %H %M %S %I %p %y %j %a %A %b %B %e %% at least.

(defvar *strftime-now* nil
  "NIL or (YEAR MONTH DAY HOUR MINUTE SECOND): the time strftime_now formats.")

(defun %runtime-environment (runtime syntax args)
  (destructuring-bind (&key filters globals &allow-other-keys) args
    (apply #'template-protocol:make-template-environment
           :filters (append (runtime-entries runtime :filter) filters)
           :globals (append (runtime-entries runtime :global) globals)
           (append args (list :syntax syntax :profile :untrusted
                              :undefined :shallow :emitter :text)))))

(defun make-jinja-environment (&rest args &key &allow-other-keys)
  "A template environment for Jinja (file header)."
  (%runtime-environment :jinja :jinja args))

(defun make-hf-chat-environment (&rest args &key &allow-other-keys)
  "The :hf-chat preset environment (file header)."
  (%runtime-environment :hf-chat :hf-chat args))

(defun render-chat-template (template messages &key (tools :null) (documents :null)
                                                    add-generation-prompt extra env)
  "Render a chat template over one conversation (file header)."
  (let ((context (make-hash-table :test 'equal)))
    (setf (gethash "messages" context) messages
          (gethash "tools" context) tools
          (gethash "documents" context) documents
          (gethash "add_generation_prompt" context) (and add-generation-prompt t))
    (when extra
      (maphash (lambda (k v) (setf (gethash k context) v)) extra))
    (template-protocol:render-template
     (if (stringp template)
         (template-protocol:compile-template template
                                             :env (or env (make-hf-chat-environment)))
         template)
     context)))
