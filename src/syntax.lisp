(in-package #:template-backend-jinja)

;;; The Jinja front end (brief: "Roles and registration", milestone T1).
;;; Given, complete: the classes, their options and the registration.
;;;
;;; JINJA-SYNTAX is a template-protocol TEMPLATE-SYNTAX. Its slots are Jinja's
;;; lexer options and extensions, with Jinja 3.1's defaults:
;;;   TRIM-BLOCKS            trim_blocks: drop the first newline after a block
;;;                          tag or a comment
;;;   LSTRIP-BLOCKS          lstrip_blocks: drop spaces and tabs from the start
;;;                          of a line up to a block tag or a comment
;;;   KEEP-TRAILING-NEWLINE  keep_trailing_newline: when NIL a single newline
;;;                          at the end of the source is dropped
;;;   LOOP-CONTROLS          jinja2.ext.loopcontrols: {% break %} and
;;;                          {% continue %}; when NIL they are unknown tags
;;;   GENERATION-TAG         accept transformers' {% generation %} …
;;;                          {% endgeneration %} (a scope); when NIL it is an
;;;                          unknown tag
;;;   I18N                   jinja2.ext.i18n: {% trans %} / {% pluralize %} /
;;;                          {% endtrans %} and calls of _, gettext, ngettext,
;;;                          pgettext, npgettext (i18n.lisp); when NIL trans is
;;;                          an unknown tag. MAKE-JINJA-ENVIRONMENT :I18N T
;;;                          defaults to a syntax with it on
;;;   RUNTIME                :jinja (Jinja's own filters and globals) or
;;;                          :hf-chat (transformers' overrides, below). The
;;;                          entries themselves live in the environments
;;;                          (registry.lisp, environment.lisp); the parser
;;;                          reads it only for {{ raise_exception(M) }}
;;;                          (parser.lisp "RUNTIMES").
;;;   KEYWORD                the :syntax value written into the IR header
;;;
;;; HF-CHAT-SYNTAX is Hugging Face transformers' chat-template environment
;;; (transformers 5.25.1, utils/chat_template_utils.py,
;;; _cached_compile_jinja_template):
;;;   ImmutableSandboxedEnvironment(trim_blocks=True, lstrip_blocks=True,
;;;       extensions=[AssistantTracker, jinja2.ext.loopcontrols])
;;;   filters["tojson"]  json.dumps(x, ensure_ascii=False, indent=indent,
;;;                      separators=separators, sort_keys=sort_keys)
;;;   globals            raise_exception, strftime_now (datetime.now()),
;;;                      namespace (refuses attribute names starting with
;;;                      "_"), dict (TemplateDict: called, Jinja's dict);
;;;                      range is the sandbox's
;;; keep_trailing_newline stays False. AssistantTracker is the generation tag.
;;;
;;; Registered syntaxes:
;;;   :jinja    JINJA-SYNTAX with Jinja's defaults (no loop controls, runtime
;;;             :jinja); extensions "jinja" "j2"
;;;   :hf-chat  HF-CHAT-SYNTAX
;;; The two differ where Jinja and transformers differ: whitespace options,
;;; extensions, and the runtime (tojson, namespace, raise_exception,
;;; strftime_now, dict: each environment's own registry). Everything else
;;; is the shared global registry.
;;;
;;; PARSE-TEMPLATE on a JINJA-SYNTAX returns the IR described in parser.lisp,
;;; and as a second value the text map (parser.lisp "TEXT MAP", read it
;;; with TEXT-SEGMENTS). It never calls READ or interns symbols. Errors:
;;; TEMPLATE-SYNTAX-ERROR with NAME, LINE, COLUMN and MESSAGE (parser.lisp,
;;; "SYNTAX ERRORS").

(defclass jinja-syntax (template-syntax)
  ((keyword :initarg :keyword :initform :jinja :reader jinja-syntax-keyword)
   (trim-blocks :initarg :trim-blocks :initform nil :reader jinja-syntax-trim-blocks)
   (lstrip-blocks :initarg :lstrip-blocks :initform nil
                  :reader jinja-syntax-lstrip-blocks)
   (keep-trailing-newline :initarg :keep-trailing-newline :initform nil
                          :reader jinja-syntax-keep-trailing-newline)
   (loop-controls :initarg :loop-controls :initform nil
                  :reader jinja-syntax-loop-controls)
   (generation-tag :initarg :generation-tag :initform nil
                   :reader jinja-syntax-generation-tag)
   (i18n :initarg :i18n :initform nil :reader jinja-syntax-i18n)
   (runtime :initarg :runtime :initform :jinja :reader jinja-syntax-runtime
            :type (member :jinja :hf-chat)))
  (:documentation "Jinja 3.1 (plain text) front end. Options: see the file header."))

(defclass hf-chat-syntax (jinja-syntax)
  ()
  (:default-initargs :keyword :hf-chat :trim-blocks t :lstrip-blocks t
                     :keep-trailing-newline nil :loop-controls t :generation-tag t
                     :runtime :hf-chat)
  (:documentation "Jinja as Hugging Face transformers renders chat templates."))

(defmethod parse-template ((syntax jinja-syntax) source &key name)
  (check-type source string)
  (%parse-jinja syntax source name))

(register-syntax :jinja 'jinja-syntax :extensions '("jinja" "j2"))
(register-syntax :hf-chat 'hf-chat-syntax)
