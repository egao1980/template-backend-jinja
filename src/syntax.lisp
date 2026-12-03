(in-package #:template-backend-jinja)

;;; The Jinja front end (brief: "Roles and registration", milestone T1).
;;; Given, complete: the classes, their options and the registration.
;;;
;;; JINJA-SYNTAX is a template-protocol TEMPLATE-SYNTAX. Its slots are Jinja's
;;; lexer options, with Jinja 3.1's defaults:
;;;   TRIM-BLOCKS            trim_blocks: drop the first newline after a block
;;;                          tag or a comment
;;;   LSTRIP-BLOCKS          lstrip_blocks: drop spaces and tabs from the start
;;;                          of a line up to a block tag or a comment
;;;   KEEP-TRAILING-NEWLINE  keep_trailing_newline: when NIL a single newline
;;;                          at the end of the source is dropped
;;;   GENERATION-TAG         accept transformers' {% generation %} …
;;;                          {% endgeneration %} (a plain scope); when NIL it is
;;;                          an unknown tag
;;;   KEYWORD                the :syntax value written into the IR header
;;; Loop controls ({% break %}, {% continue %}) are always accepted.
;;;
;;; HF-CHAT-SYNTAX is Hugging Face transformers' chat-template environment
;;; (transformers 5.25.1, utils/chat_template_utils.py,
;;; _cached_compile_jinja_template):
;;;   ImmutableSandboxedEnvironment(trim_blocks=True, lstrip_blocks=True,
;;;       extensions=[AssistantTracker, jinja2.ext.loopcontrols])
;;;   filters["tojson"]  json.dumps(x, ensure_ascii=False, indent=None,
;;;                      separators=None, sort_keys=False)
;;;   globals            raise_exception, strftime_now (datetime.now()),
;;;                      dict, namespace (no names starting with "_")
;;; keep_trailing_newline stays False. AssistantTracker is the generation tag.
;;;
;;; Registered syntaxes:
;;;   :jinja    JINJA-SYNTAX with Jinja's defaults; extensions "jinja" "j2"
;;;   :hf-chat  HF-CHAT-SYNTAX
;;; Both front ends share one runtime (registry.lisp): the filters, tests,
;;; methods and globals of the transformers environment above, because the
;;; template-protocol registries are global. So under :jinja too, tojson is
;;; transformers' and raise_exception, strftime_now, namespace and dict exist.
;;;
;;; PARSE-TEMPLATE on a JINJA-SYNTAX returns the IR described in parser.lisp.
;;; It never calls READ or interns symbols. Errors: TEMPLATE-SYNTAX-ERROR with
;;; NAME, LINE, COLUMN and MESSAGE (parser.lisp, "Syntax errors").

(defclass jinja-syntax (template-syntax)
  ((keyword :initarg :keyword :initform :jinja :reader jinja-syntax-keyword)
   (trim-blocks :initarg :trim-blocks :initform nil :reader jinja-syntax-trim-blocks)
   (lstrip-blocks :initarg :lstrip-blocks :initform nil
                  :reader jinja-syntax-lstrip-blocks)
   (keep-trailing-newline :initarg :keep-trailing-newline :initform nil
                          :reader jinja-syntax-keep-trailing-newline)
   (generation-tag :initarg :generation-tag :initform nil
                   :reader jinja-syntax-generation-tag))
  (:documentation "Jinja 3.1 (plain text) front end. Options: see the file header."))

(defclass hf-chat-syntax (jinja-syntax)
  ()
  (:default-initargs :keyword :hf-chat :trim-blocks t :lstrip-blocks t
                     :keep-trailing-newline nil :generation-tag t)
  (:documentation "Jinja as Hugging Face transformers renders chat templates."))

(defmethod parse-template ((syntax jinja-syntax) source &key name)
  (check-type source string)
  (%parse-jinja syntax source name))

(register-syntax :jinja 'jinja-syntax :extensions '("jinja" "j2"))
(register-syntax :hf-chat 'hf-chat-syntax)
