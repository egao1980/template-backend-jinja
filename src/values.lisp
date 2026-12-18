(in-package #:template-backend-jinja)

;;; Python values (brief: "Jinja for chat templates": exact output needs
;;; Python's value rules). Data model: template-protocol's (json-protocol's):
;;; hash tables and TEMPLATE-DICTs are dicts (insertion order), vectors and
;;; lists are lists, :null None, NIL False, T True, strings str, integers
;;; int, floats float, TEMPLATE-UNDEFINED Jinja's Undefined,
;;; TEMPLATE-NAMESPACE Jinja's Namespace.
;;;
;;; JINJA-STRING value → string: Python's str() as Jinja's |string applies it:
;;;   None "None", True "True", False "False", undefined "",
;;;   int digits, float repr ("1.0", "0.1", "1e+20", "0.30000000000000004"),
;;;   str itself, list "[1, 'a', None]", dict "{'a': 1}" (repr of the items:
;;;   strings quoted as Python repr does, ' preferred, " when the string
;;;   holds ' and no "), a namespace "<Namespace {'a': 1}>".
;;;
;;; NAMESPACES. The global "namespace" of each runtime's environment
;;; (registry.lisp) makes a JINJA-NAMESPACE (:jinja) or an HF-CHAT-NAMESPACE
;;; (:hf-chat); both are template-protocol TEMPLATE-NAMESPACEs.
;;;
;;; UNDERSCORE NAMES: Jinja's sandbox (jinja2 3.1.6 sandbox.py; both
;;; runtimes are sandboxed, :jinja as SandboxedEnvironment, :hf-chat as
;;; ImmutableSandboxedEnvironment). SandboxedEnvironment.getattr / getitem
;;; first get a Python attribute; when there is one, is_safe_attribute
;;; decides: `not (attr.startswith("_") or is_internal_attribute(obj,
;;; attr))`. A refused attribute is unsafe_undefined: an Undefined that
;;; renders "", is false and not defined, and whose use (an access into it)
;;; raises SecurityError "access to attribute '_x' of 'Namespace' object is
;;; unsafe.". When the object has no such Python attribute, the item is
;;; read as usual (dict keys are items, not attributes). In this data model:
;;;   - reading a name starting with "_" from a JINJA-NAMESPACE (ns._x,
;;;     ns['_x']) gives a TEMPLATE-UNDEFINED named after it, whether the
;;;     namespace holds it or not: TEMPLATE-GET on a JINJA-NAMESPACE. An
;;;     access into it under :shallow is TEMPLATE-UNDEFINED-ERROR with
;;;     VARIABLE "_x" (Jinja: SecurityError; the corpus records it as an
;;;     undefined error naming the attribute). Plain Jinja still stores it:
;;;     namespace(_x=1) and {% set ns._x = 1 %} work, and the namespace's
;;;     str() shows it ("<Namespace {'_x': 1}>").
;;;   - a "_" key of a dict (hash table, TEMPLATE-DICT) reads as usual:
;;;     d._x and d['_x'] are its value, in both runtimes.
;;;   - Python's own attributes (d.__class__, 'a'.__class__, xs.__len__)
;;;     do not exist here: missing keys, so undefined as in the sandbox;
;;;     an access into one is TEMPLATE-UNDEFINED-ERROR naming it.
;;;   - unsafe callables (is_safe_callable, the unsafe_callable /
;;;     alters_data marks) and ImmutableSandboxedEnvironment's
;;;     modifies_known_mutable (list.append, dict.update, …): no such
;;;     methods are registered, so the validator refuses them when the
;;;     template is compiled (TEMPLATE-FORBIDDEN-ERROR). transformers fails
;;;     at render time (SecurityError); plain Jinja's SandboxedEnvironment
;;;     would run list.append, which template data never allows.
;;; HF-CHAT-NAMESPACE is transformers' TemplateNamespace on top: it refuses
;;; to store a name starting with "_", both when it is made
;;; (namespace(_x=1)) and in TEMPLATE-SET-ATTRIBUTE ({% set ns._x = 1 %}):
;;; TEMPLATE-RENDER-ERROR with transformers' message, exactly
;;;   Chat templates cannot store underscore-prefixed attributes on a
;;;   namespace, but got '_x'. Please rename the attribute.
;;; ('_x' is Python's repr of the name.) The CONTINUE restart of the refused
;;; assignment skips it, as for any refused :set-attr.

(defgeneric jinja-string (value)
  (:documentation "VALUE as Python's str() (file header)."))

(defmethod jinja-string (value)
  (%py-str value))

(defmethod jinja-string ((value string))
  value)

;;; JINJA-TUPLE (python.lisp) through template-protocol 0.2.3's generic data
;;; access: a sequence of its items, with Python's equality, order, "in"
;;; and str().

(defmethod template-protocol:template-items ((object jinja-tuple))
  (jinja-tuple-items object))

(defmethod template-protocol:template-length ((object jinja-tuple))
  (length (jinja-tuple-items object)))

(defmethod template-protocol:template-truthy-p ((value jinja-tuple))
  (plusp (length (jinja-tuple-items value))))

(defmethod template-protocol:template-get ((object jinja-tuple) key)
  (template-protocol:template-get (jinja-tuple-items object) key))

(defmethod template-protocol:template-equal (syntax (a jinja-tuple) b)
  (declare (ignore syntax))
  (%py-eq a b))

(defmethod template-protocol:template-equal (syntax a (b jinja-tuple))
  (declare (ignore syntax))
  (%py-eq a b))

(defmethod template-protocol:template-compare (syntax (a jinja-tuple) (b jinja-tuple))
  (declare (ignore syntax))
  (cond ((%py-lt a b) -1)
        ((%py-lt b a) 1)
        (t 0)))

(defmethod template-protocol:template-contains-p (syntax (container jinja-tuple) item)
  (declare (ignore syntax))
  (%py-in item container))

(defmethod template-protocol:template-string ((value jinja-tuple))
  (%py-str value))

(defclass jinja-namespace (template-protocol:template-namespace)
  ()
  (:documentation "Jinja's namespace() in its sandbox: names starting with
\"_\" read as undefined (file header)."))

(defun %underscore-name-p (name)
  (and (stringp name) (plusp (length name)) (char= (char name 0) #\_)))

(defmethod template-protocol:template-get ((object jinja-namespace) key)
  (if (%underscore-name-p key)
      (values (%undefined key) nil)
      (call-next-method)))

(defclass hf-chat-namespace (jinja-namespace)
  ()
  (:documentation "transformers' namespace(): no attribute names starting
with \"_\" are stored (file header)."))

(defun %hf-chat-underscore-message (name)
  (format nil "Chat templates cannot store underscore-prefixed attributes on a ~
namespace, but got ~A. Please rename the attribute." (%py-repr name)))

(defmethod template-protocol:template-set-attribute ((object hf-chat-namespace) name value)
  (if (%underscore-name-p name)
      (restart-case (error 'template-protocol:template-render-error
                           :message (%hf-chat-underscore-message name))
        (continue ()
          :report "Skip this assignment."
          nil))
      (call-next-method)))

(defun %make-namespace (class mappings)
  "A fresh namespace of CLASS (JINJA-NAMESPACE or HF-CHAT-NAMESPACE) holding
the entries of MAPPINGS, later ones winning. Each entry is stored through
TEMPLATE-SET-ATTRIBUTE, so an HF-CHAT-NAMESPACE refuses \"_\" names as it
is made (CONTINUE skips that entry)."
  (let ((ns (change-class (template-protocol:make-template-namespace) class)))
    (dolist (m mappings ns)
      (unless (or (%mapping-p m) (template-protocol:template-namespace-p m))
        (%python-error "namespace() takes mappings, got '~A'" (%py-type-name m)))
      (loop for (k . v) in (%mapping-entries m)
            do (template-protocol:template-set-attribute ns k v)))))
