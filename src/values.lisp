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
;;; Namespaces are template-protocol's TEMPLATE-NAMESPACE (the global
;;; "namespace", (:set-attr …)). The :hf-chat runtime makes HF-CHAT-NAMESPACEs
;;; instead (registry.lisp, "hf-chat:namespace"): transformers'
;;; TemplateNamespace, which refuses an attribute whose name starts with "_",
;;; both when it is made (namespace(_x=1): TEMPLATE-RENDER-ERROR) and in
;;; TEMPLATE-SET-ATTRIBUTE (TEMPLATE-RENDER-ERROR whose CONTINUE skips the
;;; assignment, as for any refused :set-attr).

(defgeneric jinja-string (value)
  (:documentation "VALUE as Python's str() (file header)."))

(defmethod jinja-string (value)
  (declare (ignore value))
  (%stub "jinja-string"))

(defclass hf-chat-namespace (template-protocol:template-namespace)
  ()
  (:documentation "transformers' namespace(): no attribute names starting
with \"_\" (file header)."))

(defmethod template-protocol:template-set-attribute ((object hf-chat-namespace) name value)
  (declare (ignore name value))
  (%stub "the hf-chat namespace's attribute check"))
