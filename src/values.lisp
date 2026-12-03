(in-package #:template-backend-jinja)

;;; Python values (brief: "Jinja for chat templates": exact output needs
;;; Python's value rules). Data model: template-protocol's (json-protocol's):
;;; hash tables and TEMPLATE-DICTs are dicts (insertion order), vectors and
;;; lists are lists, :null None, NIL False, T True, strings str, integers
;;; int, floats float, TEMPLATE-UNDEFINED Jinja's Undefined.
;;;
;;; JINJA-STRING value → string: Python's str() as Jinja's |string applies it:
;;;   None "None", True "True", False "False", undefined "",
;;;   int digits, float repr ("1.0", "0.1", "1e+20", "0.30000000000000004"),
;;;   str itself, list "[1, 'a', None]", dict "{'a': 1}" (repr of the items:
;;;   strings quoted as Python repr does, ' preferred, " when the string
;;;   holds ' and no "), a JINJA-NAMESPACE "<Namespace {...}>" (unspecified
;;;   beyond the prefix).
;;;
;;; JINJA-NAMESPACE  Jinja's namespace() (transformers' TemplateNamespace):
;;;   attributes in a hash table (EQUAL, insertion order). (:get ns "a")
;;;   reads one (TEMPLATE-GET: missing → undefined). Method "jinja:set"
;;;   (ns name value) sets one and returns ""; a name starting with "_" is a
;;;   TEMPLATE-RENDER-ERROR (transformers refuses them).
;;; JINJA-BUFFER  collected output of a macro, block set or call block
;;;   (parser.lisp, "OUTPUT TARGETS"). Method "jinja:write" (buffer string)
;;;   appends STRING (a non-string is written as JINJA-STRING) and returns "";
;;;   "jinja:string" (buffer) returns everything written so far.
;;; Both classes are data: only TEMPLATE-GET and the registered methods
;;; reach them.

(defgeneric jinja-string (value)
  (:documentation "VALUE as Python's str() (file header)."))

(defmethod jinja-string (value)
  (declare (ignore value))
  (%stub "jinja-string"))

(defclass jinja-namespace ()
  ((attributes :initform (make-hash-table :test 'equal)
               :reader jinja-namespace-attributes))
  (:documentation "Jinja's namespace(): mutable attributes (file header)."))

(defmethod template-protocol:template-get ((object jinja-namespace) key)
  (multiple-value-bind (value found) (gethash key (jinja-namespace-attributes object))
    (if found
        (values value t)
        (values (make-instance 'template-protocol:template-undefined :name key) nil))))

(defclass jinja-buffer ()
  ((stream :initform (make-string-output-stream) :reader %buffer-stream)
   (text :initform "" :accessor %buffer-text))
  (:documentation "Output collected by a macro, block set or call block."))
