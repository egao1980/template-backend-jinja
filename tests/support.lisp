(in-package #:template-backend-jinja/tests)

;;; Test support: IR helpers, the corpus reader, rendering in both modes.
;;; Public API only.

;;; ---- C-style escapes ----

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun c (string)
    "STRING with the C escapes \\n, \\r, \\t and \\\\ turned into the characters
they name. CL string literals have no such escapes (\"a\\n\" reads as \"an\"),
so table rows that need line breaks are written #.(c \"a\\\\n\")."
    (with-output-to-string (out)
      (let ((i 0)
            (n (length string)))
        (loop while (< i n)
              do (let ((ch (char string i)))
                   (cond ((and (char= ch #\\) (< (1+ i) n))
                          (let ((next (char string (1+ i))))
                            (write-char (case next
                                          (#\n #\Newline)
                                          (#\r #\Return)
                                          (#\t #\Tab)
                                          (t next))
                                        out))
                          (incf i 2))
                         (t
                          (write-char ch out)
                          (incf i)))))))))

;;; ---- IR ----

(defun strip-positions (x)
  "X without any (:at LINE COLUMN) element, at any depth."
  (if (and (consp x) (handler-case (list-length x) (type-error () nil)))
      (mapcar #'strip-positions
              (remove-if (lambda (e)
                           (and (consp e) (eq (car e) :at)
                                (handler-case (= (length e) 3) (type-error () nil))
                                (integerp (second e)) (integerp (third e))))
                         x))
      x))

(defun parse (source &optional (syntax :jinja))
  "The IR of SOURCE, positions removed."
  (strip-positions (tp:parse-template syntax source :name "t")))

(defun body (source &optional (syntax :jinja))
  "The body ops of SOURCE's IR, positions removed."
  (cddr (parse source syntax)))

(defun s (x) `(:filter "string" ,x))
(defun v (name) `(:var ,name))

;;; ---- data ----

(defun data (x)
  "Corpus data → the template data model: (:dict (K V)...) an EQUAL hash
table in order, #(...) a vector, :true T, :false NIL, :null :null."
  (cond ((and (consp x) (eq (car x) :dict))
         (let ((h (make-hash-table :test 'equal)))
           (loop for (k val) in (cdr x) do (setf (gethash k h) (data val)))
           h))
        ((and (vectorp x) (not (stringp x))) (map 'vector #'data x))
        ((eq x :true) t)
        ((eq x :false) nil)
        (t x)))

(defun ctx (&rest keys-and-values)
  "A context hash table from alternating names and values."
  (let ((h (make-hash-table :test 'equal)))
    (loop for (k val) on keys-and-values by #'cddr do (setf (gethash k h) val))
    h))

(defun templates-alist (x)
  "Corpus :templates, (:dict (NAME SOURCE)...), as an alist for a string loader."
  (loop for (name source) in (rest x) collect (cons name source)))

;;; ---- corpus files ----

(defparameter *corpus*
  (asdf:system-relative-pathname "template-backend-jinja" "tests/corpus/"))

(defun read-forms (path)
  (with-open-file (in path :external-format :utf-8)
    (let ((*read-eval* nil)
          (*package* (find-package '#:template-backend-jinja/tests)))
      (loop for form = (read in nil in)
            until (eq form in)
            collect form))))

(defun read-text (path)
  "The file at PATH, UTF-8, exactly."
  (with-open-file (in path :external-format :utf-8)
    (let ((out (make-string (file-length in))))
      (subseq out 0 (read-sequence out in)))))

(defun corpus-syntax (option)
  ":hf-chat, or a plist of JINJA-SYNTAX initargs (Jinja's runtime) → a
syntax designator."
  (if (keywordp option)
      option
      (apply #'make-instance 'j:jinja-syntax option)))

;;; ---- rendering ----

(defparameter +fixed-now+ '(2026 7 4 9 5 3)
  "The clock of the corpora (tools/gen_corpus.py FIXED_NOW).")

(defparameter +modes+ '(:compile :interpret))

(defun hf-chat-p (syntax)
  (or (eq syntax :hf-chat) (typep syntax 'j:hf-chat-syntax)))

(defun render-in (mode source context &key (syntax :jinja) templates)
  "Render SOURCE over CONTEXT in compile MODE with a fresh environment of
SYNTAX's kind (MAKE-HF-CHAT-ENVIRONMENT or MAKE-JINJA-ENVIRONMENT).
TEMPLATES, an alist (name . source), is the environment's loader."
  (let ((tp:*template-compile-mode* mode)
        (j:*strftime-now* +fixed-now+)
        (loader (tp:make-string-loader templates)))
    (tp:render-template
     (tp:compile-template source :syntax syntax
                                 :env (if (hf-chat-p syntax)
                                          (j:make-hf-chat-environment :cache nil :loader loader)
                                          (j:make-jinja-environment :cache nil :loader loader)))
     context)))

(defun outcome (thunk)
  "Run THUNK: (:expected string), (:error message) for a render error,
(:syntax-error line column) for a syntax error, (:undefined-error name) for
an access into an undefined value (NAME the name it stands for),
(:not-found name) for a missing template, or (:other condition)."
  (handler-case (list :expected (funcall thunk))
    (tp:template-syntax-error (c)
      (list :syntax-error (tp:template-error-line c) (tp:template-error-column c)))
    (tp:template-undefined-error (c)
      (list :undefined-error (tp:template-error-variable c)))
    (tp:template-not-found (c)
      (list :not-found (tp:template-error-name c)))
    (tp:template-render-error (c)
      ;; A wrapped error (an operand type error) reads as its cause.
      (list :error (or (tp:template-error-message c)
                       (and (tp:template-error-cause c)
                            (princ-to-string (tp:template-error-cause c))))))
    (error (c) (list :other (princ-to-string c)))))

(defun same-outcome-p (outcome kind value)
  "Does OUTCOME match the corpus entry KIND VALUE? A syntax error matches
on its line. A :compile-error (Python refused the code Jinja generated, so
the template cannot be compiled; VALUE is Python's message and its line is
not the template's) matches any syntax error: the line and column are
error-test.lisp's. A :not-found (VALUE the names Jinja tried) matches a
missing template named among them."
  (case kind
    (:syntax-error (and (eq (first outcome) :syntax-error)
                        (eql (second outcome) value)))
    (:compile-error (eq (first outcome) :syntax-error))
    (:not-found (and (eq (first outcome) :not-found)
                     (find (second outcome) value :test #'equal)))
    (t (and (eq (first outcome) kind)
            (equal (second outcome) value)))))
