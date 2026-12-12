(in-package #:template-backend-jinja)

;;; Python's value rules over template-protocol's data model (values.lisp
;;; header): str() and repr(), equality and ordering, iteration, lengths,
;;; whitespace, and Python's TypeError as a TEMPLATE-RENDER-ERROR. Used by
;;; JINJA-STRING (values.lisp) and the runtime (registry.lisp).

;;; ---- Errors ----

(defun %python-error (control &rest arguments)
  "Signal Python's TypeError / ValueError as TEMPLATE-RENDER-ERROR with the
message. USE-VALUE: the value of the failing expression; CONTINUE: undefined
(template-protocol's restarts for render errors)."
  (restart-case (error 'template-protocol:template-render-error
                       :message (apply #'format nil control arguments))
    (use-value (value)
      :report "Use a value for the failing expression."
      value)
    (continue ()
      :report "Treat the failing expression as undefined."
      (make-instance 'template-protocol:template-undefined))))

;;; ---- Tuples ----
;;;
;;; The data model has no tuple. JINJA-TUPLE is the backend's own: the value
;;; of the global "tuple" (the parser lowers (a, b) to it) and of the pairs of
;;; dict.items(), |items and dictsort. It is a Python sequence everywhere here
;;; (%SEQUENCE-P, %SEQ), and template-protocol 0.2.3 sees it as one through
;;; its generic data access (methods below). str() / repr() print it as Python
;;; does: (1, 2), (1,), ().

(defstruct (jinja-tuple (:constructor %make-jinja-tuple (items))
                        (:predicate %tuple-p)
                        (:copier nil))
  (items #() :type simple-vector :read-only t))

(defun %tuple (&rest items)
  "Python's tuple of ITEMS."
  (%make-jinja-tuple (coerce items 'simple-vector)))

(defun %seq (x)
  "The elements of the Python sequence X: a tuple's items vector, else X."
  (if (%tuple-p x) (jinja-tuple-items x) x))

;;; ---- Kinds of values ----

(declaim (inline %undefined-p %none-p %truthy))

(defun %undefined-p (x) (typep x 'template-protocol:template-undefined))
(defun %none-p (x) (eq x :null))
(defun %truthy (x) (template-protocol:template-truthy-p x))

(defun %undefined (&optional name)
  (make-instance 'template-protocol:template-undefined :name name))

(defun %mapping-p (x)
  (or (hash-table-p x) (template-protocol:template-dict-p x)))

(defun %sequence-p (x)
  "A Python list: a vector that is not a string, or a proper list (not NIL,
which is False)."
  (or (and (vectorp x) (not (stringp x)))
      (and (consp x) (null (cdr (last x))))
      (%tuple-p x)))

(defun %bool-p (x) (or (eq x t) (null x)))

(defun %number-value (x)
  "X as a Python number (True 1, False 0), or NIL."
  (cond ((realp x) x)
        ((eq x t) 1)
        ((null x) 0)
        (t nil)))

(defun %py-type-name (x)
  (cond ((stringp x) "str")
        ((%bool-p x) "bool")
        ((integerp x) "int")
        ((realp x) "float")
        ((%none-p x) "NoneType")
        ((%undefined-p x) "Undefined")
        ((%mapping-p x) "dict")
        ((%tuple-p x) "tuple")
        ((%sequence-p x) "list")
        ((template-protocol:template-namespace-p x) "Namespace")
        ((typep x 'template-protocol:template-module) "TemplateModule")
        ((typep x 'template-protocol:template-macro) "Macro")
        (t (string-downcase (princ-to-string (type-of x))))))

;;; ---- Mappings ----

(defun %key-string (key)
  "A mapping key as data: a keyword key is its downcased name."
  (if (and (keywordp key) (not (eq key :null)))
      (string-downcase (symbol-name key))
      key))

(defun %mapping-entries (x)
  "The (key . value) entries of a mapping (hash table, TEMPLATE-DICT or
namespace) in its own order, keyword keys as strings."
  (cond ((hash-table-p x)
         (let ((entries '()))
           (maphash (lambda (k v) (push (cons (%key-string k) v) entries)) x)
           (nreverse entries)))
        ((template-protocol:template-dict-p x)
         (let ((entries (template-protocol:template-dict-entries x)))
           (if (and (consp entries) (consp (first entries)))
               (loop for (k . v) in entries collect (cons (%key-string k) v))
               (loop for (k v) on entries by #'cddr collect (cons (%key-string k) v)))))
        ((template-protocol:template-namespace-p x)
         (template-protocol:template-namespace-attributes x))
        (t '())))

;;; ---- Iteration and length ----

(defun %py-items (x &optional (what "object"))
  "The items Python's iter(X) yields, as a list: characters of a string (as
strings), elements of a sequence, keys of a mapping; nothing for undefined.
Anything else: TypeError."
  (cond ((stringp x) (map 'list #'string x))
        ((%sequence-p x) (coerce (%seq x) 'list))
        ((%mapping-p x) (mapcar #'car (%mapping-entries x)))
        ((%undefined-p x) '())
        (t (%python-error "'~A' ~A is not iterable" (%py-type-name x) what))))

(defun %py-len (x)
  (cond ((stringp x) (length x))
        ((%sequence-p x) (length (%seq x)))
        ((%mapping-p x) (length (%mapping-entries x)))
        ((%undefined-p x) 0)
        (t (%python-error "object of type '~A' has no len()" (%py-type-name x)))))

;;; ---- Equality and ordering ----

(defun %py-eq (a b)
  "Python's ==."
  (let ((na (%number-value a)) (nb (%number-value b)))
    (cond ((and na nb (or (realp a) (realp b) (and (%bool-p a) (%bool-p b))))
           (= na nb))
          ((and (stringp a) (stringp b)) (string= a b))
          ((or (stringp a) (stringp b)) nil)
          ((and (%sequence-p a) (%sequence-p b))
           (and (eq (%tuple-p a) (%tuple-p b))
                (let ((a (%seq a)) (b (%seq b)))
                  (and (= (length a) (length b))
                       (every #'%py-eq (coerce a 'list) (coerce b 'list))))))
          ((and (%mapping-p a) (%mapping-p b))
           (let ((ea (%mapping-entries a)) (eb (%mapping-entries b)))
             (and (= (length ea) (length eb))
                  (every (lambda (e)
                           (let ((other (assoc (car e) eb :test #'%py-eq)))
                             (and other (%py-eq (cdr e) (cdr other)))))
                         ea))))
          ((and (%undefined-p a) (%undefined-p b)) t)
          (t (eql a b)))))

(defun %py-lt (a b)
  "Python's <. Uncomparable values: TypeError."
  (let ((na (%number-value a)) (nb (%number-value b)))
    (cond ((and na nb) (< na nb))
          ((and (stringp a) (stringp b)) (and (string< a b) t))
          ((and (%sequence-p a) (%sequence-p b))
           (let ((a (%seq a)) (b (%seq b)))
             (loop for x in (coerce a 'list)
                   for y in (coerce b 'list)
                   unless (%py-eq x y) do (return (%py-lt x y))
                   finally (return (< (length a) (length b))))))
          (t (%python-error "'<' not supported between instances of '~A' and '~A'"
                            (%py-type-name a) (%py-type-name b))))))

(defun %py-in (item container)
  "Python's ITEM in CONTAINER."
  (cond ((stringp container)
         (unless (stringp item)
           (%python-error "'in <string>' requires string as left operand, not ~A"
                          (%py-type-name item)))
         (and (search item container) t))
        ((%sequence-p container)
         (and (find item (coerce (%seq container) 'list) :test #'%py-eq) t))
        ((%mapping-p container)
         (and (assoc item (%mapping-entries container) :test #'%py-eq) t))
        ((%undefined-p container) nil)
        (t (%python-error "argument of type '~A' is not iterable"
                          (%py-type-name container)))))

;;; ---- Whitespace and characters ----

(defun %py-space-p (c)
  "Python's str.isspace() for one character (also regex \\s on str)."
  (let ((code (char-code c)))
    (or (<= 9 code 13) (<= 28 code 32) (= code #x85) (= code #xa0) (= code #x1680)
        (<= #x2000 code #x200a) (= code #x2028) (= code #x2029) (= code #x202f)
        (= code #x205f) (= code #x3000))))

(defun %py-word-char-p (c)
  "Regex \\w on str: letters, digits and underscore."
  (or (alphanumericp c) (char= c #\_)))

(defun %py-strip (s chars &key (left t) (right t))
  "Python's str.strip / lstrip / rstrip: CHARS NIL or :null is whitespace."
  (let ((test (if (or (null chars) (%none-p chars))
                  #'%py-space-p
                  (let ((set (if (stringp chars)
                                 chars
                                 (%python-error "strip arg must be None or str"))))
                    (lambda (c) (find c set)))))
        (start 0) (end (length s)))
    (when left
      (loop while (and (< start end) (funcall test (char s start))) do (incf start)))
    (when right
      (loop while (and (> end start) (funcall test (char s (1- end)))) do (decf end)))
    (subseq s start end)))

(defun %py-splitlines (s)
  "Python's str.splitlines() (no keepends)."
  (let ((lines '()) (start 0) (i 0) (n (length s)))
    (loop while (< i n)
          do (let* ((c (char s i)) (code (char-code c)))
               (cond ((and (char= c #\Return) (< (1+ i) n) (char= (char s (1+ i)) #\Newline))
                      (push (subseq s start i) lines)
                      (setf i (+ i 2) start i))
                     ((or (<= 10 code 13) (<= 28 code 30) (= code #x85)
                          (= code #x2028) (= code #x2029))
                      (push (subseq s start i) lines)
                      (setf i (1+ i) start i))
                     (t (incf i)))))
    (when (< start n) (push (subseq s start) lines))
    (nreverse lines)))

(defun %cased-p (c) (both-case-p c))

(defun %py-title (s)
  "Python's str.title()."
  (let ((out (make-string (length s))) (previous-cased nil))
    (dotimes (i (length s) out)
      (let ((c (char s i)))
        (cond ((%cased-p c)
               (setf (char out i) (if previous-cased (char-downcase c) (char-upcase c))
                     previous-cased t))
              (t (setf (char out i) c previous-cased nil)))))))

(defun %py-capitalize (s)
  (if (zerop (length s))
      s
      (concatenate 'string (string (char-upcase (char s 0))) (string-downcase (subseq s 1)))))

;;; ---- str() and repr() ----

(defun %float-special (x)
  "NIL for a finite float, else \"nan\", \"inf\" or \"-inf\"."
  #+sbcl (cond ((sb-ext:float-nan-p x) "nan")
               ((sb-ext:float-infinity-p x) (if (plusp x) "inf" "-inf"))
               (t nil))
  #-sbcl (cond ((/= x x) "nan")
               ((> (abs x) most-positive-double-float) (if (plusp x) "inf" "-inf"))
               (t nil)))

(defun %py-float-string (x)
  "Python's repr of the float X (= str): json-protocol's Python float writer
for finite floats (float.__repr__), nan / inf / -inf otherwise."
  (let ((x (if (floatp x) x (coerce x 'double-float))))
    (or (%float-special x)
        (json-protocol:encode x :style :python))))

(defun %printable-p (c)
  (let ((code (char-code c)))
    (cond ((< code #x20) nil)
          ((< code #x7f) t)
          ((< code #xa1) nil)
          ((member code '(#xad #x1680 #x2028 #x2029 #x202f #x205f #x3000 #xfeff)) nil)
          ((<= #x2000 code #x200f) nil)
          ((<= #x202a code #x202e) nil)
          ((<= #x2060 code #x206f) nil)
          ((<= #xd800 code #xdfff) nil)
          ((<= #xe000 code #xf8ff) nil)
          (t (graphic-char-p c)))))

(defun %write-string-repr (s stream)
  "Python's repr of the string S."
  (let ((quote (if (and (find #\' s) (not (find #\" s))) #\" #\')))
    (write-char quote stream)
    (loop for c across s
          for code = (char-code c)
          do (cond ((char= c quote) (write-char #\\ stream) (write-char c stream))
                   ((char= c #\\) (write-string "\\\\" stream))
                   ((char= c #\Newline) (write-string "\\n" stream))
                   ((char= c #\Return) (write-string "\\r" stream))
                   ((char= c #\Tab) (write-string "\\t" stream))
                   ((%printable-p c) (write-char c stream))
                   ((< code #x100) (format stream "\\x~(~2,'0x~)" code))
                   ((< code #x10000) (format stream "\\u~(~4,'0x~)" code))
                   (t (format stream "\\U~(~8,'0x~)" code))))
    (write-char quote stream)))

(defun %write-py (x stream repr-p)
  "Write Python's str(X) (REPR-P NIL) or repr(X) to STREAM."
  (cond ((stringp x) (if repr-p (%write-string-repr x stream) (write-string x stream)))
        ((eq x t) (write-string "True" stream))
        ((null x) (write-string "False" stream))
        ((%none-p x) (write-string "None" stream))
        ((integerp x) (format stream "~D" x))
        ((realp x) (write-string (%py-float-string x) stream))
        ((%undefined-p x) (when repr-p (write-string "Undefined" stream)))
        ((characterp x) (%write-py (string x) stream repr-p))
        ((%sequence-p x)
         (let ((tuple-p (%tuple-p x)) (first t))
           (write-char (if tuple-p #\( #\[) stream)
           (map nil (lambda (item)
                      (unless first (write-string ", " stream))
                      (setf first nil)
                      (%write-py item stream t))
                (%seq x))
           (when (and tuple-p (= (length (%seq x)) 1)) (write-char #\, stream))
           (write-char (if tuple-p #\) #\]) stream)))
        ((%mapping-p x) (%write-dict-repr (%mapping-entries x) stream))
        ((template-protocol:template-namespace-p x)
         (write-string "<Namespace " stream)
         (%write-dict-repr (%mapping-entries x) stream)
         (write-string ">" stream))
        ((typep x 'template-protocol:template-module)
         ;; str() of a module is its body's output (Jinja's TemplateModule).
         (if repr-p
             (write-string "<TemplateModule>" stream)
             (write-string (template-protocol:template-string x) stream)))
        ((typep x 'template-protocol:template-macro)
         (format stream "<Macro '~A'>" (template-protocol:template-macro-name x)))
        ((symbolp x) (write-string (string-downcase (symbol-name x)) stream))
        (t (princ x stream))))

(defun %write-dict-repr (entries stream)
  (write-char #\{ stream)
  (loop for ((k . v) . more) on entries
        do (%write-py k stream t)
           (write-string ": " stream)
           (%write-py v stream t)
           (when more (write-string ", " stream)))
  (write-char #\} stream))

(defun %py-str (x)
  "Python's str(X)."
  (if (stringp x)
      x
      (with-output-to-string (s) (%write-py x s nil))))

(defun %py-repr (x)
  "Python's repr(X)."
  (with-output-to-string (s) (%write-py x s t)))

;;; ---- printf-style formatting with a mapping (newstyle gettext) ----

(defun %python-value-p (x)
  "Is X a value Python's str() writes (%WRITE-PY), rather than an emitter's
own value (a safe markup value) to hand over as is?"
  (or (stringp x) (characterp x) (numberp x) (symbolp x)
      (%undefined-p x) (%none-p x) (%sequence-p x) (%mapping-p x)
      (template-protocol:template-namespace-p x)))

(defun %py-format-conversion (emitter value conversion index)
  "One %(key)C conversion of VALUE into EMITTER at :text."
  (case conversion
    (#\s (template-protocol:emit-value
          emitter (if (%python-value-p value) (%py-str value) value) :text))
    (#\r (template-protocol:emit-value emitter (%py-repr value) :text))
    ((#\d #\i #\u)
     (let ((n (%number-value value)))
       (if n
           (template-protocol:emit-value emitter (format nil "~D" (truncate n)) :text)
           (template-protocol:emit-value
            emitter
            (%python-error "%~C format: a real number is required, not ~A"
                           conversion (%py-type-name value))
            :text))))
    (t (%python-error "unsupported format character '~C' (0x~(~X~)) at index ~D"
                      conversion (char-code conversion) index))))

(defun %py-format-into (emitter string lookup)
  "Python's STRING % MAPPING written to EMITTER: literal runs through
EMIT-TEXT, each conversion's value through EMIT-VALUE at :text. LOOKUP maps a
key to (values VALUE FOUND-P). Conversions: %% and %(key)s / r / d / i / u;
anything else is Python's TypeError / ValueError (%PYTHON-ERROR; USE-VALUE
of a missing key supplies its value)."
  (let ((end (length string)) (start 0))
    (flet ((flush (to)
             (when (< start to)
               (template-protocol:emit-text emitter (subseq string start to)))))
      (loop
        (let ((p (position #\% string :start start)))
          (unless p
            (flush end)
            (return))
          (flush p)
          (when (>= (1+ p) end)
            (%python-error "incomplete format")
            (return))
          (let ((c (char string (1+ p))))
            (cond ((char= c #\%)
                   (template-protocol:emit-text emitter "%")
                   (setf start (+ p 2)))
                  ((char= c #\()
                   (let ((close (position #\) string :start (+ p 2))))
                     (when (or (null close) (>= (1+ close) end))
                       (%python-error "incomplete format~:[ key~;~]" close)
                       (return))
                     (let ((key (subseq string (+ p 2) close)))
                       (multiple-value-bind (value found) (funcall lookup key)
                         (%py-format-conversion
                          emitter
                          (if found value (%python-error "KeyError: '~A'" key))
                          (char string (1+ close)) (1+ close))))
                     (setf start (+ close 2))))
                  (t
                   (%python-error "not enough arguments for format string")
                   (return)))))))))

;;; ---- Number parsing (Python's int() and float() of a string) ----

(defun %digit-run-end (s start radix)
  "End of Python's digit run at START: digits of RADIX with single
underscores between them, or NIL when no digit is there."
  (let ((i start) (n (length s)))
    (when (and (< i n) (digit-char-p (char s i) radix))
      (loop
        (loop while (and (< i n) (digit-char-p (char s i) radix)) do (incf i))
        (if (and (< (1+ i) n) (char= (char s i) #\_) (digit-char-p (char s (1+ i)) radix))
            (incf i)
            (return i))))))

(defun %digits-value (s start end radix)
  (parse-integer (remove #\_ (subseq s start end)) :radix radix))

(defun %parse-py-int (string base)
  "Python's int(STRING, BASE), or NIL when it would raise ValueError."
  (let* ((s (%py-strip string nil)) (n (length s)) (i 0) (sign 1))
    (when (and (< i n) (find (char s i) "+-"))
      (when (char= (char s i) #\-) (setf sign -1))
      (incf i))
    (let ((radix base))
      (when (and (< (1+ i) n) (char= (char s i) #\0))
        (let ((p (char-downcase (char s (1+ i)))))
          (cond ((and (char= p #\x) (member base '(0 16))) (setf radix 16 i (+ i 2)))
                ((and (char= p #\o) (member base '(0 8))) (setf radix 8 i (+ i 2)))
                ((and (char= p #\b) (member base '(0 2))) (setf radix 2 i (+ i 2))))
          (when (and (/= radix 10) (/= radix base) (< i n) (char= (char s i) #\_))
            (incf i))))
      (when (eql radix 0) (setf radix 10))
      (unless (and (integerp radix) (<= 2 radix 36)) (return-from %parse-py-int nil))
      (when (and (< i n) (char= (char s i) #\_) (/= radix base)) (incf i))
      (let ((end (%digit-run-end s i radix)))
        (and end (= end n) (* sign (%digits-value s i end radix)))))))

(defun %parse-py-float (string)
  "Python's float(STRING) as a double-float, or NIL (ValueError)."
  (let* ((s (%py-strip string nil)) (n (length s)) (i 0) (sign 1))
    (when (and (< i n) (find (char s i) "+-"))
      (when (char= (char s i) #\-) (setf sign -1))
      (incf i))
    (let ((rest (string-downcase (subseq s i))))
      (cond ((member rest '("inf" "infinity") :test #'string=)
             (if (plusp sign)
                 #+sbcl sb-ext:double-float-positive-infinity #-sbcl most-positive-double-float
                 #+sbcl sb-ext:double-float-negative-infinity #-sbcl most-negative-double-float))
            ((string= rest "nan") nil)
            (t
             (let* ((int-end (%digit-run-end s i 10))
                    (mantissa 0) (scale 0) (j (or int-end i)) (any (and int-end t)))
               (when int-end (setf mantissa (%digits-value s i int-end 10)))
               (when (and (< j n) (char= (char s j) #\.))
                 (incf j)
                 (let ((frac-end (%digit-run-end s j 10)))
                   (when frac-end
                     (let ((digits (remove #\_ (subseq s j frac-end))))
                       (setf mantissa (+ (* mantissa (expt 10 (length digits)))
                                         (parse-integer digits))
                             scale (- (length digits))
                             any t
                             j frac-end)))))
               (when any
                 (when (and (< j n) (char-equal (char s j) #\e))
                   (let ((k (1+ j)) (esign 1))
                     (when (and (< k n) (find (char s k) "+-"))
                       (when (char= (char s k) #\-) (setf esign -1))
                       (incf k))
                     (let ((exp-end (%digit-run-end s k 10)))
                       (if exp-end
                           (setf scale (+ scale (* esign (%digits-value s k exp-end 10)))
                                 j exp-end)
                           (return-from %parse-py-float nil)))))
                 (when (= j n)
                   (%rational-to-double (* sign mantissa (expt 10 scale)))))))))))

(defun %rational-to-double (r)
  "R (a rational) as the correctly rounded double-float; out of range: ±inf
(Python's float() of a huge literal)."
  (handler-case (float r 1d0)
    (floating-point-overflow ()
      (if (plusp r)
          #+sbcl sb-ext:double-float-positive-infinity #-sbcl most-positive-double-float
          #+sbcl sb-ext:double-float-negative-infinity #-sbcl most-negative-double-float))
    (error ()
      (if (> (abs r) 1) (if (plusp r) most-positive-double-float most-negative-double-float) 0d0))))
