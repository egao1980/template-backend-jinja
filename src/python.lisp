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

(defun %protocol-answer (thunk control &rest args)
  "THUNK's value: a template-protocol data GF asked about a value Python's
rules do not cover. Its default methods refuse such a value with
TEMPLATE-RENDER-ERROR; that is Python's TypeError, CONTROL and ARGS."
  (handler-case (funcall thunk)
    (template-protocol:template-render-error ()
      (apply #'%python-error control args))))

(defun %py-items (x &optional (what "object"))
  "The items Python's iter(X) yields, as a list: characters of a string (as
strings), elements of a sequence, keys of a mapping; nothing for undefined.
Anything else: its TEMPLATE-ITEMS (#37: a backend value, such as an
emitter's safe markup, iterates through its own method), or when it has
none, TypeError."
  (cond ((stringp x) (map 'list #'string x))
        ((%sequence-p x) (coerce (%seq x) 'list))
        ((%mapping-p x) (mapcar #'car (%mapping-entries x)))
        ((%undefined-p x) '())
        (t (coerce (%protocol-answer (lambda () (template-protocol:template-items x))
                                     "'~A' ~A is not iterable" (%py-type-name x) what)
                   'list))))

(defun %py-len (x)
  "Python's len(X). Values outside the Python data model: their
TEMPLATE-LENGTH (#37), or TypeError when they have none."
  (cond ((stringp x) (length x))
        ((%sequence-p x) (length (%seq x)))
        ((%mapping-p x) (length (%mapping-entries x)))
        ((%undefined-p x) 0)
        (t (%protocol-answer (lambda () (template-protocol:template-length x))
                             "object of type '~A' has no len()" (%py-type-name x)))))

;;; ---- Equality and ordering ----

(defun %py-eq (a b)
  "Python's ==. A keyword (not :NULL) is the string of its downcased name, as
a keyword key is (template-protocol's data model; #33)."
  (let ((a (%key-string a)) (b (%key-string b)))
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
            (t (eql a b))))))

(defun %py-lt (a b)
  "Python's <. Uncomparable values: TypeError. Keywords as in %PY-EQ."
  (let ((a (%key-string a)) (b (%key-string b)))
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
                              (%py-type-name a) (%py-type-name b)))))))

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

(defvar *repr-open* '()
  "The containers %WRITE-PY is writing, innermost first: one met again is
written as Python's reprlib marks it (#32).")

(defparameter +max-repr-depth+ 1000
  "Python's recursion limit: containers nested deeper are not written
(RecursionError), so no hostile value exhausts the control stack.")

(defun %call-in-container (x thunk)
  "Run THUNK with X open; deeper than +MAX-REPR-DEPTH+: RecursionError."
  (when (>= (length *repr-open*) +max-repr-depth+)
    (%python-error "maximum recursion depth exceeded while getting the repr of an object"))
  (let ((*repr-open* (cons x *repr-open*)))
    (funcall thunk)))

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
           (if (member x *repr-open* :test #'eq)
               (write-string (if tuple-p "(...)" "[...]") stream)
               (%call-in-container
                x (lambda ()
                    (write-char (if tuple-p #\( #\[) stream)
                    (map nil (lambda (item)
                               (unless first (write-string ", " stream))
                               (setf first nil)
                               (%write-py item stream t))
                         (%seq x))
                    (when (and tuple-p (= (length (%seq x)) 1)) (write-char #\, stream))
                    (write-char (if tuple-p #\) #\]) stream))))))
        ((%mapping-p x)
         (if (member x *repr-open* :test #'eq)
             (write-string "{...}" stream)
             (%call-in-container x (lambda () (%write-dict-repr (%mapping-entries x) stream)))))
        ((template-protocol:template-namespace-p x)
         (write-string "<Namespace " stream)
         (if (member x *repr-open* :test #'eq)
             (write-string "{...}" stream)
             (%call-in-container x (lambda () (%write-dict-repr (%mapping-entries x) stream))))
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

(defun %pad (s width left)
  "S padded with spaces to WIDTH, on the right when LEFT."
  (if (and width (< (length s) width))
      (let ((fill (make-string (- width (length s)) :initial-element #\Space)))
        (if left (concatenate 'string s fill) (concatenate 'string fill s)))
      s))

(defun %py-ascii (s)
  "Python's ascii(): repr with every non-ASCII character escaped."
  (with-output-to-string (out)
    (loop for c across s
          for code = (char-code c)
          do (cond ((< code #x80) (write-char c out))
                   ((< code #x100) (format out "\\x~(~2,'0x~)" code))
                   ((< code #x10000) (format out "\\u~(~4,'0x~)" code))
                   (t (format out "\\U~(~8,'0x~)" code))))))

(defun %fixed-digits (r precision)
  "The non-negative rational R as Python's %.PRECISIONf digits: rounded half to
even on the exact value."
  (let* ((n (round (* r (expt 10 precision))))
         (s (format nil "~D" n)))
    (if (zerop precision)
        s
        (let ((s (if (<= (length s) precision)
                     (concatenate 'string
                                  (make-string (- (1+ precision) (length s)) :initial-element #\0)
                                  s)
                     s)))
          (concatenate 'string (subseq s 0 (- (length s) precision)) "."
                       (subseq s (- (length s) precision)))))))

(defun %exponent-digits (r precision)
  "The positive rational R as Python's %.PRECISIONe: (values DIGITS EXPONENT),
DIGITS the PRECISION + 1 significant digits rounded half to even."
  (let ((k (floor (log (float r 1d0) 10))))
    (loop while (> (expt 10 k) r) do (decf k))
    (loop while (<= (expt 10 (1+ k)) r) do (incf k))
    (let ((n (round (/ r (expt 10 (- k precision))))))
      (when (>= n (expt 10 (1+ precision)))
        (setf n (round n 10))
        (incf k))
      (values (format nil "~D" n) k))))

(defun %py-format-float (x conversion precision alternate)
  "The magnitude of the double X for %f %F %e %E %g %G, no sign."
  (let ((special (%float-special x)))
    (when special
      (let ((s (string-left-trim "-" special)))
        (return-from %py-format-float
          (if (upper-case-p conversion) (string-upcase s) s)))))
  (let* ((r (abs (rational x)))
         (upper (upper-case-p conversion))
         (p (or precision 6)))
    (flet ((fixed (p)
             (let ((s (%fixed-digits r p)))
               (if (and alternate (zerop p)) (concatenate 'string s ".") s)))
           (exponential (p)
             (multiple-value-bind (digits k)
                 (if (zerop r)
                     (values (make-string (1+ p) :initial-element #\0) 0)
                     (%exponent-digits r p))
               (format nil "~A~:[~;.~]~A~:[e~;E~]~:[+~;-~]~2,'0D"
                       (subseq digits 0 1) (or (plusp p) alternate) (subseq digits 1)
                       upper (minusp k) (abs k))))
           (strip (s)
             (if (or alternate (not (find #\. s)))
                 s
                 (let* ((e (position-if (lambda (c) (char-equal c #\e)) s))
                        (mantissa (string-right-trim "." (string-right-trim "0" (subseq s 0 (or e (length s)))))))
                   (concatenate 'string mantissa (if e (subseq s e) ""))))))
      (ecase (char-downcase conversion)
        (#\f (fixed p))
        (#\e (exponential p))
        (#\g (let* ((p (if (zerop p) 1 p))
                    (k (if (zerop r) 0 (nth-value 1 (%exponent-digits r (1- p))))))
               (strip (if (and (<= -4 k) (< k p))
                          (fixed (- p 1 k))
                          (exponential (1- p))))))))))

(defun %py-format-spec (value conversion flags width precision position)
  "One printf-style conversion of VALUE (Python's str % args): a string, or
for %s of an emitter's own value (a safe markup value) with no width or
precision, the value itself. FLAGS a string of #0- + characters."
  (let ((left (find #\- flags))
        (alternate (find #\# flags)))
    (flet ((signed (negative body prefix)
             ;; sign, then prefix and digits; zero padding goes after the sign
             (let* ((sign (cond (negative "-") ((find #\+ flags) "+") ((find #\Space flags) " ") (t "")))
                    (s (concatenate 'string prefix body)))
               (if (and width (find #\0 flags) (not left)
                        (< (+ (length sign) (length s)) width))
                   (concatenate 'string sign prefix
                                (make-string (- width (length sign) (length s)) :initial-element #\0)
                                body)
                   (%pad (concatenate 'string sign s) width left))))
           (number (what)
             (or (%number-value value)
                 (%python-error "%~C format: ~A is required, not ~A"
                                conversion what (%py-type-name value)))))
      (case conversion
        (#\s (if (and (not (%python-value-p value)) (null width) (null precision))
                 value
                 (let ((s (%py-str value)))
                   (%pad (if (and precision (< precision (length s))) (subseq s 0 precision) s)
                         width left))))
        ((#\r #\a) (let ((s (if (char= conversion #\r) (%py-repr value) (%py-ascii (%py-repr value)))))
                     (%pad (if (and precision (< precision (length s))) (subseq s 0 precision) s)
                           width left)))
        ((#\d #\i #\u)
         (let* ((n (truncate (number "a real number")))
                (digits (format nil "~D" (abs n))))
           (when (and precision (< (length digits) precision))
             (setf digits (concatenate 'string
                                       (make-string (- precision (length digits)) :initial-element #\0)
                                       digits)))
           (signed (minusp n) digits "")))
        ((#\x #\X #\o)
         (let ((n (number "an integer")))
           (unless (integerp n)
             (%python-error "%~C format: an integer is required, not ~A" conversion (%py-type-name value)))
           (let ((digits (format nil (if (char= conversion #\o) "~O" "~X") (abs n))))
             (signed (minusp n)
                     (if (char= conversion #\x) (string-downcase digits) digits)
                     (if alternate
                         (case conversion (#\x "0x") (#\X "0X") (t "0o"))
                         "")))))
        ((#\f #\F #\e #\E #\g #\G)
         (let ((x (float (number "a real number") 1d0)))
           (signed (or (minusp x) (and (zerop x) (minusp (float-sign x))))
                   (%py-format-float x conversion precision alternate) "")))
        (#\c (let ((c (cond ((and (stringp value) (= (length value) 1)) value)
                            ((and (integerp value) (<= 0 value #x10FFFF)) (string (code-char value)))
                            ((integerp value) (%python-error "%c arg not in range(0x110000)"))
                            (t (%python-error "%c requires an int or a unicode character, not ~A"
                                              (%py-type-name value))))))
               (%pad c width left)))
        (t (%python-error "unsupported format character '~C' (0x~(~X~)) at index ~D"
                          conversion (char-code conversion) position))))))

(defun %py-format-into (emitter string lookup &optional (positional nil positional-p) mapping-p)
  "Python's STRING % ARGS written to EMITTER: literal runs through EMIT-TEXT,
each conversion's value through EMIT-VALUE at :text. LOOKUP maps a key to
(values VALUE FOUND-P) (NIL: no mapping). POSITIONAL, when given, is the list
of positional arguments; MAPPING-P says it is the one mapping argument (no
'not all arguments converted' check). Conversions: %% and %[(key)][flags]
[width][.precision]C, C one of s r a d i u o x X e E f F g G c, width and
precision a number or * (%PY-FORMAT-SPEC; both count against :value-size).
Errors are Python's TypeError / ValueError (%PYTHON-ERROR; USE-VALUE of a
missing key supplies its value)."
  (let ((end (length string)) (start 0) (args positional))
    (labels ((flush (to)
               (when (< start to)
                 (template-protocol:emit-text emitter (subseq string start to))))
             (fail (control &rest arguments)
               (apply #'%python-error control arguments)
               (return-from %py-format-into))
             (next-arg ()
               (if args (pop args) (fail "not enough arguments for format string")))
             (star ()
               (let ((n (next-arg)))
                 (if (integerp n) n (fail "* wants int"))))
             (size (n)
               (template-protocol:check-template-limit :value-size n)
               n))
      (loop
        (let ((p (position #\% string :start start)))
          (unless p
            (flush end)
            (return))
          (flush p)
          (let ((i (1+ p)) (key nil) (flags "") (width nil) (precision nil))
            (flet ((at () (if (< i end) (char string i) (fail "incomplete format")))
                   (number-at ()
                     (let ((e (or (position-if-not #'digit-char-p string :start i) end)))
                       (when (> (- e i) 18) (fail "width too big"))
                       (prog1 (if (= e i) 0 (parse-integer string :start i :end e))
                         (setf i e)))))
              (cond
                ((char= (at) #\%)
                 (template-protocol:emit-text emitter "%")
                 (setf start (+ p 2)))
                (t
                 (when (char= (at) #\()
                   (let ((close (position #\) string :start (1+ i))))
                     (unless close (fail "incomplete format key"))
                     (setf key (subseq string (1+ i) close) i (1+ close))))
                 (loop while (find (at) "#0- +")
                       do (setf flags (concatenate 'string flags (string (at))))
                          (incf i))
                 (cond ((char= (at) #\*)
                        (setf width (star))
                        (incf i)
                        (when (minusp width)
                          (setf flags (concatenate 'string flags "-") width (- width))))
                       ((digit-char-p (at)) (setf width (number-at))))
                 (when (char= (at) #\.)
                   (incf i)
                   (if (char= (at) #\*)
                       (progn (setf precision (max 0 (star))) (incf i))
                       (setf precision (number-at))))
                 (loop while (find (at) "hlL") do (incf i))
                 (let* ((conversion (at))
                        (value (cond (key
                                      (unless lookup (fail "format requires a mapping"))
                                      (multiple-value-bind (value found) (funcall lookup key)
                                        (if found value (%python-error "KeyError: '~A'" key))))
                                     (positional-p (next-arg))
                                     (t (fail "not enough arguments for format string")))))
                   (when width (size width))
                   (when precision (size precision))
                   (template-protocol:emit-value
                    emitter (%py-format-spec value conversion flags width precision i) :text))
                 (setf start (1+ i))))))))
      (when (and positional-p (not mapping-p) args)
        (fail "not all arguments converted during string formatting")))))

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

(defun %over-integer-digits-p (count)
  "Is COUNT digits over the render's :integer-digits limit? A question, not a
limit hit: Python's int() raises ValueError there and the caller goes on."
  (handler-case (progn (template-protocol:check-template-limit :integer-digits count) nil)
    (template-protocol:template-limit-exceeded () t)))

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
        (and end (= end n)
             ;; Python's int_max_str_digits (#30): more digits than the render's
             ;; :integer-digits is Python's ValueError, found before the quadratic
             ;; parse; Jinja's int filter then falls back to float().
             (not (and (not (member radix '(2 4 8 16 32)))
                       (%over-integer-digits-p (- end i (count #\_ s :start i :end end)))))
             (* sign (%digits-value s i end radix)))))))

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
                    (digits (if int-end (remove #\_ (subseq s i int-end)) ""))
                    (point-shift 0) (j (or int-end i)) (any (and int-end t)))
               (when (and (< j n) (char= (char s j) #\.))
                 (incf j)
                 (let ((frac-end (%digit-run-end s j 10)))
                   (when frac-end
                     (let ((frac (remove #\_ (subseq s j frac-end))))
                       (setf digits (concatenate 'string digits frac)
                             point-shift (- (length frac))
                             any t
                             j frac-end)))))
               (when any
                 (let ((exponent "") (esign 1))
                   (when (and (< j n) (char-equal (char s j) #\e))
                     (let ((k (1+ j)))
                       (when (and (< k n) (find (char s k) "+-"))
                         (when (char= (char s k) #\-) (setf esign -1))
                         (incf k))
                       (let ((exp-end (%digit-run-end s k 10)))
                         (if exp-end
                             (setf exponent (remove #\_ (subseq s k exp-end))
                                   j exp-end)
                             (return-from %parse-py-float nil)))))
                   (when (= j n)
                     (* sign (%decimal-to-double digits point-shift exponent esign)))))))))))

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

(defun %decimal-to-double (digits point-shift exponent-digits exponent-sign)
  "The double nearest DIGITS × 10^(POINT-SHIFT + EXPONENT-SIGN × EXPONENT-DIGITS),
DIGITS and EXPONENT-DIGITS strings of decimal digits (no underscores;
EXPONENT-DIGITS may be empty). Cost bounded by a constant, whatever the
lengths (#29): out of the double range is ±inf / 0.0 at once, and digits past
the 800th only decide rounding (a sticky digit)."
  (let* ((start (or (position #\0 digits :test-not #'char=) (length digits)))
         (end (1+ (or (position #\0 digits :test-not #'char= :from-end t) (1- start))))
         (k (- end start)))
    (when (zerop k)
      (return-from %decimal-to-double 0d0))
    (let* ((e-start (or (position #\0 exponent-digits :test-not #'char=)
                        (length exponent-digits)))
           (e-length (- (length exponent-digits) e-start)))
      (when (> e-length 15)
        (return-from %decimal-to-double
          (if (plusp exponent-sign) (%rational-to-double (expt 10 400)) 0d0)))
      (let* ((exponent (if (zerop e-length) 0 (parse-integer exponent-digits :start e-start)))
             (scale (+ point-shift (- (length digits) end) (* exponent-sign exponent)))
             (magnitude (+ k scale)))
        (cond ((> magnitude 310) (%rational-to-double (expt 10 400)))
              ((< magnitude -330) 0d0)
              ((> k 800)
               (%rational-to-double
                (* (1+ (* 10 (parse-integer digits :start start :end (+ start 800))))
                   (expt 10 (+ scale (- k 800) -1)))))
              (t (%rational-to-double
                  (* (parse-integer digits :start start :end end) (expt 10 scale)))))))))
