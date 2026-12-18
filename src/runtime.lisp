(in-package #:template-backend-jinja)

;;; The bodies of the Jinja runtime's filters, tests, methods and globals
;;; (registry.lisp names and registers them). Jinja 3.1.6's builtins
;;; (filters.py, tests.py, defaults.py, sandbox.py) and transformers'
;;; overrides, over Python's value rules (python.lisp).

(declaim (special *strftime-now*))

;;; ---- Python's calling convention ----
;;;
;;; template-protocol calls an entry with the positional arguments, then
;;; :REST-KEYWORDS and a table of the keyword arguments (registries.lisp;
;;; registry.lisp registers every entry :REST-KEYWORDS T, #33). DEFPY gives a
;;; function Python's positional-or-keyword parameters:
;;;   VAR            required
;;;   (VAR DEFAULT)  optional; DEFAULT is evaluated per call
;;;   &rest VAR      extra positional arguments (*args)
;;;   &kwargs VAR    extra keyword arguments, a plist of name strings (**kwargs)
;;; A keyword argument binds the parameter of the same name, case-sensitively
;;; (default_value= → DEFAULT_VALUE). Binding errors are Python's TypeErrors
;;; (TEMPLATE-RENDER-ERROR).

(defun %reverse-plist (plist)
  "PLIST built by pushing value then key: the pairs in their original order."
  (let ((out '()))
    (loop for (v k) on plist by #'cddr do (setf out (list* k v out)))
    out))

(defun %split-call (args)
  "(values POSITIONAL KEYWORDS), KEYWORDS a plist of name strings and values.
Entries are registered :REST-KEYWORDS T (registry.lisp), so template-protocol
calls them as (positional... :REST-KEYWORDS TABLE): every value before the
marker is positional, keywords in the data included (#33). A Lisp caller
without the marker passes keyword arguments as keywords (template-protocol's
NIL convention): they start at the first keyword that is not :NULL."
  (let ((n (length args)))
    (if (and (>= n 2)
             (eq (nth (- n 2) args) :rest-keywords)
             (hash-table-p (nth (1- n) args)))
        (values (subseq args 0 (- n 2))
                (let ((plist '()))
                  (maphash (lambda (k v) (setf plist (list* v k plist))) (nth (1- n) args))
                  (%reverse-plist plist)))
        (let ((i (position-if (lambda (x) (and (keywordp x) (not (eq x :null)))) args)))
          (if i
              (values (subseq args 0 i)
                      (loop for (k v) on (nthcdr i args) by #'cddr
                            collect (if (symbolp k) (string-downcase (symbol-name k)) k)
                            collect v))
              (values args '()))))))

(defun %bind-python (function-name keys required defaults rest-p kwargs-p args)
  (multiple-value-bind (positional keywords) (%split-call args)
    (let* ((n (length keys))
           (slots (make-array n :initial-element '%unset))
           (extra '())
           (kwrest '()))
      (loop for p in positional
            for i from 0
            do (if (< i n) (setf (aref slots i) p) (push p extra)))
      (when (and extra (not rest-p))
        (%python-error "~A() takes ~D positional arguments but ~D were given"
                       function-name n (length positional)))
      (loop for (k v) on keywords by #'cddr
            do (let ((i (position k keys :test (lambda (name key)
                                                 (string= name (string-downcase (symbol-name key)))))))
                 (cond (i
                        (unless (eq (aref slots i) '%unset)
                          (%python-error "~A() got multiple values for argument '~A'"
                                         function-name k))
                        (setf (aref slots i) v))
                       (kwargs-p (setf kwrest (list* v k kwrest)))
                       (t (%python-error "~A() got an unexpected keyword argument '~A'"
                                         function-name k)))))
      (dotimes (i n)
        (when (eq (aref slots i) '%unset)
          (if (< i required)
              (%python-error "~A() missing required argument: '~(~A~)'"
                             function-name (nth i keys))
              (setf (aref slots i) (nth (- i required) defaults)))))
      (append (coerce slots (quote list))
              (when rest-p (list (nreverse extra)))
              (when kwargs-p (list (%reverse-plist kwrest)))))))

(defmacro defpy (name python-name (&rest params) &body body)
  "Define NAME, a function with Python's parameters PARAMS (file header)."
  (let ((vars '()) (keys '()) (required 0) (defaults '()) rest kwargs)
    (loop while params
          do (let ((p (pop params)))
               (cond ((eq p '&rest) (setf rest (pop params)))
                     ((eq p '&kwargs) (setf kwargs (pop params)))
                     ((consp p)
                      (push (first p) vars)
                      (push (intern (symbol-name (first p)) :keyword) keys)
                      (push (second p) defaults))
                     (t
                      (push p vars)
                      (push (intern (symbol-name p) :keyword) keys)
                      (incf required)))))
    (let ((args (gensym "ARGS")))
      `(defun ,name (&rest ,args)
         (destructuring-bind (,@(reverse vars) ,@(when rest (list rest)) ,@(when kwargs (list kwargs)))
             (%bind-python ,python-name ',(reverse keys) ,required (list ,@(reverse defaults))
                           ,(and rest t) ,(and kwargs t) ,args)
           ,@body)))))

;;; ---- Helpers ----

(defun %none-or-undefined-p (x) (or (%none-p x) (%undefined-p x)))

;;; Value sizes (template-protocol 0.2.4 :value-size, environment.lisp): an
;;; entry that builds a string or sequence from small inputs (join, indent,
;;; replace, sum, tojson's indent) checks the size before building it, as
;;; template-protocol's own "*", "+" and "~" do. Unlimited outside a render
;;; or without the limit.

(defun %check-size (n)
  "Check N characters or elements against the render's :value-size."
  (template-protocol:check-template-limit :value-size n))

(defun %check-string (x what)
  (unless (stringp x)
    (%python-error "~A must be str, not ~A" what (%py-type-name x)))
  x)

(defun %check-integer (x what)
  (cond ((integerp x) x)
        ((eq x t) 1)
        ((null x) 0)
        (t (%python-error "'~A' object cannot be interpreted as an integer (~A)"
                          (%py-type-name x) what))))

(defun %split-string (s separator)
  "S split at every SEPARATOR (a non-empty string)."
  (let ((parts '()) (start 0) (len (length separator)))
    (loop for i = (search separator s :start2 start)
          while i
          do (push (subseq s start i) parts)
             (setf start (+ i len)))
    (push (subseq s start) parts)
    (nreverse parts)))

(defun %lower-key (x)
  "Jinja's ignore_case: a string lowercased, anything else as is."
  (if (stringp x) (string-downcase x) x))

(defun %attribute-parts (attribute)
  (cond ((integerp attribute) (list attribute))
        ((stringp attribute)
         (mapcar (lambda (part)
                   (if (and (plusp (length part)) (every #'digit-char-p part))
                       (parse-integer part)
                       part))
                 (%split-string attribute ".")))
        (t (list attribute))))

(defun %getitem (object key)
  "Jinja's environment.getitem / getattr in the sandbox: the item, or an
undefined named KEY."
  (multiple-value-bind (value found) (template-protocol:template-get object key)
    (if found value (%undefined (if (stringp key) key (princ-to-string key))))))

(defun %attrgetter (attribute &key lower default)
  "Jinja's make_attrgetter: a function of an item. ATTRIBUTE NIL / None: the
item itself. LOWER: ignore_case postprocess. DEFAULT: for undefined parts."
  (let ((parts (if (%none-or-undefined-p attribute) '() (%attribute-parts attribute))))
    (lambda (item)
      (dolist (part parts)
        (setf item (%getitem item part))
        (when (and default (%undefined-p item))
          (setf item default)))
      (if lower (%lower-key item) item))))

(defun %multi-attrgetter (attribute &key lower)
  "Jinja's make_multi_attrgetter: \"a,b\" gives a list key."
  (if (and (stringp attribute) (find #\, attribute))
      (let ((getters (mapcar (lambda (a) (%attrgetter a :lower lower))
                             (%split-string attribute ","))))
        (lambda (item) (mapcar (lambda (g) (funcall g item)) getters)))
      (%attrgetter attribute :lower lower)))

(defun %sorted (items key reverse)
  "Python's sorted(ITEMS, key=KEY, reverse=REVERSE): stable either way."
  (let ((keyed (mapcar (lambda (x) (cons (funcall key x) x)) items)))
    (mapcar #'cdr (stable-sort keyed (if (%truthy reverse)
                                         (lambda (a b) (%py-lt (car b) (car a)))
                                         (lambda (a b) (%py-lt (car a) (car b))))))))

(defun %kwarg (kwargs name)
  "(values VALUE FOUND-P) of NAME in KWARGS, a plist of name strings."
  (loop for (k v) on kwargs by #'cddr
        when (string= k name) do (return (values v t))
        finally (return (values nil nil))))

(defun %entry-keywords (rest-keywords kwargs)
  "KWARGS (a plist of name strings and values) as the keyword tail of an entry
registered with REST-KEYWORDS (template-protocol registries.lisp): NIL, each
name as its existing keyword (never interned; none: TypeError); T or a list,
:REST-KEYWORDS and a table of the names not listed, then the listed ones as
keywords."
  (let ((table (and rest-keywords (make-hash-table :test 'equal)))
        (listed '()))
    (loop for (name value) on kwargs by #'cddr
          do (if (and rest-keywords
                      (not (and (consp rest-keywords)
                                (member name rest-keywords :test #'string=))))
                 (setf (gethash name table) value)
                 (let ((keyword (find-symbol (string-upcase name) :keyword)))
                   (unless keyword
                     (%python-error "got an unexpected keyword argument '~A'" name))
                   (setf listed (list* value keyword listed)))))
    (append (and table (list :rest-keywords table)) (%reverse-plist listed))))

(defun %call-registered (kind name value args kwargs)
  "Jinja's environment.call_filter / call_test by NAME, resolved in the
environment of the render in progress (its own registry, then the global
one) and checked against its profile (template-protocol 0.11.0
FIND-PERMITTED-TEMPLATE-ENTRY): map('name') and select('name') reach only
what {{ x | name }} and x is name may (#28). KWARGS: a plist of name strings
and values."
  (unless (stringp name)
    (%python-error "a ~(~A~) name must be a string" kind))
  (multiple-value-bind (fn safe rest-keywords)
      (template-protocol:find-permitted-template-entry kind name)
    (declare (ignore safe))
    (unless fn
      (%python-error "No ~(~A~) named '~A'." kind name))
    (apply fn value (append args (%entry-keywords rest-keywords kwargs)))))

(defun %vector (list) (coerce list 'simple-vector))

(defun %pairs (entries)
  (%vector (mapcar (lambda (e) (%tuple (car e) (cdr e))) entries)))

(defun %py-add (a b)
  (let ((na (%number-value a)) (nb (%number-value b)))
    (cond ((and na nb) (+ na nb))
          ((and (stringp a) (stringp b))
           (%check-size (+ (length a) (length b)))
           (concatenate 'string a b))
          ((and (%tuple-p a) (%tuple-p b))
           (%check-size (+ (length (%seq a)) (length (%seq b))))
           (apply #'%tuple (concatenate 'list (%seq a) (%seq b))))
          ((and (%sequence-p a) (%sequence-p b))
           (%check-size (+ (length (%seq a)) (length (%seq b))))
           (concatenate 'simple-vector (%seq a) (%seq b)))
          (t (%python-error "unsupported operand type(s) for +: '~A' and '~A'"
                            (%py-type-name a) (%py-type-name b))))))

;;; ---- Filters ----

(defpy %f-abs "abs" (x)
  (let ((n (%number-value x)))
    (unless n (%python-error "bad operand type for abs(): '~A'" (%py-type-name x)))
    (abs n)))

(defpy %f-capitalize "capitalize" (s)
  (%py-capitalize (jinja-string s)))

(defpy %f-center "center" (value (width 80))
  ;; #37: Jinja's do_center, str.center(width): the odd space goes left when
  ;; both the margin and WIDTH are odd (CPython's rule).
  (let* ((s (if (or (stringp value) (not (%python-value-p value)))
                (jinja-string value)
                (%python-error "'~A' object has no attribute 'center'" (%py-type-name value))))
         (width (%check-integer width "width"))
         (margin (- width (length s))))
    (if (<= margin 0)
        s
        (let ((left (+ (floor margin 2) (logand margin width 1))))
          (%check-size width)
          (concatenate 'string (make-string left :initial-element #\Space) s
                       (make-string (- margin left) :initial-element #\Space))))))

(defpy %f-length "length" (obj)
  (%py-len obj))

(defpy %f-default "default" (value (default_value "") (boolean nil))
  (if (or (%undefined-p value) (and (%truthy boolean) (not (%truthy value))))
      default_value
      value))

(defpy %f-dictsort "dictsort" (value (case_sensitive nil) (by "key") (reverse nil))
  (let ((pos (cond ((equal by "key") #'car)
                   ((equal by "value") #'cdr)
                   (t (%python-error "You can only sort by either \"key\" or \"value\"")))))
    (unless (%mapping-p value)
      (%python-error "'~A' object has no attribute 'items'" (%py-type-name value)))
    (%pairs (%sorted (%mapping-entries value)
                     (lambda (e) (let ((k (funcall pos e)))
                                   (if (%truthy case_sensitive) k (%lower-key k))))
                     reverse))))

(defpy %f-first "first" (seq)
  (if (%undefined-p seq)
      (%undefined)
      (let ((items (%py-items seq)))
        (if items (first items) (%undefined)))))

(defpy %f-last "last" (seq)
  (let ((items (%py-items seq)))
    (if items (car (last items)) (%undefined))))

(defun %to-float (value)
  "Python's float(VALUE) or NIL."
  (cond ((realp value) (float value 1d0))
        ((eq value t) 1d0)
        ((null value) 0d0)
        ((stringp value) (%parse-py-float value))
        (t nil)))

(defun %py-percent (string positional &key lookup mapping-p)
  "Python's STRING % ARGS as a string (%PY-FORMAT-INTO into a fresh text
capture)."
  (let ((emitter (template-protocol:emitter-capture-emitter
                  (make-instance 'template-protocol:text-emitter))))
    (%py-format-into emitter string lookup positional mapping-p)
    (template-protocol:emitter-capture-result emitter)))

(defpy %f-format "format" (value &rest args &kwargs kwargs)
  ;; Jinja's do_format: soft_str(value) % (kwargs or args) (#35).
  (when (and args kwargs)
    (%python-error "can't handle positional and keyword arguments at the same time"))
  (let ((string (jinja-string value)))
    (if kwargs
        (let ((table (make-hash-table :test 'equal)))
          (loop for (k v) on kwargs by #'cddr do (setf (gethash k table) v))
          (%py-percent string (list table)
                       :lookup (lambda (key) (%kwarg kwargs key))
                       :mapping-p t))
        (%py-percent string args))))

(defmethod template-protocol:template-modulo (syntax (a string) (b jinja-tuple))
  "Python's str % tuple: printf-style formatting with the tuple's items as
the positional arguments (#35). Any syntax: the tuple is Jinja's value."
  (declare (ignore syntax))
  (%py-percent a (coerce (%seq b) 'list)))

(defpy %f-float "float" (value (default 0d0))
  (or (%to-float value) default))

(defpy %f-int "int" (value (default 0) (base 10))
  (or (cond ((stringp value)
             (or (and (integerp base) (%parse-py-int value base))
                 (let ((f (%parse-py-float value)))
                   (and f (not (%float-special f)) (values (truncate f))))))
            ((integerp value) value)
            ((floatp value) (and (not (%float-special value)) (values (truncate value))))
            ((realp value) (values (truncate value)))
            ((eq value t) 1)
            ((null value) 0)
            (t nil))
      default))

(defpy %f-indent "indent" (s (width 4) (first nil) (blank nil))
  (let* ((indention (if (stringp width)
                        width
                        (let ((width (%check-integer width "width")))
                          (%check-size width)
                          (make-string (max width 0) :initial-element #\Space))))
         (lines (%py-splitlines (concatenate 'string (jinja-string s) (string #\Newline))))
         (size (+ (reduce #'+ lines :key #'length) (length lines)
                  (* (length indention) (1+ (length lines))))))
    (%check-size size)
    (let ((rv (if (%truthy blank)
                  (format nil (concatenate 'string "~{~A~^" (string #\Newline)
                                           (%escape-tildes indention) "~}")
                          lines)
                  (with-output-to-string (out)
                    (write-string (or (first lines) "") out)
                    (dolist (line (rest lines))
                      (write-char #\Newline out)
                      (when (plusp (length line)) (write-string indention out))
                      (write-string line out))))))
      (if (%truthy first) (concatenate 'string indention rv) rv))))

(defun %escape-tildes (s)
  (with-output-to-string (out)
    (loop for c across s do (when (char= c #\~) (write-char #\~ out)) (write-char c out))))

(defpy %f-items "items" (value)
  (cond ((%undefined-p value) (vector))
        ((%mapping-p value) (%pairs (%mapping-entries value)))
        (t (%python-error "Can only get item pairs from a mapping."))))

(defpy %f-join "join" (value (d "") (attribute :null))
  (let ((items (%py-items value)))
    (unless (%none-or-undefined-p attribute)
      (setf items (mapcar (%attrgetter attribute) items)))
    (let ((sep (jinja-string d))
          (items (mapcar #'jinja-string items)))
      (%check-size (+ (reduce #'+ items :key #'length)
                      (* (length sep) (max 0 (1- (length items))))))
      (with-output-to-string (out)
        (loop for (item . more) on items
              do (write-string item out)
                 (when more (write-string sep out)))))))

(defpy %f-list "list" (value)
  (%vector (%py-items value)))

(defpy %f-lower "lower" (s)
  (string-downcase (jinja-string s)))

(defpy %f-upper "upper" (s)
  (string-upcase (jinja-string s)))

(defpy %f-map "map" (value &rest args &kwargs kwargs)
  (if (not (%truthy value))
      (vector)
      (let ((items (%py-items value)))
        (if (and (null args) (nth-value 1 (%kwarg kwargs "attribute")))
            (let ((attribute (%kwarg kwargs "attribute"))
                  (default (%kwarg kwargs "default"))
                  (others (loop for (k v) on kwargs by #'cddr
                                unless (member k '("attribute" "default") :test #'string=)
                                  collect k)))
              (when others
                (%python-error "Unexpected keyword argument '~A'" (first others)))
              (%vector (mapcar (%attrgetter attribute
                                            :default (and default (not (%none-p default)) default))
                               items)))
            (progn
              (unless args (%python-error "map requires a filter argument"))
              (%vector (mapcar (lambda (item)
                                 (%call-registered :filter (first args) item (rest args) kwargs))
                               items)))))))

(defun %min-or-max (value case-sensitive attribute better)
  (let ((items (%py-items value)))
    (if (null items)
        (%undefined)
        (let* ((key (%attrgetter attribute :lower (not (%truthy case-sensitive))))
               (best (first items))
               (best-key (funcall key best)))
          (dolist (item (rest items) best)
            (let ((k (funcall key item)))
              (when (funcall better k best-key)
                (setf best item best-key k))))))))

(defpy %f-max "max" (value (case_sensitive nil) (attribute :null))
  (%min-or-max value case_sensitive attribute (lambda (a b) (%py-lt b a))))

(defpy %f-min "min" (value (case_sensitive nil) (attribute :null))
  (%min-or-max value case_sensitive attribute #'%py-lt))

(defun %select-or-reject (value args kwargs lookup-attr keep)
  (if (not (%truthy value))
      (vector)
      (let* ((transform (if lookup-attr
                            (progn (unless args
                                     (%python-error "Missing parameter for attribute name"))
                                   (%attrgetter (first args)))
                            #'identity))
             (args (if lookup-attr (rest args) args))
             (test (if args
                       (let ((name (first args)) (test-args (rest args)))
                         (lambda (x) (%truthy (%call-registered :test name x test-args kwargs))))
                       #'%truthy)))
        (%vector (remove-if-not (lambda (item)
                                  (let ((r (funcall test (funcall transform item))))
                                    (if keep r (not r))))
                                (%py-items value))))))

(defpy %f-select "select" (value &rest args &kwargs kwargs)
  (%select-or-reject value args kwargs nil t))

(defpy %f-reject "reject" (value &rest args &kwargs kwargs)
  (%select-or-reject value args kwargs nil nil))

(defpy %f-selectattr "selectattr" (value &rest args &kwargs kwargs)
  (%select-or-reject value args kwargs t t))

(defpy %f-rejectattr "rejectattr" (value &rest args &kwargs kwargs)
  (%select-or-reject value args kwargs t nil))

(defun %replace-count (s old count)
  "How many replacements str.replace(OLD, NEW, COUNT) makes in S."
  (let ((found (if (zerop (length old))
                   (1+ (length s))
                   (loop with start = 0
                         for i = (search old s :start2 start)
                         while (and i (or (minusp count) (< n count)))
                         count t into n
                         do (setf start (+ i (length old)))
                         finally (return n)))))
    (if (minusp count) found (min found count))))

(defun %py-replace (s old new count)
  "Python's str.replace(OLD, NEW, COUNT); COUNT negative: all."
  (%check-size (+ (length s) (* (%replace-count s old count) (- (length new) (length old)))))
  (with-output-to-string (out)
    (if (zerop (length old))
        (let ((done 0))
          (loop for i from 0 to (length s)
                do (when (or (minusp count) (< done count))
                     (write-string new out)
                     (incf done))
                   (when (< i (length s)) (write-char (char s i) out))))
        (let ((start 0) (done 0))
          (loop
            (let ((i (and (or (minusp count) (< done count))
                          (search old s :start2 start))))
              (unless i (write-string s out :start start) (return))
              (write-string s out :start start :end i)
              (write-string new out)
              (incf done)
              (setf start (+ i (length old)))))))))

(defpy %f-replace "replace" (s old new (count :null))
  (%py-replace (jinja-string s) (jinja-string old) (jinja-string new)
               (if (%none-p count) -1 (%check-integer count "count"))))

(defpy %f-reverse "reverse" (value)
  (if (stringp value)
      (reverse value)
      (%vector (reverse (%py-items value)))))

(defpy %f-round "round" (value (precision 0) (method "common"))
  ;; Python's own bounds keep the cost constant whatever PRECISION is (#30):
  ;; float round() returns x past 323 digits and 0.0 * x below -308; an int
  ;; shorter than -PRECISION digits rounds to 0; ceil / floor raise as
  ;; x * 10**precision does in Python.
  (unless (member method '("common" "ceil" "floor") :test #'equal)
    (%python-error "method must be common, ceil or floor"))
  (let ((x (%number-value value))
        (p (%check-integer precision "precision")))
    (unless x (%python-error "type ~A doesn't define __round__ method" (%py-type-name value)))
    (cond ((string= method "common")
           (if (and (integerp x) (not (floatp value)))
               (cond ((>= p 0) x)
                     ((<= (* (1+ (integer-length (abs x))) 0.30103d0) (- p)) 0)
                     (t (let ((s (expt 10 (- p)))) (* s (round x s)))))
               (let ((x (float x 1d0)))
                 (cond ((%float-special x) x)
                       ((> p 323) x)
                       ((< p -308) (* 0d0 x))
                       (t (let ((s (expt 10 p)))
                            (%rational-to-double (/ (round (* (rational x) s)) s))))))))
          ((> p 308) (%python-error "int too large to convert to float"))
          ((< p -323) (%python-error "division by zero"))
          (t
           (flet ((float-op (op a b)
                    (handler-case (funcall op a b)
                      (floating-point-overflow ()
                        (%rational-to-double (if (minusp (* (signum a) (signum b))) (- (expt 10 400)) (expt 10 400)))))))
             (let* ((s (%rational-to-double (expt 10 p)))
                    (y (float-op #'* (float x 1d0) s)))
               (when (%float-special y)
                 (%python-error "cannot convert float ~A to integer"
                                (if (string= (%float-special y) "nan") "NaN" "infinity")))
               (float-op #'/ (float (if (string= method "floor") (floor y) (ceiling y)) 1d0) s)))))))

(defpy %f-safe "safe" (value)
  (jinja-string value))

(defpy %f-sort "sort" (value (reverse nil) (case_sensitive nil) (attribute :null))
  (%vector (%sorted (%py-items value)
                    (%multi-attrgetter attribute :lower (not (%truthy case_sensitive)))
                    reverse)))

(defpy %f-string "string" (value)
  (jinja-string value))

(defpy %f-sum "sum" (iterable (attribute :null) (start 0))
  (let ((items (%py-items iterable)))
    (unless (%none-or-undefined-p attribute)
      (setf items (mapcar (%attrgetter attribute) items)))
    (let ((acc start))
      (dolist (x items acc) (setf acc (%py-add acc x))))))

(defpy %f-title "title" (s)
  (let* ((s (jinja-string s)) (out (copy-seq s)) (boundary t))
    (dotimes (i (length s) out)
      (let ((c (char s i)))
        (cond ((or (%py-space-p c) (find c "-({[<"))
               (setf boundary t))
              (boundary (setf (char out i) (char-upcase c) boundary nil))
              (t (setf (char out i) (char-downcase c))))))))

(defpy %f-trim "trim" (value (chars :null))
  (%py-strip (jinja-string value) chars))

(defpy %f-unique "unique" (value (case_sensitive nil) (attribute :null))
  ;; Python's set: str, number, bool and None keys are hashed (an EQUAL table
  ;; on a normalised key: 1, 1.0 and True are one key), so the cost is linear
  ;; (#30); a list or dict is unhashable (TypeError); other keys (tuples,
  ;; namespaces) are compared with == one by one.
  (let ((key (%attrgetter attribute :lower (not (%truthy case_sensitive))))
        (hashed (make-hash-table :test 'equal))
        (seen '()) (out '()))
    (dolist (item (%py-items value))
      (let* ((k (funcall key item))
             (n (%number-value k))
             (h (cond ((stringp k) k)
                      ((%none-p k) k)
                      ((and n (not (and (floatp n) (%float-special n)))) (rational n))
                      ((and (or (%sequence-p k) (%mapping-p k)) (not (%tuple-p k)))
                       (%python-error "cannot use '~A' as a set element (unhashable type: '~:*~A')"
                                      (%py-type-name k)))
                      (t '%unhashed))))
        (if (eq h '%unhashed)
            (unless (member k seen :test #'%py-eq)
              (push k seen)
              (push item out))
            (unless (nth-value 1 (gethash h hashed))
              (setf (gethash h hashed) t)
              (push item out)))))
    (%vector (nreverse out))))

(defpy %f-wordcount "wordcount" (s)
  (let ((s (jinja-string s)) (count 0) (in-word nil))
    (loop for c across s
          do (if (%py-word-char-p c)
                 (unless in-word (incf count) (setf in-word t))
                 (setf in-word nil)))
    count))

;;; ---- tojson (both through json-protocol's Python writer) ----

(defun %json-key (k)
  (cond ((stringp k) k)
        ((eq k t) "true")
        ((null k) "false")
        ((%none-p k) "null")
        ((integerp k) (format nil "~D" k))
        ((realp k) (%py-float-string k))
        (t (%python-error "keys must be str, int, float, bool or None, not ~A"
                          (%py-type-name k)))))

(defun %json-data (x &optional (depth 0))
  "X in json-protocol's data model: mappings as alists in their own order (an
empty one an empty hash table), sequences as vectors. Nested deeper than
Python's recursion limit: RecursionError (#32), before the encoder recurses."
  (when (> depth +max-repr-depth+)
    (%python-error "maximum recursion depth exceeded while encoding a JSON object"))
  (cond ((or (stringp x) (realp x) (eq x t) (null x) (%none-p x)) x)
        ((%mapping-p x)
         (let ((entries (%mapping-entries x)))
           (if entries
               (loop for (k . v) in entries
                     collect (cons (%json-key k) (%json-data v (1+ depth))))
               (make-hash-table :test 'equal))))
        ((%sequence-p x) (map 'simple-vector (lambda (v) (%json-data v (1+ depth))) (%seq x)))
        (t (%python-error "Object of type ~A is not JSON serializable" (%py-type-name x)))))

(defun %json-indent (indent)
  (cond ((%none-p indent) nil)
        ((stringp indent) indent)
        ((integerp indent) (%check-size indent) (max indent 0))
        (t (%python-error "indent must be an int or a str"))))

(defun %json-indented (data indent thunk &optional (per-item 0))
  "THUNK's JSON text of DATA (%JSON-DATA's model) encoded with INDENT (NIL, a
width or a string) and separators of PER-ITEM characters in all, its size
checked against :value-size before building it: each element and each
closing bracket of a non-empty container at depth D adds a line break and D
indents (#31). The text is checked again after."
  (when (or indent (plusp per-item))
    (let ((width (cond ((null indent) 0) ((stringp indent) (length indent)) (t indent)))
          (total 0))
      (labels ((walk (x depth)
                 (let ((children (cond ((stringp x) nil)
                                       ((vectorp x) (coerce x 'list))
                                       ((and (consp x) (consp (first x))) (mapcar #'cdr x))
                                       (t nil))))
                   (when children
                     (incf total (+ (* (1+ (length children)) (1+ (* depth width)))
                                    (* (length children) (+ width per-item))))
                     (%check-size total)
                     (dolist (c children) (walk c (1+ depth)))))))
        (walk data 0))))
  (let ((text (funcall thunk)))
    (%check-size (length text))
    text))

(defun %html-safe (s)
  (with-output-to-string (out)
    (loop for c across s
          do (case c
               (#\< (write-string "\\u003c" out))
               (#\> (write-string "\\u003e" out))
               (#\& (write-string "\\u0026" out))
               (#\' (write-string "\\u0027" out))
               (t (write-char c out))))))

(defpy %f-tojson "tojson" (value (indent :null))
  (let ((data (%json-data value)) (indent (%json-indent indent)))
    (%html-safe (%json-indented data indent
                                (lambda ()
                                  (json-protocol:encode data :style :python
                                                             :sort-keys t :ensure-ascii t
                                                             :indent indent))))))

(defpy %f-tojson-hf-chat "tojson" (x (ensure_ascii nil) (indent :null) (separators :null)
                                     (sort_keys nil))
  (let ((separators (if (%none-p separators) nil (%py-items separators)))
        (data (%json-data x))
        (indent (%json-indent indent)))
    (when (and separators (/= (length separators) 2))
      (%python-error "separators must be an (item_separator, key_separator) pair"))
    (when separators
      (%check-string (first separators) "item separator")
      (%check-string (second separators) "key separator"))
    (%json-indented data indent
                    (lambda ()
                      (apply #'json-protocol:encode data
                             :style :python
                             :ensure-ascii (%truthy ensure_ascii)
                             :indent indent
                             :sort-keys (%truthy sort_keys)
                             (when separators
                               (list :item-separator (first separators)
                                     :key-separator (second separators)))))
                    (if separators (+ (length (first separators)) (length (second separators))) 0))))

;;; ---- Tests ----

(defun %compare-test (a b op)
  (ecase op
    (:lt (%py-lt a b))
    (:le (not (%py-lt b a)))
    (:gt (%py-lt b a))
    (:ge (not (%py-lt a b)))))

(defpy %t-boolean "boolean" (value) (%bool-p value))
(defpy %t-defined "defined" (value) (not (%undefined-p value)))
(defpy %t-undefined "undefined" (value) (%undefined-p value))
(defpy %t-divisibleby "divisibleby" (value num)
  (let ((a (%number-value value)) (b (%number-value num)))
    (unless (and a b) (%python-error "unsupported operand type(s) for %"))
    (zerop (mod a b))))
(defpy %t-eq "eq" (value other) (%py-eq value other))
(defpy %t-ne "ne" (value other) (not (%py-eq value other)))
(defpy %t-even "even" (value)
  (let ((n (%number-value value)))
    (unless n (%python-error "unsupported operand type(s) for %"))
    (zerop (mod n 2))))
(defpy %t-odd "odd" (value)
  (let ((n (%number-value value)))
    (unless n (%python-error "unsupported operand type(s) for %"))
    (= (mod n 2) 1)))
(defpy %t-false "false" (value) (null value))
(defpy %t-true "true" (value) (eq value t))
(defpy %t-float "float" (value) (floatp value))
(defpy %t-integer "integer" (value) (integerp value))
(defpy %t-ge "ge" (a b) (%compare-test a b :ge))
(defpy %t-gt "gt" (a b) (%compare-test a b :gt))
(defpy %t-le "le" (a b) (%compare-test a b :le))
(defpy %t-lt "lt" (a b) (%compare-test a b :lt))
(defpy %t-in "in" (value seq) (%py-in value seq))
(defpy %t-iterable "iterable" (value)
  (or (stringp value) (%sequence-p value) (%mapping-p value) (%undefined-p value)))
(defun %cased-test (s lower-p)
  (let ((cased (remove-if-not #'%cased-p s)))
    (and (plusp (length cased))
         (every (if lower-p #'lower-case-p #'upper-case-p) cased))))
(defpy %t-lower "lower" (value) (%cased-test (jinja-string value) t))
(defpy %t-upper "upper" (value) (%cased-test (jinja-string value) nil))
(defpy %t-mapping "mapping" (value) (%mapping-p value))
(defpy %t-none "none" (value) (%none-p value))
(defpy %t-number "number" (value) (or (realp value) (%bool-p value)))
(defpy %t-sameas "sameas" (value other)
  (or (eq value other) (and (numberp value) (numberp other) (eql value other))))
(defpy %t-sequence "sequence" (value)
  (or (stringp value) (%sequence-p value) (%mapping-p value) (%undefined-p value)))
(defpy %t-string "string" (value) (stringp value))

;;; ---- Methods (str and dict) ----

(defun %startswith-p (s prefix endp)
  "str.startswith / str.endswith (ENDP): PREFIX a str, or a tuple of str (a
jinja-tuple, read through TEMPLATE-ITEMS). Any other value, a list included,
is Python's TypeError (issue #7). Items are checked in order, as CPython does:
the first match wins before a later non-str item is seen."
  (let ((name (if endp "endswith" "startswith")))
    (flet ((match-p (p)
             (unless (stringp p)
               (%python-error "tuple for ~A must only contain str, not ~A"
                              name (%py-type-name p)))
             (let ((lp (length p)) (ls (length s)))
               (and (<= lp ls)
                    (if endp
                        (string= p s :start2 (- ls lp))
                        (string= p s :end2 lp))))))
      (cond ((stringp prefix) (and (match-p prefix) t))
            ((%tuple-p prefix)
             (and (some #'match-p (template-protocol:template-items prefix)) t))
            (t (%python-error "~A first arg must be str or a tuple of str, not ~A"
                              name (%py-type-name prefix)))))))

(defpy %m-strip "strip" (s (chars :null)) (%py-strip s chars))
(defpy %m-lstrip "lstrip" (s (chars :null)) (%py-strip s chars :right nil))
(defpy %m-rstrip "rstrip" (s (chars :null)) (%py-strip s chars :left nil))
(defpy %m-startswith "startswith" (s prefix) (%startswith-p s prefix nil))
(defpy %m-endswith "endswith" (s suffix) (%startswith-p s suffix t))

(defun %py-split (s sep maxsplit from-right)
  (let ((maxsplit (if (%none-p maxsplit) -1 (%check-integer maxsplit "maxsplit"))))
    (if (%none-p sep)
        ;; runs of whitespace; leading / trailing whitespace ignored
        (let ((words '()) (s (if from-right (reverse s) s)) (i 0) (n (length s)))
          (loop
            (loop while (and (< i n) (%py-space-p (char s i))) do (incf i))
            (when (>= i n) (return))
            (when (and (>= maxsplit 0) (= (length words) maxsplit))
              (push (subseq s i) words)
              (return))
            (let ((j (or (position-if #'%py-space-p s :start i) n)))
              (push (subseq s i j) words)
              (setf i j)))
          (if from-right
              (mapcar #'reverse words)
              (nreverse words)))
        (let ((sep (%check-string sep "sep")))
          (when (zerop (length sep)) (%python-error "empty separator"))
          (let ((parts (%split-string s sep)))
            (cond ((or (minusp maxsplit) (<= (length parts) (1+ maxsplit))) parts)
                  (from-right
                   (let ((keep (last parts maxsplit)))
                     (cons (format nil (concatenate 'string "~{~A~^" (%escape-tildes sep) "~}")
                                   (butlast parts maxsplit))
                           keep)))
                  (t
                   (append (subseq parts 0 maxsplit)
                           (list (format nil (concatenate 'string "~{~A~^" (%escape-tildes sep) "~}")
                                         (nthcdr maxsplit parts)))))))))))

(defpy %m-split "split" (s (sep :null) (maxsplit -1)) (%vector (%py-split s sep maxsplit nil)))
(defpy %m-rsplit "rsplit" (s (sep :null) (maxsplit -1)) (%vector (%py-split s sep maxsplit t)))
(defpy %m-splitlines "splitlines" (s) (%vector (%py-splitlines s)))
(defpy %m-lower "lower" (s) (string-downcase s))
(defpy %m-upper "upper" (s) (string-upcase s))
(defpy %m-title "title" (s) (%py-title s))
(defpy %m-capitalize "capitalize" (s) (%py-capitalize s))
(defpy %m-replace "replace" (s old new (count -1))
  (%py-replace s (%check-string old "old") (%check-string new "new") (%check-integer count "count")))
(defpy %m-find "find" (s sub)
  (or (search (%check-string sub "sub") s) -1))
(defpy %m-count "count" (s sub)
  (if (stringp s)
      (let ((sub (%check-string sub "sub")))
        (if (zerop (length sub))
            (1+ (length s))
            (loop with start = 0
                  for i = (search sub s :start2 start)
                  while i
                  count t
                  do (setf start (+ i (length sub))))))
      ;; list.count(x) / tuple.count(x): the items == x.
      (count-if (lambda (item) (%py-eq item sub)) (%seq s))))
(defpy %m-join "join" (s iterable)
  (let ((items (%py-items iterable)))
    (loop for item in items
          for i from 0
          unless (stringp item)
            do (%python-error "sequence item ~D: expected str instance, ~A found"
                              i (%py-type-name item)))
    (%check-size (+ (reduce #'+ items :key #'length)
                    (* (length s) (max 0 (1- (length items))))))
    (format nil (concatenate 'string "~{~A~^" (%escape-tildes s) "~}") items)))

(defpy %m-items "items" (d) (%pairs (%mapping-entries d)))
(defpy %m-keys "keys" (d) (%vector (mapcar #'car (%mapping-entries d))))
(defpy %m-values "values" (d) (%vector (mapcar #'cdr (%mapping-entries d))))
(defpy %m-get "get" (d key (default :null))
  (multiple-value-bind (value found) (template-protocol:template-get d key)
    (if found value default)))

;;; ---- Globals ----

(defun %dict-of (function-name mappings)
  "Python's dict(*MAPPINGS): a fresh EQUAL hash table of their entries."
  (let ((h (make-hash-table :test 'equal)))
    (dolist (m mappings h)
      (cond ((or (%mapping-p m) (template-protocol:template-namespace-p m))
             (loop for (k . v) in (%mapping-entries m) do (setf (gethash k h) v)))
            ((%sequence-p m)
             (dolist (pair (coerce (%seq m) 'list))
               (let ((items (and (or (%sequence-p pair) (stringp pair)) (%py-items pair))))
                 (unless (= (length items) 2)
                   (%python-error "dictionary update sequence element has length ~D; 2 is required"
                                  (length items)))
                 (setf (gethash (first items) h) (second items)))))
            (t (%python-error "~A() argument must be a mapping, not '~A'"
                              function-name (%py-type-name m)))))))

(defpy %g-dict "dict" (&rest mappings)
  (%dict-of "dict" mappings))

(defpy %g-dict-hf-chat "dict" (&rest mappings)
  (%dict-of "dict" mappings))

(defparameter +max-range+ 100000
  "Jinja's sandbox MAX_RANGE.")

(defpy %g-range "range" (a (b :null) (step 1))
  (multiple-value-bind (start stop)
      (if (%none-p b)
          (values 0 (%check-integer a "stop"))
          (values (%check-integer a "start") (%check-integer b "stop")))
    (let ((step (%check-integer step "step")))
      (when (zerop step) (%python-error "range() arg 3 must not be zero"))
      (let ((count (max 0 (ceiling (- stop start) step))))
        (when (> count +max-range+)
          (%python-error "Range too big. The sandbox blocks ranges larger than MAX_RANGE (~D)."
                         +max-range+))
        (let ((v (make-array count)))
          (dotimes (i count v)
            (setf (aref v i) (+ start (* i step)))))))))

(defpy %g-tuple "tuple" (&rest items)
  (apply #'%tuple items))

(defpy %g-undefined "jinja:undefined" ()
  (%undefined))

(defpy %g-namespace-jinja "namespace" (&rest mappings)
  (%make-namespace 'jinja-namespace mappings))

(defpy %g-namespace-hf-chat "namespace" (&rest mappings)
  (%make-namespace 'hf-chat-namespace mappings))

(defpy %g-raise-exception "raise_exception" (message)
  (restart-case (error 'template-protocol:template-render-error :message (jinja-string message))
    (use-value (value)
      :report "Use a value for the raise_exception call."
      value)
    (continue ()
      :report "Treat the raise_exception call as undefined."
      (%undefined))))

;;; strftime_now (Python's strftime, C locale)

(defparameter +day-names+
  #("Monday" "Tuesday" "Wednesday" "Thursday" "Friday" "Saturday" "Sunday"))

(defparameter +month-names+
  #("January" "February" "March" "April" "May" "June" "July" "August" "September"
    "October" "November" "December"))

(defun %strftime (format year month day hour minute second)
  (let* ((ut (encode-universal-time second minute hour day month year 0))
         (dow (nth-value 6 (decode-universal-time ut 0)))
         (yday (1+ (floor (- ut (encode-universal-time 0 0 0 1 1 year 0)) 86400)))
         (hour12 (let ((h (mod hour 12))) (if (zerop h) 12 h))))
    (with-output-to-string (out)
      (let ((i 0) (n (length format)))
        (loop while (< i n)
              do (let ((c (char format i)))
                   (if (and (char= c #\%) (< (1+ i) n))
                       (let ((d (char format (1+ i))))
                         (incf i 2)
                         (case d
                           (#\Y (format out "~D" year))
                           (#\y (format out "~2,'0D" (mod year 100)))
                           (#\m (format out "~2,'0D" month))
                           (#\d (format out "~2,'0D" day))
                           (#\e (format out "~2,' D" day))
                           (#\H (format out "~2,'0D" hour))
                           (#\I (format out "~2,'0D" hour12))
                           (#\M (format out "~2,'0D" minute))
                           (#\S (format out "~2,'0D" second))
                           (#\f (write-string "000000" out))
                           (#\p (write-string (if (< hour 12) "AM" "PM") out))
                           (#\j (format out "~3,'0D" yday))
                           (#\a (write-string (subseq (aref +day-names+ dow) 0 3) out))
                           (#\A (write-string (aref +day-names+ dow) out))
                           (#\b (write-string (subseq (aref +month-names+ (1- month)) 0 3) out))
                           (#\h (write-string (subseq (aref +month-names+ (1- month)) 0 3) out))
                           (#\B (write-string (aref +month-names+ (1- month)) out))
                           (#\w (format out "~D" (mod (1+ dow) 7)))
                           (#\u (format out "~D" (1+ dow)))
                           (#\D (format out "~2,'0D/~2,'0D/~2,'0D" month day (mod year 100)))
                           (#\F (format out "~D-~2,'0D-~2,'0D" year month day))
                           (#\T (format out "~2,'0D:~2,'0D:~2,'0D" hour minute second))
                           (#\R (format out "~2,'0D:~2,'0D" hour minute))
                           (#\x (format out "~2,'0D/~2,'0D/~2,'0D" month day (mod year 100)))
                           (#\X (format out "~2,'0D:~2,'0D:~2,'0D" hour minute second))
                           (#\c (format out "~A ~A ~2,' D ~2,'0D:~2,'0D:~2,'0D ~D"
                                        (subseq (aref +day-names+ dow) 0 3)
                                        (subseq (aref +month-names+ (1- month)) 0 3)
                                        day hour minute second year))
                           ((#\z #\Z))
                           (#\% (write-char #\% out))
                           (t (write-char #\% out) (write-char d out))))
                       (progn (write-char c out) (incf i)))))))))

(defpy %g-strftime-now "strftime_now" (format)
  (let ((format (%check-string format "format")))
    (if *strftime-now*
        (destructuring-bind (year month day hour minute second) *strftime-now*
          (%strftime format year month day hour minute second))
        (multiple-value-bind (second minute hour day month year) (get-decoded-time)
          (%strftime format year month day hour minute second)))))
