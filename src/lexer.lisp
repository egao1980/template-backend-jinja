(in-package #:template-backend-jinja)

;;; Jinja 3.1.6's lexer (jinja2/lexer.py) for the parser (parser.lisp):
;;; source → a vector of tokens, whitespace control already resolved.
;;;
;;; The source is normalised first, as Jinja does: "\r\n" and "\r" become
;;; "\n", and one trailing "\n" is dropped unless KEEP-TRAILING-NEWLINE.
;;; Positions are offsets into the normalised source; the dropped "\r" is
;;; always at a line end, so line and column are the original's.
;;;
;;; Tokens (TOK): KIND, VALUE, START (offset of its first character).
;;;   :text         VALUE the literal text (adjacent text, comments and raw
;;;                 blocks included, merged; START its first kept character;
;;;                 SEGMENTS where each merged source run starts, #19)
;;;   :var-begin :block-begin  VALUE the sign (#\- #\+ or NIL); START the "{"
;;;   :var-end :block-end
;;;   :name :string :integer :float  VALUE a string, string, integer, double
;;;   :op           VALUE the operator string
;;;   :eof
;;;   :error        VALUE the message: the lexer stops there; the parser
;;;                 signals it when it reaches it, so the first error in
;;;                 source order wins, as in Jinja's lazy lexer.

(defstruct (tok (:constructor %tok (kind value start &optional segments)))
  kind value start
  ;; :text only: ((TEXT-OFFSET . SOURCE-OFFSET) ...) in order, one per source
  ;; run merged into VALUE (#19); the first is (0 . START)
  segments)

(defparameter +operators+
  '("//" "**" "==" "!=" "<=" ">=" "+" "-" "/" "*" "%" "~" "[" "]" "(" ")" "{" "}"
    "<" ">" "=" "." ":" "|" "," ";")
  "Jinja's operators, longest first.")

(defun %normalize-source (source keep-trailing-newline)
  (let ((out (make-string-output-stream)) (n (length source)) (i 0))
    (loop while (< i n)
          do (let ((c (char source i)))
               (cond ((char= c #\Return)
                      (write-char #\Newline out)
                      (when (and (< (1+ i) n) (char= (char source (1+ i)) #\Newline))
                        (incf i)))
                     (t (write-char c out))))
             (incf i))
    (let ((s (get-output-stream-string out)))
      (if (and (not keep-trailing-newline) (plusp (length s))
               (char= (char s (1- (length s))) #\Newline))
          (subseq s 0 (1- (length s)))
          s))))

(defun %line-starts (src)
  (let ((starts (make-array 16 :adjustable t :fill-pointer 0)))
    (vector-push-extend 0 starts)
    (dotimes (i (length src) starts)
      (when (char= (char src i) #\Newline)
        (vector-push-extend (1+ i) starts)))))

(defun %offset-position (line-starts offset)
  "(values LINE COLUMN) of OFFSET, both from 1."
  (let ((lo 0) (hi (1- (length line-starts))))
    (loop while (< lo hi)
          do (let ((mid (ceiling (+ lo hi) 2)))
               (if (<= (aref line-starts mid) offset)
                   (setf lo mid)
                   (setf hi (1- mid)))))
    (values (1+ lo) (1+ (- offset (aref line-starts lo))))))

(defun %starts-with-at (src i string)
  (let ((end (+ i (length string))))
    (and (<= end (length src)) (string= src string :start1 i :end1 end))))

(defun %skip-spaces (src i)
  (loop while (and (< i (length src)) (%py-space-p (char src i))) do (incf i))
  i)

(defun %find-opener (src start)
  "Offset of the next \"{{\", \"{%\" or \"{#\" at or after START, or NIL."
  (loop for i = (position #\{ src :start start) then (position #\{ src :start (1+ i))
        while i
        when (and (< (1+ i) (length src)) (find (char src (1+ i)) "{%#"))
          do (return i)))

(defun %text-end (src start end sign lstrip-p line-starting)
  "End of the text START..END before a tag whose sign is SIGN: Jinja's
OptionalLStrip. \"-\" strips all trailing whitespace; else with LSTRIP-P
(lstrip_blocks, a block or comment tag, sign not \"+\") the spaces and tabs
between the last line start and the tag go."
  (cond ((eql sign #\-)
         (loop while (and (> end start) (%py-space-p (char src (1- end)))) do (decf end))
         end)
        ((and lstrip-p (not (eql sign #\+)))
         (let* ((nl (position #\Newline src :start start :end end :from-end t))
                (l (if nl (1+ nl) start)))
           (if (and (or nl line-starting)
                    (loop for i from l below end
                          always (member (char src i) '(#\Space #\Tab))))
               l
               end)))
        (t end)))

(defun %match-block-close (src i trim-blocks)
  "At I, a block closer (\"+%}\", \"-%}\" + whitespace, \"%}\" + one newline
with TRIM-BLOCKS): (values END CONSUMED-NEWLINE-P), or NIL."
  (cond ((%starts-with-at src i "+%}") (values (+ i 3) nil))
        ((%starts-with-at src i "-%}")
         (let ((end (%skip-spaces src (+ i 3))))
           (values end (and (> end (+ i 3)) (char= (char src (1- end)) #\Newline)))))
        ((%starts-with-at src i "%}")
         (if (and trim-blocks (< (+ i 2) (length src)) (char= (char src (+ i 2)) #\Newline))
             (values (+ i 3) t)
             (values (+ i 2) nil)))
        (t nil)))

(defun %match-raw-begin (src open)
  "At OPEN (a \"{%\"), Jinja's raw_begin: {%[-+]?\\s*raw\\s*(-%}\\s*|%}).
(values CONTENT-START SIGN CONSUMED-NEWLINE-P), or NIL."
  (let* ((i (+ open 2))
         (sign (and (< i (length src)) (find (char src i) "-+") (char src i))))
    (when sign (incf i))
    (setf i (%skip-spaces src i))
    (when (%starts-with-at src i "raw")
      (setf i (%skip-spaces src (+ i 3)))
      (cond ((%starts-with-at src i "-%}")
             (let ((end (%skip-spaces src (+ i 3))))
               (values end sign (and (> end (+ i 3)) (char= (char src (1- end)) #\Newline)))))
            ((%starts-with-at src i "%}") (values (+ i 2) sign nil))
            (t nil)))))

(defun %match-raw-end (src k trim-blocks)
  "At K, {%[-+]?\\s*endraw\\s*(+%}|-%}\\s*|%}\\n?): (values END SIGN
CONSUMED-NEWLINE-P), or NIL."
  (when (%starts-with-at src k "{%")
    (let* ((i (+ k 2))
           (sign (and (< i (length src)) (find (char src i) "-+") (char src i))))
      (when sign (incf i))
      (setf i (%skip-spaces src i))
      (when (%starts-with-at src i "endraw")
        (multiple-value-bind (end newline-p)
            (%match-block-close src (%skip-spaces src (+ i 6)) trim-blocks)
          (when end (values end sign newline-p)))))))

(defconstant +max-str-digits+ 4300
  "Python's int_max_str_digits: a longer decimal integer literal is refused
at compile time (ValueError in Jinja), before parsing it (#30).")

(defun %scan-number (src p)
  "A number token at P (a digit): (values KIND VALUE END)."
  (let ((n (length src)))
    ;; float: (?<!\.) D ( (\.D)? e[+-]?D | \.D )
    (let ((int-end (%digit-run-end src p 10)))
      (when (or (zerop p) (char/= (char src (1- p)) #\.))
        (let ((digits (remove #\_ (subseq src p int-end))) (point-shift 0) (exponent "") (esign 1)
              (j int-end) (float-p nil))
          (when (and (< j n) (char= (char src j) #\.))
            (let ((frac-end (%digit-run-end src (1+ j) 10)))
              (when frac-end
                (let ((frac (remove #\_ (subseq src (1+ j) frac-end))))
                  (setf digits (concatenate 'string digits frac)
                        point-shift (- (length frac))
                        j frac-end
                        float-p t)))))
          (when (and (< j n) (char-equal (char src j) #\e))
            (let ((k (1+ j)) (sign 1))
              (when (and (< k n) (find (char src k) "+-"))
                (when (char= (char src k) #\-) (setf sign -1))
                (incf k))
              (let ((exp-end (%digit-run-end src k 10)))
                (when exp-end
                  (setf exponent (remove #\_ (subseq src k exp-end))
                        esign sign
                        j exp-end
                        float-p t)))))
          (when float-p
            (return-from %scan-number
              (values :float (%decimal-to-double digits point-shift exponent esign) j)))))
      ;; integer: 0b… 0o… 0x… [1-9](_?\d)* 0(_?0)*
      (when (and (char= (char src p) #\0) (< (1+ p) n))
        (let ((radix (case (char-downcase (char src (1+ p))) (#\b 2) (#\o 8) (#\x 16))))
          (when radix
            (let* ((start (+ p 2))
                   (start (if (and (< start n) (char= (char src start) #\_)) (1+ start) start))
                   (end (%digit-run-end src start radix)))
              (when end
                (return-from %scan-number
                  (values :integer (%digits-value src start end radix) end)))))))
      (if (char= (char src p) #\0)
          (let ((end (1+ p)))
            (loop while (and (< (1+ end) n) (char= (char src end) #\_) (char= (char src (1+ end)) #\0))
                  do (incf end 2))
            (loop while (and (< end n) (char= (char src end) #\0)) do (incf end))
            (values :integer 0 end))
          (let ((count (- int-end p (count #\_ src :start p :end int-end))))
            (if (> count +max-str-digits+)
                (values :error
                        (format nil "Exceeds the limit (~D digits) for integer string conversion: value has ~D digits"
                                +max-str-digits+ count)
                        int-end)
                (values :integer (%digits-value src p int-end 10) int-end)))))))

(defun %decode-string (s)
  "Python's unicode-escape decoding of a Jinja string literal's body."
  (with-output-to-string (out)
    (let ((i 0) (n (length s)))
      (flet ((hex (start count)
               (and (<= (+ start count) n)
                    (every (lambda (c) (digit-char-p c 16)) (subseq s start (+ start count)))
                    (parse-integer s :start start :end (+ start count) :radix 16))))
        (loop while (< i n)
              do (let ((c (char s i)))
                   (if (or (char/= c #\\) (= (1+ i) n))
                       (progn (write-char c out) (incf i))
                       (let ((e (char s (1+ i))))
                         (incf i 2)
                         (case e
                           (#\Newline)
                           (#\\ (write-char #\\ out))
                           (#\' (write-char #\' out))
                           (#\" (write-char #\" out))
                           (#\a (write-char (code-char 7) out))
                           (#\b (write-char (code-char 8) out))
                           (#\f (write-char (code-char 12) out))
                           (#\n (write-char #\Newline out))
                           (#\r (write-char #\Return out))
                           (#\t (write-char #\Tab out))
                           (#\v (write-char (code-char 11) out))
                           ((#\x #\u #\U)
                            (let* ((count (ecase e (#\x 2) (#\u 4) (#\U 8)))
                                   (code (hex i count)))
                              (if (and code (< code char-code-limit))
                                  (progn (write-char (code-char code) out) (incf i count))
                                  (progn (write-char #\\ out) (write-char e out)))))
                           (t
                            (if (digit-char-p e 8)
                                (let ((start (1- i)) (end (min n (+ i 2))))
                                  (loop while (and (< i end) (digit-char-p (char s i) 8))
                                        do (incf i))
                                  (write-char (code-char (parse-integer s :start start :end i
                                                                          :radix 8))
                                              out))
                                (progn (write-char #\\ out) (write-char e out)))))))))))))

(defun %lex (syntax source)
  "(values TOKENS LINE-STARTS) for SOURCE under SYNTAX (file header)."
  (let* ((src (%normalize-source source (jinja-syntax-keep-trailing-newline syntax)))
         (n (length src))
         (trim (jinja-syntax-trim-blocks syntax))
         (lstrip (jinja-syntax-lstrip-blocks syntax))
         (out (make-array 64 :adjustable t :fill-pointer 0))
         (pos 0)
         (line-starting t))
    (labels ((emit (kind value start)
               (vector-push-extend (%tok kind value start) out))
             (emit-text (start end)
               (when (< start end)
                 (let ((last (and (plusp (fill-pointer out)) (aref out (1- (fill-pointer out))))))
                   (if (and last (eq (tok-kind last) :text))
                       (setf (tok-segments last)
                             (append (tok-segments last)
                                     (list (cons (length (tok-value last)) start)))
                             (tok-value last)
                             (concatenate 'string (tok-value last) (subseq src start end)))
                       (vector-push-extend (%tok :text (subseq src start end) start
                                                 (list (cons 0 start)))
                                           out)))))
             (fail (message start)
               (emit :error message start)
               (return-from %lex (values out (%line-starts src))))
             (lex-tag (open kind sign)
               ;; KIND :var or :block; returns the offset after the closer
               (emit (if (eq kind :var) :var-begin :block-begin) sign open)
               (let ((p (+ open 2 (if sign 1 0))) (stack '()))
                 (loop
                   (setf p (%skip-spaces src p))
                   (when (>= p n)
                     (fail (format nil "unexpected end of template, ~:[\"%}\"~;\"}}\"~] expected"
                                   (eq kind :var))
                           open))
                   (when (null stack)
                     (if (eq kind :block)
                         (multiple-value-bind (end newline-p) (%match-block-close src p trim)
                           (when end
                             (emit :block-end nil p)
                             (setf line-starting newline-p)
                             (return end)))
                         (cond ((%starts-with-at src p "-}}")
                                (emit :var-end nil p)
                                (let ((end (%skip-spaces src (+ p 3))))
                                  (setf line-starting
                                        (and (> end (+ p 3)) (char= (char src (1- end)) #\Newline)))
                                  (return end)))
                               ((%starts-with-at src p "}}")
                                (emit :var-end nil p)
                                (setf line-starting nil)
                                (return (+ p 2))))))
                   (let ((c (char src p)))
                     (cond
                       ((digit-char-p c)
                        (multiple-value-bind (kind value end) (%scan-number src p)
                          (when (eq kind :error) (fail value p))
                          (emit kind value p)
                          (setf p end)))
                       ((or (alpha-char-p c) (char= c #\_))
                        (let ((end (or (position-if-not #'%py-word-char-p src :start p) n)))
                          (emit :name (subseq src p end) p)
                          (setf p end)))
                       ((find c "'\"")
                        (let ((i (1+ p)))
                          (loop
                            (when (>= i n) (fail "unterminated string literal" p))
                            (let ((d (char src i)))
                              (cond ((char= d #\\) (incf i 2))
                                    ((char= d c) (return))
                                    (t (incf i)))))
                          (emit :string (%decode-string (subseq src (1+ p) i)) p)
                          (setf p (1+ i))))
                       (t
                        (let ((op (find-if (lambda (o) (%starts-with-at src p o)) +operators+)))
                          (unless op
                            (fail (format nil "unexpected char ~S" c) p))
                          (cond ((find op '("(" "[" "{") :test #'string=)
                                 (push (cdr (assoc op '(("(" . ")") ("[" . "]") ("{" . "}"))
                                                   :test #'string=))
                                       stack))
                                ((find op '(")" "]" "}") :test #'string=)
                                 (unless stack (fail (format nil "unexpected '~A'" op) p))
                                 (let ((expected (pop stack)))
                                   (unless (string= op expected)
                                     (fail (format nil "unexpected '~A', expected '~A'" op expected)
                                           p)))))
                          (emit :op op p)
                          (setf p (+ p (length op)))))))))))
      (loop
        (let ((open (%find-opener src pos)))
          (unless open
            (emit-text pos n)
            (return))
          (let* ((kind (ecase (char src (1+ open)) (#\{ :var) (#\% :block) (#\# :comment)))
                 (sign (and (< (+ open 2) n) (find (char src (+ open 2)) "-+")
                            (char src (+ open 2)))))
            (multiple-value-bind (raw-start raw-sign raw-newline-p)
                (and (eq kind :block) (%match-raw-begin src open))
              (declare (ignore raw-sign))
              (emit-text pos (%text-end src pos open sign
                                        (and lstrip (not (eq kind :var))) line-starting))
              (cond
                (raw-start
                 (setf line-starting raw-newline-p)
                 (let ((k (loop for k from raw-start below n
                                when (%match-raw-end src k trim) do (return k))))
                   (unless k (fail "Missing end of raw directive" open))
                   (multiple-value-bind (end end-sign newline-p) (%match-raw-end src k trim)
                     (emit-text raw-start (%text-end src raw-start k end-sign lstrip line-starting))
                     (setf pos end line-starting newline-p))))
                ((eq kind :comment)
                 (let ((k (loop for k from (+ open 2 (if sign 1 0)) below n
                                when (or (%starts-with-at src k "+#}")
                                         (%starts-with-at src k "-#}")
                                         (%starts-with-at src k "#}"))
                                  do (return k))))
                   (unless k (fail "Missing end of comment tag" open))
                   (cond ((%starts-with-at src k "+#}")
                          (setf pos (+ k 3) line-starting nil))
                         ((%starts-with-at src k "-#}")
                          (let ((end (%skip-spaces src (+ k 3))))
                            (setf line-starting (and (> end (+ k 3))
                                                     (char= (char src (1- end)) #\Newline))
                                  pos end)))
                         ((and trim (< (+ k 2) n) (char= (char src (+ k 2)) #\Newline))
                          (setf pos (+ k 3) line-starting t))
                         (t (setf pos (+ k 2) line-starting nil)))))
                (t (setf pos (lex-tag open kind sign))))))))
      (emit :eof nil n)
      (values out (%line-starts src)))))
