(in-package #:template-backend-jinja)

;;; Jinja → template-protocol 0.2.2 IR (0.2.0's ops; 0.2.2 lets break / continue
;;; leave a block set). NORMATIVE for T1; tests/parser-test.lisp
;;; holds the tables. Grammar, precedence, literals and whitespace control
;;; are Jinja 3.1.6's. Scoping is template-protocol's (ir.lisp, SCOPES),
;;; which is Jinja's: the lowering adds no buffers or reordered calls, and
;;; hidden variables (names starting with a space) only for from tags
;;; (IMPORTS) and with tags (ASSIGNMENT). What follows is how each
;;; construct lowers.
;;;
;;; TEMPLATE   (:template (:syntax KW [:macros (MACRO...)]) . BODY)
;;;            KW the syntax's JINJA-SYNTAX-KEYWORD; :macros only when the
;;;            source defines macros, in source order.
;;;
;;; POSITIONS  Every op made for a tag or an output carries (:at LINE COLUMN)
;;;            of the tag's first character ("{" of "{%", "{{"). A :text op
;;;            carries the position of its first character. LINE and COLUMN
;;;            count from 1; COLUMN counts characters; "\r\n" and "\r" are
;;;            one line break. Expression forms may carry positions. :kw
;;;            forms, :dict entries, :let bindings, :for specs and parameter
;;;            lists never do. The tables compare IR with every (:at …)
;;;            removed.
;;;
;;; TEXT       Whitespace control is resolved by the parser. Adjacent literal
;;;            text (comments and raw blocks included) is one (:text …);
;;;            empty text makes no op. Line breaks in text become "\n".
;;;
;;; TEXT MAP   PARSE-TEMPLATE's second value (#19). For each (:text S …) op
;;;            made, where its characters come from: TEXT-SEGMENTS gives
;;;            ((OFFSET LINE COLUMN) …), one entry per source run merged
;;;            into S, the first (0 . the op's position). The IR is
;;;            unchanged; template-backend-html reads it for its positions.
;;;
;;; RUNTIMES   Filter, test, method and global names are Jinja's plain
;;;            names in both runtimes: x | tojson is (:filter "tojson" …),
;;;            namespace(…) (:global "namespace" …), strftime_now(…)
;;;            (:global "strftime_now" …). Which function a name means is
;;;            the environment's business (registry.lisp, RUNTIMES): the
;;;            :hf-chat environment registers transformers' tojson,
;;;            namespace, raise_exception, strftime_now and dict, the :jinja
;;;            one Jinja's namespace, over the shared global registry. The
;;;            syntax's JINJA-SYNTAX-RUNTIME changes the lowering in one
;;;            place: {{ raise_exception(M) }} as a whole output is (:raise
;;;            M') under :hf-chat (OUTPUT); elsewhere, and under :jinja, it
;;;            is (:global "raise_exception" M'), which the :jinja
;;;            environment's validator refuses (Jinja has no such global).
;;;
;;; OUTPUT     {{ E }} → (:value (:filter "string" E')), or (:value E') when
;;;            E' is a string literal. "string" is Python's str(), so output
;;;            follows Python's value rules whatever the emitter.
;;;            {{ m(ARGS) }}, m a macro of the template, or caller(ARGS) in a
;;;            macro body → the op (:call "m" (ARGS')) (MACROS).
;;;            {{ raise_exception(M) }} under :hf-chat → (:raise M').
;;;
;;; EXPRESSIONS (E' is the lowering of E)
;;;   literals       'a' "a" (Python string escapes) → string; 1 → 1;
;;;                  1.5 / 1e3 → double-float (correctly rounded);
;;;                  -1 → -1 (a minus on a number literal folds);
;;;                  true True → :true; false False → :false;
;;;                  none None → :none
;;;   name           (:var "name")
;;;   a.b  a['b']    (:get A "b");  a[i] → (:get A I). Names starting
;;;                  with "_" lower the same way; the sandbox's rule for
;;;                  them is the namespace's (values.lisp, UNDERSCORE NAMES).
;;;   a[s:e:st]      (:slice A S E ST), a missing part :none
;;;   a.m(args)      (:method A "m" ARGS...)
;;;   a | f(args)    (:filter "f" A ARGS...); a | f → (:filter "f" A)
;;;   a is t(args)   (:test "t" A ARGS...); "is t x" takes one argument;
;;;                  a is not t → (:not (:test "t" A))
;;;   ARGS           positional expressions, then keyword arguments as
;;;                  (:kw "name" EXPR)
;;;   + - * / // % **  (:op "+" A B) …;  -a → (:neg A);  +a → A
;;;   a ~ b          (:op "~" A* B*), X* = (:filter "string" X') unless X'
;;;                  is a string literal or an (:op "~" …) form
;;;   == != < <= > >= in   (:op "==" A B) …; a not in b →
;;;                  (:not (:op "in" A B)); a < b < c →
;;;                  (:and (:op "<" A B) (:op "<" B C))
;;;   not a          (:not A)
;;;   a and b and c  (:and A B C) (one form per run of the same operator);
;;;                  or alike
;;;   a if c else b  (:cond C A B); a if c → (:cond C A (:global "jinja:undefined"))
;;;   [a, b]         (:list A B)
;;;   (a, b) a, b    (:global "tuple" A B) (a tuple, a safe global of both
;;;                  runtimes); (a,) → (:global "tuple" A); () →
;;;                  (:global "tuple"); (a) → A. The same everywhere, a
;;;                  method's argument too: x.startswith(('a', 'b'))
;;;   {k: v}         (:dict (K V) ...)
;;;   m(args)        m a macro of the template: (:call-expr "m" (ARGS')),
;;;                  evaluated where it stands (and / or / if-else
;;;                  short-circuit it); its value is the macro's output.
;;;   caller(args)   inside a macro body: (:call-expr "caller" (ARGS')).
;;;   loop(x)        inside the body or else of a recursive for, with no
;;;                  macro between: (:recurse X').
;;;   g(args)        g a known global (range, dict, namespace, tuple,
;;;                  raise_exception, strftime_now, lipsum, cycler, joiner):
;;;                  (:global "g" ARGS...). For "namespace" and "dict" the
;;;                  keyword arguments become one last positional
;;;                  (:dict ("k" V)...) argument (their names are user data,
;;;                  never keywords): namespace(a=1) →
;;;                  (:global "namespace" (:dict ("a" 1))).
;;;   n(args)        any other name, not local (template-protocol 0.7.0):
;;;                  (:call-name "n" (ARGS')): the variable n (a macro an
;;;                  includer passes), else the environment's global n, else
;;;                  TEMPLATE-UNDEFINED-ERROR naming n. So are caller()
;;;                  outside a macro, super() outside a block and loop(x)
;;;                  outside a recursive for. A call block on such a name is
;;;                  (:call (:var "n") …).
;;;
;;; STATEMENTS
;;;   {% if A %}X{% elif B %}Y{% else %}Z{% endif %}
;;;                  (:if A' (X) ((:if B' (Y) (Z)))); no else → (:if A' (X))
;;;   {% for T in I [if F] [recursive] %}X[{% else %}Y]{% endfor %}
;;;                  (:for (T I' [:filter F'] [:recursive t]) (X) [:else (Y)]);
;;;                  T a string, or a list of strings for "a, b" / "(a, b)".
;;;                  loop.x is (:get (:var "loop") "x"), loop.depth and
;;;                  loop.depth0 included.
;;;   {% break %} {% continue %}  (:break) (:continue); only with
;;;                  LOOP-CONTROLS, otherwise unknown tags. Only where the
;;;                  nearest enclosing for is not outside a generation, call
;;;                  block or macro body (SYNTAX ERRORS). Inside a block set
;;;                  (any depth of them) they lower as they stand, in the
;;;                  :capture: template-protocol 0.2.2 lets them leave it
;;;                  (the loop breaks or continues, the partial capture is
;;;                  dropped, the set never happens; Jinja 3.1.6 does the
;;;                  same: it compiles a block set inline with a local buffer).
;;;   {% raw %}…{% endraw %}      text
;;;   {% generation %}X{% endgeneration %}  (GENERATION-TAG only)
;;;                  (:let () . X'): transformers makes it a call block, so it
;;;                  is a scope, and its body is a Python function: a
;;;                  {% break %} / {% continue %} in it whose loop is outside
;;; ASSIGNMENT. Each {% set %} is one op where it stands; template-protocol's
;;; frames give Jinja's scoping (a set inside a for body, macro, call block,
;;; block set, generation or with does not leak; a set inside an if branch
;;; does; a macro sees top-level sets made before it is called).
;;;   {% set x = E %}                 (:set "x" E')
;;;   {% set ns.a = E %}              (:set-attr (:var "ns") "a" E')
;;;   {% set x %}BODY{% endset %}     (:set "x" (:capture . BODY'))
;;;   {% set x | f(A) | g %}BODY{% endset %}
;;;                                   (:set "x" (:filter "g" (:filter "f" (:capture . BODY') A')))
;;;   Tuple targets ({% set a, b = … %}): out of scope.
;;;   A set or for target named loop anywhere inside a for (a macro or
;;;   with in it included) is a syntax error, as in Jinja.
;;;   {% with %}BODY{% endwith %}      (:let () . BODY')
;;;   {% with x = E %}BODY{% endwith %} (:let (("x" E')) . BODY')
;;;   {% with x = E, y = F %}BODY{% endwith %}, or one target named loop:
;;;                  (:let ((" w1" E') (" w2" F')) (:let (("x" (:var " w1"))
;;;                  ("y" (:var " w2"))) . BODY')): every value is read outside
;;;                  the with, as in Jinja; N in " wN" counts the template's
;;;                  with bindings. A with of loop reaches an include inside
;;;                  a for in its body through that hidden name (include,
;;;                  INHERITANCE). Tuple targets: a syntax error.
;;;                                   (:set "x" (:filter "g" (:filter "f" (:capture . BODY') A')))
;;;   Tuple targets ({% set a, b = … %}): out of scope.
;;;
;;; MACROS. {% macro m(a, b=D) %}BODY{% endmacro %} makes no op where it
;;; stands; the header gets ("m" ("a" ("b" D')) . BODY'). A call m(ARGS)
;;; is (:call "m" (ARGS')) as a whole output and (:call-expr "m" (ARGS'))
;;; anywhere else (EXPRESSIONS). Inside a macro body caller(ARGS) is
;;; (:call "caller" (ARGS')) / (:call-expr "caller" (ARGS')) alike.
;;;   {% call m(ARGS) %}BODY{% endcall %}
;;;                  (:call "m" (ARGS') :caller (BODY'))
;;;   {% call(p, q=D) m(ARGS) %}BODY{% endcall %}
;;;                  (:call "m" (ARGS') :caller (BODY') :caller-params ("p" ("q" D')))
;;;   Out of scope: varargs, kwargs, macros imported from other templates,
;;;   macros defined inside other blocks.
;;;
;;; SYNTAX ERRORS: TEMPLATE-SYNTAX-ERROR, NAME the :name given, LINE and
;;; COLUMN of:
;;;   an unterminated {{ {% {#         its opener
;;;   an unclosed block (if, for, macro, block set, call, raw, generation)
;;;                                    the opening tag's "{"
;;;   a stray end / else / elif tag, an unknown tag (break / continue
;;;   without LOOP-CONTROLS, generation without GENERATION-TAG)
;;;                                    that tag's "{"
;;;   {% break %} / {% continue %} (LOOP-CONTROLS on) with no enclosing
;;;   for, or whose nearest enclosing for is outside a {% generation %},
;;;   a call block body or a macro body
;;;                                    that tag's "{". transformers
;;;                                    compiles generation and call blocks
;;;                                    to nested Python functions, so
;;;                                    Python refuses the template
;;;                                    (SyntaxError "'break' outside loop"
;;;                                    / "'continue' not properly in loop",
;;;                                    at a line of the generated code; the
;;;                                    corpus records it as :compile-error).
;;;   an unexpected token in an expression
;;;                                    that token's first character
;;;   an unterminated string literal   its opening quote
;;;   an expression ending too early   the closing "}}" or "%}"

;;; INHERITANCE (template-backend-jinja#9, #15; template-protocol 0.6.0
;;; :include options, :block :scoped, :block-ref, :call-super). Templates
;;; come from the environment's loader.
;;;   {% block b [scoped] [required] %}X{% endblock [b] %}
;;;                  (:block "b" :scoped nil . X'), scoped: (:block "b" . X').
;;;                  A name is defined once (else a syntax error at the
;;;                  second tag). required is accepted, not checked.
;;;   super()        inside a block body (no macro between): (:call-super) as
;;;                  a whole output, (:capture (:call-super)) elsewhere. With
;;;                  no parent block (a template without extends, the root's
;;;                  own body) template-protocol 0.7.0 signals
;;;                  TEMPLATE-UNDEFINED-ERROR naming the block, as Jinja.
;;;                  Outside a block: (:call-name "super" ()), undefined.
;;;   self.b()       (:block-ref "b"); in an expression (:capture (:block-ref "b")).
;;;   {% include E [ignore missing] [with context | without context] %}
;;;                  (:include E' [:ignore-missing t] :inherit-blocks nil):
;;;                  an included template's blocks are its own. With
;;;                  context and macros defined before the tag:
;;;                  (:let (("m" (:macro "m"))...) (:include …)), only the
;;;                  macros no visible local shadows (a for target, a macro
;;;                  or caller parameter, a set, import or from target made
;;;                  after the macro: the local wins, as in Jinja). Inside a
;;;                  for (no macro or block between) it gets :hide ("loop")
;;;                  :hide-scope :inner (template-protocol 0.8.0): Jinja
;;;                  never passes a for's loop, but does pass a top-level
;;;                  set of loop. A {% with loop = E %} around that for
;;;                  instead adds ("loop" (:var " wN")) to the :let (its
;;;                  hidden name, ASSIGNMENT) and no :hide. Without
;;;                  context: (:include E' [:ignore-missing t] :with-context nil).
;;;                  E a name, a variable or a list (the first one found).
;;;   {% extends E %}  E any expression (0.4.0: a variable, a list: the first
;;;                  name the loader has), at the top level, once (else a
;;;                  syntax error). The body becomes: the ops before the tag,
;;;                  the top-level :set / :set-attr ops after it (Jinja runs
;;;                  them, prints nothing else), then (:include E' :blocks
;;;                  ((NAME . BODY')...)) of every block of the template at any
;;;                  depth. So output before the tag renders, as in Jinja, and
;;;                  the parent and the overrides see the child's top-level
;;;                  sets; E' sees the sets made before the tag, as in Jinja.

;;; IMPORTS (template-backend-jinja#11; template-protocol 0.5.0 :import,
;;; :macro, callee expressions).
;;;   {% import E as m [with context | without context] %}
;;;                  (:set "m" (:import E' [:with-context t])); with context
;;;                  inside a for (no macro or block between) also
;;;                  :hide ("loop") :hide-scope :inner (template-protocol
;;;                  0.8.0), as Jinja; from alike. Gap: a with of loop around
;;;                  that for gets the same :hide, where Jinja passes the
;;;                  with's value (template-protocol#39).
;;;   {% from E import a as b, c [with context | without context] %}
;;;                  (:set " mN" (:import E' …)) (:set "b" (:get (:var " mN")
;;;                  "a")) (:set "c" (:get (:var " mN") "c")); " mN" a hidden
;;;                  name, N counting the template's from tags. A name
;;;                  starting with "_" is a syntax error, as in Jinja.
;;;   m.f(ARGS)      m a name of an import tag of the template:
;;;                  (:call-expr (:get (:var "m") "f") (ARGS')), as a whole
;;;                  output (:call (:get …) (ARGS')); a call block on it
;;;                  (:call (:get …) (ARGS') :caller …). Any other x.f(ARGS)
;;;                  stays a method.
;;;   n(ARGS)        n a local name (bound by from, set, a for target, a
;;;                  macro or caller parameter, import): (:call-expr (:var "n")
;;;                  (ARGS')) / (:call (:var "n") …). Its value must be a
;;;                  macro value at render time. A call of any other
;;;                  expression (ms[0]()) lowers the same way.
;;;   m              m a macro of the template, not called: (:macro "m").
;;;                  Called, it stays (:call-expr "m" …) (MACROS).

;;; ---- Parser state (bound by %PARSE-JINJA for one parse) ----

(defvar *toks*)                         ; the token vector (lexer.lisp)
(defvar *ix*)                           ; index of the current token
(defvar *syntax*)
(defvar *name*)
(defvar *line-starts*)

(defvar *text-map* nil
  "EQ hash table: each (:text ...) op made so far → its segments (TEXT-MAP).")
(defvar *macro-names* '()
  "Names of every {% macro NAME %} of the source (a pre-scan, so calls before
the definition and recursive calls lower as macro calls).")
(defvar *frames* '()
  "Enclosing constructs, innermost first: (:for RECURSIVE-P), (:for-else
RECURSIVE-P), :macro, :call-body, :generation, :set-block, (:block NAME),
(:with ((NAME . HIDDEN)...)), HIDDEN the hidden name of a two-frame with's
binding, else NIL.")
(defvar *macros* '()
  "Macro header entries, most recently completed first.")

(defvar *block-names* '()
  "Names of the {% block %} tags parsed so far (a name may be defined once).")

(defvar *extends* nil
  "T once a {% extends %} tag has been parsed.")

(defvar *nested* nil
  "T inside the body of any block tag (if, for, block, macro …).")

(defvar *module-names* '()
  "Names bound by the {% import … as NAME %} tags of the source (a pre-scan).")

(defvar *local-names* '()
  "Names a call lowers to a callee call (IMPORTS): from-import and set
targets of the source (a pre-scan), plus the macro, caller and for names in
scope.")

(defvar *from-count* 0
  "From tags lowered so far: the N of their hidden module names.")

(defvar *with-count* 0
  "With bindings lowered with a hidden name so far: the N of \" wN\".")

(defvar *visible-names* '()
  "Local names bound at the current point of the parse, innermost first: for
targets, macro and caller parameters, and the targets of set, import and from
tags parsed so far in the enclosing scopes. A macro definition rebinds its
name. An include with context binds only the macros not shadowed here.")

(defparameter +parser-globals+
  '("range" "dict" "namespace" "tuple" "raise_exception" "strftime_now"
    "lipsum" "cycler" "joiner")
  "Names a call lowers to (:global NAME ...): Jinja's globals and the
:hf-chat runtime's. Any other name not local is (:call-name NAME (ARGS)).")

;;; I18N (template-backend-jinja#21; only with JINJA-SYNTAX-I18N, else trans
;;; is an unknown tag and _() a plain call; runtime: i18n.lisp)
;;;   _('s', k=v) ...  a call of _ gettext ngettext pgettext npgettext that no
;;;                    macro or local shadows: (:global NAME (:dict ("k" V')
;;;                    ...) POSITIONAL' ...), the variables always first
;;;   {% trans [C] [trimmed|notrimmed] [a[=E], ...] %}S[{% pluralize [a] %}P]{% endtrans %}
;;;                    (:value (:global gettext|pgettext|ngettext|npgettext
;;;                    (:dict VARS) [C] S' [P' N]) AT), no string filter;
;;;                    S' / P' with % doubled and {{ a }} as %(a)s; VARS the
;;;                    header's, then the body's free names; "num" left out
;;;                    when it is the count (the global's default). A count
;;;                    that is not a name or literal: (:let ((" trans" N'))
;;;                    (:value ...) AT), N and its entry (:var " trans")
;;;                    (Jinja's _trans: evaluated once).
(defparameter +i18n-global-names+
  '("_" "gettext" "ngettext" "pgettext" "npgettext")
  "With an I18N syntax, a call of these names lowers to (:global NAME (:dict
...) ...): the keyword arguments as one leading variables dict (i18n.lisp).")

(defun %pos (tok)
  (%offset-position *line-starts* (tok-start tok)))

(defun %at (tok)
  (multiple-value-bind (line column) (%pos tok)
    (list :at line column)))

(defun %fail (tok control &rest arguments)
  (multiple-value-bind (line column) (%pos tok)
    (error 'template-syntax-error :name *name* :line line :column column
                                  :message (apply #'format nil control arguments))))

(defun %describe (tok)
  (case (tok-kind tok)
    ((:name :op) (tok-value tok))
    (:string "string")
    ((:integer :float) "number")
    (:var-end "end of print statement")
    (:block-end "end of statement block")
    (:eof "end of template")
    (t (string-downcase (symbol-name (tok-kind tok))))))

(defun %cur ()
  (let ((tok (aref *toks* *ix*)))
    (when (eq (tok-kind tok) :error)
      (%fail tok "~A" (tok-value tok)))
    tok))

(defun %look ()
  (let ((i (1+ *ix*)))
    (if (< i (length *toks*)) (aref *toks* i) (aref *toks* *ix*))))

(defun %advance ()
  (prog1 (%cur) (incf *ix*)))

(defun %op-p (tok &rest ops)
  (and (eq (tok-kind tok) :op) (member (tok-value tok) ops :test #'string=) t))

(defun %name-p (tok &rest names)
  (and (eq (tok-kind tok) :name)
       (or (null names) (member (tok-value tok) names :test #'string=))
       t))

(defun %accept-op (op)
  (when (%op-p (%cur) op) (%advance)))

(defun %accept-name (name)
  (when (%name-p (%cur) name) (%advance)))

(defun %expect-op (op)
  (or (%accept-op op)
      (%fail (%cur) "expected '~A', got '~A'" op (%describe (%cur)))))

(defun %expect-kind (kind)
  (if (eq (tok-kind (%cur)) kind)
      (%advance)
      (%fail (%cur) "expected ~A, got '~A'"
             (string-downcase (symbol-name kind)) (%describe (%cur)))))

(defun %expect-name (&optional name)
  (if (if name (%name-p (%cur) name) (%name-p (%cur)))
      (tok-value (%advance))
      (%fail (%cur) "expected ~:[a name~;'~:*~A'~], got '~A'" name (%describe (%cur)))))

;;; ---- Entry ----

(defun %scan-macro-names (tokens)
  (loop for i from 0 below (- (length tokens) 2)
        when (and (eq (tok-kind (aref tokens i)) :block-begin)
                  (%name-p (aref tokens (+ i 1)) "macro")
                  (%name-p (aref tokens (+ i 2))))
          collect (tok-value (aref tokens (+ i 2)))))

(defun %scan-bound-names (tokens)
  "(values MODULE-NAMES LOCAL-NAMES) of TOKENS: the names of import tags,
and those of import, from and set tags (IMPORTS)."
  (let ((modules '()) (locals '()) (n (length tokens)))
    (flet ((tok (i) (and (< i n) (aref tokens i))))
      (loop for i from 0 below n
            for head = (tok (1+ i))
            when (and (eq (tok-kind (aref tokens i)) :block-begin) head (%name-p head))
              do (let ((tag (tok-value head)))
                   (cond ((string= tag "set")
                          (let ((target (tok (+ i 2))))
                            (when (and target (%name-p target)
                                       (not (and (tok (+ i 3)) (%op-p (tok (+ i 3)) "."))))
                              (push (tok-value target) locals))))
                         ((member tag '("import" "from") :test #'string=)
                          (let ((after-import nil))
                            (loop for j from (+ i 2) below n
                                  for x = (aref tokens j)
                                  until (member (tok-kind x) '(:block-end :eof))
                                  do (cond ((and (string= tag "import") (%name-p x "as")
                                                 (tok (1+ j)) (%name-p (tok (1+ j))))
                                            (push (tok-value (tok (1+ j))) modules)
                                            (push (tok-value (tok (1+ j))) locals))
                                           ((%name-p x "import") (setf after-import t))
                                           ((and after-import (%name-p x)
                                                 (not (%name-p x "as" "with" "without" "context")))
                                            (push (tok-value x) locals))))))))))
    (values modules locals)))

(defun %parse-jinja (syntax source name)
  "(values IR TEXT-MAP) of SOURCE (a string) for SYNTAX (a JINJA-SYNTAX). NAME
goes into conditions. See the file header."
  (multiple-value-bind (tokens line-starts) (%lex syntax source)
    (multiple-value-bind (module-names local-names) (%scan-bound-names tokens)
      (let* ((*toks* tokens) (*ix* 0) (*syntax* syntax) (*name* name)
             (*line-starts* line-starts)
             (*text-map* (make-hash-table :test 'eq))
             (*macro-names* (%scan-macro-names tokens))
             (*module-names* module-names) (*local-names* local-names) (*from-count* 0)
             (*with-count* 0)
             (*visible-names* '())
             (*frames* '()) (*macros* '()) (*block-names* '()) (*extends* nil)
             (*nested* nil))
        (let ((body (%parse-body '() nil)))
          (values `(:template (:syntax ,(jinja-syntax-keyword syntax)
                                       ,@(when *macros* `(:macros ,(reverse *macros*))))
                              ,@(%lower-extends body))
                  *text-map*))))))

(defun %text-op (tok)
  "The (:text ...) op of the :text token TOK, its segments in *TEXT-MAP*."
  (let ((op (list :text (tok-value tok) (%at tok))))
    (setf (gethash op *text-map*)
          (loop for (text-offset . start) in (tok-segments tok)
                collect (multiple-value-bind (line column)
                            (%offset-position *line-starts* start)
                          (list text-offset line column))))
    op))

(defun text-segments (text-map op)
  "Where the characters of the (:text S (:at ...)) op OP come from: a list of
(OFFSET LINE COLUMN), OFFSET ascending from 0. The character at OFFSET of S is
at LINE and COLUMN of the source, and the ones after it follow on (a newline
starts the next line) up to the next entry's OFFSET. TEXT-MAP is the second
value of PARSE-TEMPLATE on a JINJA-SYNTAX. An op TEXT-MAP does not hold gives
((0 LINE COLUMN)) from its own (:at LINE COLUMN), or NIL without one."
  (or (and text-map (gethash op text-map))
      (let ((at (car (last op))))
        (and (consp op) (eq (car op) :text) (consp at) (eq (car at) :at)
             (list (list 0 (second at) (third at)))))))

;;; ---- Bodies and statements ----

(defun %parse-body (end-names open)
  "Ops up to a block tag named in END-NAMES (its name consumed): (values OPS
END-NAME END-BEGIN-TOKEN). At the end of the source with END-NAMES: an
unclosed block, reported at OPEN."
  (let ((ops '()))
    (loop
      (let ((tok (%cur)))
        (ecase (tok-kind tok)
          (:text (%advance) (push (%text-op tok) ops))
          (:var-begin
           (%advance)
           (let ((expr (%parse-tuple)))
             (%expect-kind :var-end)
             (push (%output-op expr (%at tok)) ops)))
          (:block-begin
           (let ((name-tok (%look)))
             (when (and end-names (%name-p name-tok) (member (tok-value name-tok) end-names
                                                             :test #'string=))
               (%advance) (%advance)
               (return (values (nreverse ops) (tok-value name-tok) tok))))
           (%advance)
           (let ((op (%parse-statement tok)))
             (%expect-kind :block-end)
             (cond ((null op))
                   ((eq (car op) :%ops) (dolist (x (rest op)) (push x ops)))
                   (t (push op ops)))))
          (:eof
           (when end-names
             (%fail open "unexpected end of template: the block is not closed (expected ~{'~A'~^ or ~})"
                    end-names))
           (return (values (nreverse ops) nil nil)))
          ((:var-end :block-end :name :string :integer :float :op)
           (%fail tok "unexpected '~A'" (%describe tok))))))))

(defun %parse-statements (end-names open &optional frame)
  "The rest of a tag (its %}) and the body up to END-NAMES, with FRAME pushed.
A body with a FRAME is a scope: names it binds are not visible after it (an
if body has none: its sets stay visible)."
  (%accept-op ":")
  (%expect-kind :block-end)
  (let ((*frames* (if frame (cons frame *frames*) *frames*))
        (*nested* t))
    (if frame
        (let ((*visible-names* *visible-names*))
          (%parse-body end-names open))
        (%parse-body end-names open))))

(defun %parse-statement (begin)
  "The statement after the BEGIN token: an op, or NIL (a macro definition)."
  (let ((tok (%cur)))
    (unless (%name-p tok)
      (%fail tok "tag name expected"))
    (let ((name (tok-value tok)))
      (cond ((and (string= name "trans") (jinja-syntax-i18n *syntax*)) (%parse-trans begin))
            ((string= name "if") (%advance) (%parse-if-rest begin begin))
            ((string= name "for") (%parse-for begin))
            ((string= name "set") (%parse-set begin))
            ((string= name "with") (%parse-with begin))
            ((string= name "macro") (%parse-macro begin))
            ((string= name "call") (%parse-call-block begin))
            ((string= name "block") (%parse-block begin))
            ((string= name "extends") (%parse-extends begin))
            ((string= name "include") (%parse-include begin))
            ((string= name "import") (%parse-import begin))
            ((string= name "from") (%parse-from begin))
            ((and (member name '("break" "continue") :test #'string=)
                  (jinja-syntax-loop-controls *syntax*))
             (%advance)
             (%check-loop-control begin name)
             (list (if (string= name "break") :break :continue) (%at begin)))
            ((and (string= name "generation") (jinja-syntax-generation-tag *syntax*))
             (%advance)
             `(:let () ,@(%parse-statements '("endgeneration") begin :generation) ,(%at begin)))
            (t (%fail begin "Encountered unknown tag '~A'." name))))))

(defun %check-loop-control (begin name)
  (dolist (f *frames* (%fail begin "'~A' outside loop" name))
    (cond ((eq f :set-block))
          ((and (consp f) (eq (car f) :with)))
          ((and (consp f) (eq (car f) :for)) (return t))
          ((and (consp f) (eq (car f) :for-else)))
          (t (%fail begin "'~A' outside loop" name)))))

(defun %parse-if-rest (begin open)
  (let ((test (%parse-tuple :condexpr nil)))
    (multiple-value-bind (body end end-begin) (%parse-statements '("elif" "else" "endif") open)
      (cond ((string= end "elif")
             `(:if ,test ,body (,(%parse-if-rest end-begin open)) ,(%at begin)))
            ((string= end "else")
             (let ((else (%parse-statements '("endif") open)))
               (if else
                   `(:if ,test ,body ,else ,(%at begin))
                   `(:if ,test ,body ,(%at begin)))))
            (t `(:if ,test ,body ,(%at begin)))))))

(defun %parse-target-names (extra-end)
  "Jinja's parse_assign_target as parse_tuple(simplified=True): a name, or
names (in parentheses or not) → a string or a list of strings."
  (let ((items '()) (tuple-p nil))
    (loop
      (when items (%expect-op ","))
      (let ((tok (%cur)))
        (when (or (member (tok-kind tok) '(:var-end :block-end))
                  (%op-p tok ")")
                  (and extra-end (%name-p tok extra-end)))
          (return))
        (cond ((%name-p tok)
               (%advance)
               (push (tok-value tok) items))
              ((%op-p tok "(")
               (%advance)
               (let ((inner (%parse-target-names nil)))
                 (%expect-op ")")
                 (push inner items)))
              (t (%fail tok "unexpected '~A'" (%describe tok)))))
      (if (%op-p (%cur) ",") (setf tuple-p t) (return)))
    (cond ((null items) (%fail (%cur) "Expected an expression, got '~A'" (%describe (%cur))))
          (tuple-p (nreverse items))
          (t (first items)))))

(defun %parse-for (begin)
  (%advance)
  (let* ((target-tok (%cur))
         (targets (%parse-target-names "in")))
    (unless (or (stringp targets) (every #'stringp targets))
      (%fail begin "nested loop targets are not supported"))
    (when (member "loop" (if (stringp targets) (list targets) targets) :test #'string=)
      (%fail target-tok "Can't assign to special loop variable in for-loop target"))
    (%expect-name "in")
    (let* ((iter (%parse-tuple :condexpr nil :extra-end "recursive"))
           (filter (when (%accept-name "if") (%parse-expression)))
           (recursive (and (%accept-name "recursive") t))
           (names (if (stringp targets) (list targets) targets)))
      (multiple-value-bind (body end)
          (let ((*local-names* (append names *local-names*))
                (*visible-names* (append names *visible-names*)))
            (%parse-statements '("endfor" "else") begin (list :for recursive)))
        (let ((else (when (string= end "else")
                      (%parse-statements '("endfor") begin (list :for-else recursive)))))
          `(:for (,targets ,iter ,@(when filter `(:filter ,filter))
                  ,@(when recursive '(:recursive t)))
                 ,body
                 ,@(when else `(:else ,else))
                 ,(%at begin)))))))

(defun %parse-set (begin)
  (%advance)
  (let ((tok (%cur)) target attr)
    (cond ((and (%name-p tok) (%op-p (%look) "."))
           (setf target (tok-value (%advance)))
           (%advance)
           (setf attr (%expect-name)))
          (t
           (progn
             (setf target (%parse-target-names nil))
             (when (stringp target)
               (%check-loop-store tok target)))
           (unless (stringp target)
             (%fail tok "tuple targets in set are not supported"))))
    (flet ((make (expr)
             (unless attr
               (push target *visible-names*))
             (if attr
                 `(:set-attr (:var ,target) ,attr ,expr ,(%at begin))
                 `(:set ,target ,expr ,(%at begin)))))
      (if (%accept-op "=")
          (make (%parse-tuple))
          (let ((filters (%parse-filter-specs)))
            (let ((body (%parse-statements '("endset") begin :set-block)))
              (make (%apply-filter-specs `(:capture ,@body) filters))))))))

(defun %parse-with (begin)
  "{% with [x = E, ...] %}BODY{% endwith %} (ASSIGNMENT)."
  (%advance)
  (let ((bindings '()))
    (loop until (member (tok-kind (%cur)) '(:block-end :eof))
          do (when bindings (%expect-op ","))
             (let* ((tok (%cur))
                    (target (%parse-target-names nil)))
               (unless (stringp target)
                 (%fail tok "tuple targets in with are not supported"))
               (%expect-op "=")
               (push (cons target (%parse-expression)) bindings)))
    (setf bindings (nreverse bindings))
    (let* ((names (mapcar #'car bindings))
           (hidden (when (or (rest bindings) (member "loop" names :test #'string=))
                     (loop repeat (length bindings)
                           collect (format nil " w~D" (incf *with-count*)))))
           (frame (list :with (mapcar #'cons names
                                      (or hidden (make-list (length names))))))
           (body (let ((*local-names* (append names *local-names*))
                       (*visible-names* (append names *visible-names*)))
                   (%parse-statements '("endwith") begin frame))))
      (if hidden
          `(:let ,(mapcar (lambda (h b) (list h (cdr b))) hidden bindings)
                 (:let ,(mapcar (lambda (n h) `(,n (:var ,h))) names hidden) ,@body)
                 ,(%at begin))
          `(:let ,(mapcar (lambda (b) (list (car b) (cdr b))) bindings) ,@body ,(%at begin))))))

(defun %trans-trim (s)
  "Jinja's _trim_whitespace: strip S, then each whitespace run holding a
newline (\\s*\\n\\s*) becomes one space."
  (let ((s (%py-strip s nil)))
    (with-output-to-string (out)
      (let ((i 0) (n (length s)))
        (loop while (< i n)
              do (let ((c (char s i)))
                   (if (%py-space-p c)
                       (let ((end (or (position-if-not #'%py-space-p s :start i) n)))
                         (if (find #\Newline s :start i :end end)
                             (write-char #\Space out)
                             (write-string s out :start i :end end))
                         (setf i end))
                       (progn (write-char c out) (incf i)))))))))

(defun %parse-trans-block (allow-pluralize)
  "Jinja's _parse_block: the body of a trans tag up to {% endtrans %} or (when
ALLOW-PLURALIZE) {% pluralize %}, that name consumed. (values MSGID NAMES END):
text with % doubled, {{ NAME }} as %(NAME)s, NAMES in first-use order."
  (let ((out (make-string-output-stream)) (names '()))
    (loop
      (let ((tok (%cur)))
        (case (tok-kind tok)
          (:text
           (%advance)
           (loop for c across (tok-value tok)
                 do (when (char= c #\%) (write-char c out))
                    (write-char c out)))
          (:var-begin
           (%advance)
           (let ((name (%expect-name)))
             (pushnew name names :test #'string=)
             (format out "%(~A)s" name)
             (%expect-kind :var-end)))
          (:block-begin
           (%advance)
           (let* ((ntok (%cur))
                  (name (and (%name-p ntok) (tok-value ntok))))
             (cond ((equal name "endtrans")
                    (%advance)
                    (return (values (get-output-stream-string out) (reverse names) name)))
                   ((equal name "pluralize")
                    (unless allow-pluralize
                      (%fail ntok "a translatable section can have only one pluralize section"))
                    (%advance)
                    (return (values (get-output-stream-string out) (reverse names) name)))
                   ((equal name "trans")
                    (%fail ntok "trans blocks can't be nested; did you mean `endtrans`?"))
                   (t
                    (%fail ntok "control structures in translatable sections are not allowed; saw `~A`"
                           (or name (%describe ntok)))))))
          (:eof (%fail tok "unclosed translation block"))
          (t (%fail tok "unexpected '~A'" (%describe tok))))))))

(defun %parse-trans (begin)
  "{% trans [CONTEXT] [trimmed|notrimmed] [NAME[=EXPR], ...] %}...[{% pluralize
[NAME] %}...]{% endtrans %} (I18N; jinja2.ext InternationalizationExtension):
(:value (:global gettext|ngettext|pgettext|npgettext (:dict VARS) ...) AT), in
a (:let ((\" trans\" COUNT)) ...) when the count is an expression (evaluated
once, Jinja's _trans). Up to the closing tag's %}."
  (let ((trans-tok (%advance))
        (context nil) (trimmed :unset) (vars '()) (count nil) (count-name nil) (hoist nil))
    (when (eq (tok-kind (%cur)) :string)
      (setf context (tok-value (%advance))))
    (loop until (eq (tok-kind (%cur)) :block-end)
          do (when vars (%expect-op ","))
             (when (%accept-op ":") (loop-finish))
             (let* ((tok (%cur))
                    (name (%expect-name))
                    (expr nil))
               (when (assoc name vars :test #'string=)
                 (%fail tok "translatable variable '~A' defined twice." name))
               (cond ((%accept-op "=") (setf expr (%parse-expression)))
                     ((and (eq trimmed :unset)
                           (member name '("trimmed" "notrimmed") :test #'string=))
                      (setf trimmed (string= name "trimmed")))
                     (t (setf expr `(:var ,name))))
               (when expr
                 (when (null count)
                   (unless (or (atom expr) (eq (car expr) :var))
                     (setf hoist expr expr '(:var " trans")))
                   (setf count expr count-name name))
                 (setf vars (append vars (list (cons name expr)))))))
    (%expect-kind :block-end)
    (multiple-value-bind (singular singular-names end) (%parse-trans-block t)
      (when (and singular-names (null count))
        (setf count `(:var ,(first singular-names)) count-name (first singular-names)))
      (let ((plural nil) (plural-names '()) (have-plural (string= end "pluralize")))
        (when have-plural
          (unless (eq (tok-kind (%cur)) :block-end)
            (let* ((tok (%cur))
                   (name (%expect-name))
                   (entry (assoc name vars :test #'string=)))
              (unless entry
                (%fail tok "unknown variable '~A' for pluralization" name))
              (setf count (cdr entry) count-name name)))
          (%expect-kind :block-end)
          (multiple-value-setq (plural plural-names) (%parse-trans-block nil)))
        (dolist (name (append singular-names plural-names))
          (unless (assoc name vars :test #'string=)
            (setf vars (append vars (list (cons name `(:var ,name)))))))
        (when (and have-plural (null count))
          (%fail trans-tok "pluralize without variables"))
        (when (eq trimmed t)
          (setf singular (%trans-trim singular))
          (when plural (setf plural (%trans-trim plural))))
        (let* ((num-called-num (and have-plural (equal count-name "num")))
               (function (if context
                             (if have-plural "npgettext" "pgettext")
                             (if have-plural "ngettext" "gettext")))
               (dict `(:dict ,@(loop for (k . v) in vars
                                     unless (and num-called-num (string= k "num"))
                                       collect (list k v))))
               (op `(:value (:global ,function ,dict
                                     ,@(and context (list context))
                                     ,singular
                                     ,@(and have-plural (list plural count)))
                            ,(%at begin))))
          (if hoist
              `(:let ((" trans" ,hoist)) ,op ,(%at begin))
              op))))))

(defun %parse-signature ()
  "( NAME [= DEFAULT], ... ) → parameters, each a string or (STRING DEFAULT)."
  (%expect-op "(")
  (let ((params '()) (defaults-p nil))
    (loop until (%op-p (%cur) ")")
          do (when params (%expect-op ","))
             (let* ((tok (%cur)) (name (%expect-name)))
               (cond ((%accept-op "=")
                      (setf defaults-p t)
                      (push (list name (%parse-expression)) params))
                     (defaults-p (%fail tok "non-default argument follows default argument"))
                     (t (push name params)))))
    (%expect-op ")")
    (nreverse params)))

(defun %parse-macro (begin)
  (%advance)
  (let* ((name (%expect-name))
         (params (%parse-signature))
         (body (let ((*local-names* (append (mapcar #'%param-name params) *local-names*))
                     (*visible-names* (append (mapcar #'%param-name params) *visible-names*)))
                 (%parse-statements '("endmacro") begin :macro))))
    (push `(,name ,params ,@body) *macros*)
    ;; The macro is now the value of NAME (it rebinds a set made before).
    (setf *visible-names* (remove name *visible-names* :test #'string=))
    nil))

(defun %parse-call-block (begin)
  (%advance)
  (let* ((params (when (%op-p (%cur) "(") (%parse-signature)))
         (call (%parse-expression)))
    (multiple-value-bind (name args)
        (cond ((and (consp call) (eq (car call) :call-expr)) (values (second call) (third call)))
              ((and (consp call) (eq (car call) :global)) (values (second call) (cddr call)))
              ;; A name not known here: its value (a macro the includer passes).
              ((and (consp call) (eq (car call) :call-name))
               (values `(:var ,(second call)) (third call)))
              (t (%fail begin "expected call")))
      (let ((body (let ((*local-names* (append (mapcar #'%param-name params) *local-names*))
                        (*visible-names* (append (mapcar #'%param-name params) *visible-names*)))
                    (%parse-statements '("endcall") begin :call-body))))
        `(:call ,name ,args :caller ,body
                ,@(when params `(:caller-params ,params))
                ,(%at begin))))))

(defun %parse-block (begin)
  (%advance)
  (let ((name (%expect-name)))
    (when (member name *block-names* :test #'string=)
      (%fail begin "block '~A' defined twice" name))
    (push name *block-names*)
    (let ((scoped (%accept-name "scoped")))
      (%accept-name "required")
      (let ((body (%parse-statements '("endblock") begin (list :block name))))
        (%accept-name name)
        `(:block ,name ,@(unless scoped '(:scoped nil)) ,@body ,(%at begin))))))

(defun %parse-extends (begin)
  (%advance)
  (let ((parent (%parse-expression)))
    (cond (*nested*
           (%fail begin "extends inside another tag is not supported"))
          (*extends*
           (%fail begin "extended multiple times")))
    (setf *extends* t)
    `(:%extends ,parent ,(%at begin))))

(defun %loop-hiding ()
  "For an include or import with context: (values OPTIONS ALIAS). Inside a
for (no macro or block between) OPTIONS is (:hide (\"loop\") :hide-scope
:inner): Jinja never passes a for's loop, but does pass a top-level set of
loop (template-protocol 0.8.0). ALIAS, the hidden name of a with of loop
around that for (no macro or block between), stands for the loop Jinja
passes then; a with of loop nearer than any for needs neither."
  (let ((in-for nil) (alias nil))
    (dolist (f *frames*)
      (cond ((or (eq f :macro) (and (consp f) (eq (car f) :block))) (return))
            ((and (consp f) (member (car f) '(:for :for-else))) (setf in-for t))
            ((and (consp f) (eq (car f) :with))
             (let ((hidden (cdr (assoc "loop" (second f) :test #'string=))))
               (when hidden
                 (setf alias hidden)
                 (return))))))
    (values (when in-for '(:hide ("loop") :hide-scope :inner))
            (when in-for alias))))

(defun %check-loop-store (tok name)
  "Jinja: a store to loop anywhere inside a for is a syntax error at TOK."
  (when (and (string= name "loop")
             (find-if (lambda (f) (and (consp f) (member (car f) '(:for :for-else))))
                      *frames*))
    (%fail tok "Can't assign to special loop variable in for-loop target")))

(defun %parse-include (begin)
  (%advance)
  (let ((name (%parse-expression))
        (ignore-missing nil)
        (with-context t))
    (when (and (%name-p (%cur) "ignore") (%name-p (%look) "missing"))
      (%advance) (%advance)
      (setf ignore-missing t))
    (when (and (%name-p (%cur) "with" "without") (%name-p (%look) "context"))
      (let ((tok (%advance)))
        (%advance)
        (setf with-context (string= (tok-value tok) "with"))))
    (multiple-value-bind (hide alias) (%loop-hiding)
      (let ((include `(:include ,name ,@(when ignore-missing '(:ignore-missing t))
                                ,@(if with-context
                                      `(:inherit-blocks nil ,@(unless alias hide))
                                      '(:with-context nil))
                                ,(%at begin)))
            ;; With context the included template sees the macros defined so
            ;; far, unless a visible local of the same name shadows one, and the
            ;; loop of a with around the for.
            (bindings (when with-context
                        (append (loop for (m) in (reverse *macros*)
                                      unless (member m *visible-names* :test #'string=)
                                        collect `(,m (:macro ,m)))
                                (when alias `(("loop" (:var ,alias))))))))
        (if bindings
            `(:let ,bindings ,include)
            include)))))

(defun %parse-import-context ()
  "[with context | without context] → :with-context options (and the :hide
of a for's loop, LOOP-HIDING)."
  (when (and (%name-p (%cur) "with" "without") (%name-p (%look) "context"))
    (let ((tok (%advance)))
      (%advance)
      (when (string= (tok-value tok) "with")
        `(:with-context t ,@(values (%loop-hiding)))))))

(defun %parse-import (begin)
  (%advance)
  (let ((template (%parse-expression)))
    (%expect-name "as")
    (let* ((target (%expect-name))
           (options (%parse-import-context)))
      (push target *visible-names*)
      `(:set ,target (:import ,template ,@options) ,(%at begin)))))

(defun %parse-from (begin)
  (%advance)
  (let ((template (%parse-expression))
        (names '())
        (options nil))
    (%expect-name "import")
    (loop
      (when names (%expect-op ","))
      (unless (%name-p (%cur))
        (%expect-name))
      (when (and (%name-p (%cur) "with" "without") (%name-p (%look) "context"))
        (setf options (%parse-import-context))
        (return))
      (let* ((tok (%cur))
             (name (%expect-name)))
        (when (char= (char name 0) #\_)
          (%fail tok "names starting with an underline can not be imported"))
        (push (cons name (if (%accept-name "as") (%expect-name) name)) names))
      (when (and (%name-p (%cur) "with" "without") (%name-p (%look) "context"))
        (setf options (%parse-import-context))
        (return))
      (unless (%op-p (%cur) ",")
        (return)))
    (let ((module (format nil " m~D" (incf *from-count*)))
          (at (%at begin)))
      (loop for (nil . alias) in names do (push alias *visible-names*))
      `(:%ops (:set ,module (:import ,template ,@options) ,at)
              ,@(loop for (name . alias) in (nreverse names)
                      collect `(:set ,alias (:get (:var ,module) ,name) ,at))))))

(defun %at-form-p (x)
  (and (consp x) (eq (car x) :at)))

(defun %block-body (block)
  "The ops of (:block NAME [:scoped S] . OPS [(:at …)]), its own position
and scope option removed."
  (let ((ops (cddr block)))
    (when (eq (first ops) :scoped)
      (setf ops (cddr ops)))
    (remove-if #'%at-form-p ops)))

(defun %block-definitions (form)
  "Every (:block NAME …) op in FORM at any depth, in source order: an alist
(NAME . BODY)."
  (let ((found '()))
    (labels ((walk (x)
               (when (consp x)
                 (when (and (eq (car x) :block) (stringp (second x)))
                   (push (cons (second x) (%block-body x)) found))
                 (mapc #'walk x))))
      (walk form))
    (nreverse found)))

(defun %lower-extends (body)
  "BODY with its top-level {% extends %} marker lowered (INHERITANCE)."
  (let ((at (position-if (lambda (op) (and (consp op) (eq (car op) :%extends))) body)))
    (if (null at)
        body
        (destructuring-bind (parent position) (rest (nth at body))
          (let ((overrides (%block-definitions body)))
            `(,@(subseq body 0 at)
              ,@(remove-if-not (lambda (op) (member (car op) '(:set :set-attr)))
                               (nthcdr (1+ at) body))
              (:include ,parent ,@(when overrides `(:blocks ,overrides)) ,position)))))))

(defun %innermost-block-p ()
  "Is the parse inside a {% block %} body, with no macro between?"
  (dolist (f *frames* nil)
    (cond ((eq f :macro) (return nil))
          ((and (consp f) (eq (car f) :block)) (return t)))))

(defun %output-op (expr at)
  "The op of {{ EXPR }} (header, OUTPUT)."
  (cond ((stringp expr) `(:value ,expr ,at))
        ((and (consp expr) (eq (car expr) :call-expr))
         `(:call ,(second expr) ,(third expr) ,at))
        ((and (consp expr) (eq (car expr) :capture) (= (length expr) 2)
              (consp (second expr))
              (member (car (second expr)) '(:call-super :block-ref)))
         (append (second expr) (list at)))
        ((and (consp expr) (eq (car expr) :global)
              (string= (second expr) "raise_exception")
              (eq (jinja-syntax-runtime *syntax*) :hf-chat)
              (= (length expr) 3)
              (not (and (consp (third expr)) (eq (car (third expr)) :kw))))
         `(:raise ,(third expr) ,at))
        (t `(:value (:filter "string" ,expr) ,at))))

;;; ---- Expressions (jinja2 3.1.6 parser.py, level by level) ----

(defun %parse-expression (&optional (condexpr t))
  (if condexpr (%parse-condexpr) (%parse-or)))

(defun %parse-tuple (&key (condexpr t) extra-end explicit-parens)
  (let ((items '()) (tuple-p nil))
    (loop
      (when items (%expect-op ","))
      (let ((tok (%cur)))
        (when (or (member (tok-kind tok) '(:var-end :block-end))
                  (%op-p tok ")")
                  (and extra-end (%name-p tok extra-end)))
          (return)))
      (push (%parse-expression condexpr) items)
      (if (%op-p (%cur) ",") (setf tuple-p t) (return)))
    (cond (tuple-p `(:global "tuple" ,@(nreverse items)))
          (items (first items))
          (explicit-parens '(:global "tuple"))
          (t (%fail (%cur) "Expected an expression, got '~A'" (%describe (%cur)))))))

(defun %parse-condexpr ()
  (let ((e1 (%parse-or)))
    (loop while (%accept-name "if")
          do (let* ((e2 (%parse-or))
                    (e3 (if (%accept-name "else")
                            (%parse-condexpr)
                            '(:global "jinja:undefined"))))
               (setf e1 `(:cond ,e2 ,e1 ,e3))))
    e1))

(defun %parse-run (word next head)
  (let ((items (list (funcall next))))
    (loop while (%accept-name word) do (push (funcall next) items))
    (if (rest items) `(,head ,@(nreverse items)) (first items))))

(defun %parse-or () (%parse-run "or" #'%parse-and :or))
(defun %parse-and () (%parse-run "and" #'%parse-not :and))

(defun %parse-not ()
  (if (%accept-name "not")
      `(:not ,(%parse-not))
      (%parse-compare)))

(defun %parse-compare ()
  (let ((expr (%parse-math1)) (ops '()))
    (loop
      (let ((tok (%cur)))
        (cond ((%op-p tok "==" "!=" "<" "<=" ">" ">=")
               (%advance)
               (push (cons (tok-value tok) (%parse-math1)) ops))
              ((%name-p tok "in")
               (%advance)
               (push (cons "in" (%parse-math1)) ops))
              ((and (%name-p tok "not") (%name-p (%look) "in"))
               (%advance) (%advance)
               (push (cons "notin" (%parse-math1)) ops))
              (t (return)))))
    (if (null ops)
        expr
        (let ((left expr) (forms '()))
          (loop for (op . right) in (nreverse ops)
                do (push (if (string= op "notin")
                             `(:not (:op "in" ,left ,right))
                             `(:op ,op ,left ,right))
                         forms)
                   (setf left right))
          (if (rest forms) `(:and ,@(nreverse forms)) (first forms))))))

(defun %parse-binary (ops next)
  (let ((left (funcall next)))
    (loop while (apply #'%op-p (%cur) ops)
          do (let ((op (tok-value (%advance))))
               (setf left `(:op ,op ,left ,(funcall next)))))
    left))

(defun %parse-math1 () (%parse-binary '("+" "-") #'%parse-concat))

(defun %concat-operand (x)
  (if (or (stringp x) (and (consp x) (eq (car x) :op) (equal (second x) "~")))
      x
      `(:filter "string" ,x)))

(defun %parse-concat ()
  (let ((args (list (%parse-math2))))
    (loop while (%accept-op "~") do (push (%parse-math2) args))
    (setf args (nreverse args))
    (if (null (rest args))
        (first args)
        (let ((acc `(:op "~" ,(%concat-operand (first args)) ,(%concat-operand (second args)))))
          (dolist (x (cddr args) acc)
            (setf acc `(:op "~" ,acc ,(%concat-operand x))))))))

(defun %parse-math2 () (%parse-binary '("*" "/" "//" "%") #'%parse-pow))
(defun %parse-pow () (%parse-binary '("**") #'%parse-unary))

(defun %parse-unary (&optional (with-filter t))
  (let ((node (cond ((%accept-op "-")
                     (let ((x (%parse-unary nil)))
                       (if (realp x) (- x) `(:neg ,x))))
                    ((%accept-op "+") (%parse-unary nil))
                    (t (%parse-primary)))))
    (setf node (%parse-postfix node))
    (if with-filter (%parse-filter-expr node) node)))

(defun %parse-primary ()
  (let ((tok (%cur)))
    (case (tok-kind tok)
      (:name
       (%advance)
       (let ((v (tok-value tok)))
         (cond ((member v '("true" "True") :test #'string=) :true)
               ((member v '("false" "False") :test #'string=) :false)
               ((member v '("none" "None") :test #'string=) :none)
               ((and (member v *macro-names* :test #'string=)
                     (not (member v *local-names* :test #'string=)))
                `(:macro ,v))
               (t `(:var ,v)))))
      (:string
       (%advance)
       (let ((parts (list (tok-value tok))))
         (loop while (eq (tok-kind (%cur)) :string)
               do (push (tok-value (%advance)) parts))
         (apply #'concatenate 'string (nreverse parts))))
      ((:integer :float) (%advance) (tok-value tok))
      (t
       (cond ((%accept-op "(")
              (prog1 (%parse-tuple :explicit-parens t)
                (%expect-op ")")))
             ((%op-p tok "[") (%advance) (%parse-list))
             ((%op-p tok "{") (%advance) (%parse-dict))
             (t (%fail tok "unexpected '~A'" (%describe tok))))))))

(defun %parse-list ()
  (let ((items '()))
    (loop until (%op-p (%cur) "]")
          do (when items (%expect-op ","))
             (when (%op-p (%cur) "]") (return))
             (push (%parse-expression) items))
    (%expect-op "]")
    `(:list ,@(nreverse items))))

(defun %parse-dict ()
  (let ((items '()))
    (loop until (%op-p (%cur) "}")
          do (when items (%expect-op ","))
             (when (%op-p (%cur) "}") (return))
             (let ((key (%parse-expression)))
               (%expect-op ":")
               (push (list key (%parse-expression)) items)))
    (%expect-op "}")
    `(:dict ,@(nreverse items))))

(defun %parse-postfix (node)
  (loop
    (let ((tok (%cur)))
      (cond ((%op-p tok "." "[") (setf node (%parse-subscript node)))
            ((%op-p tok "(") (setf node (%parse-call node)))
            (t (return node))))))

(defun %parse-filter-expr (node)
  (loop
    (let ((tok (%cur)))
      (cond ((%op-p tok "|") (setf node (%parse-filter node)))
            ((%name-p tok "is") (setf node (%parse-test node)))
            ((%op-p tok "(") (setf node (%parse-call node)))
            (t (return node))))))

(defun %parse-subscript (node)
  (let ((tok (%advance)))
    (if (%op-p tok ".")
        (let ((attr (%cur)))
          (case (tok-kind attr)
            (:name (%advance) `(:get ,node ,(tok-value attr)))
            (:integer (%advance) `(:get ,node ,(tok-value attr)))
            (t (%fail attr "expected name or number"))))
        (let ((args '()))
          (loop until (%op-p (%cur) "]")
                do (when args (%expect-op ","))
                   (push (%parse-subscribed) args))
          (%expect-op "]")
          (let ((arg (if (rest args)
                         `(:list ,@(mapcar (lambda (a)
                                             (if (and (consp a) (eq (car a) :%slice))
                                                 (%fail tok "a slice in a tuple subscript is not supported")
                                                 a))
                                           (nreverse args)))
                         (first args))))
            (if (and (consp arg) (eq (car arg) :%slice))
                `(:slice ,node ,@(cdr arg))
                `(:get ,node ,arg)))))))

(defun %parse-subscribed ()
  (let ((parts '()))
    (if (%accept-op ":")
        (push :none parts)
        (let ((node (%parse-expression)))
          (unless (%op-p (%cur) ":")
            (return-from %parse-subscribed node))
          (%advance)
          (push node parts)))
    (cond ((%op-p (%cur) ":") (push :none parts))
          ((not (%op-p (%cur) "]" ",")) (push (%parse-expression) parts))
          (t (push :none parts)))
    (if (%accept-op ":")
        (push (if (%op-p (%cur) "]" ",") :none (%parse-expression)) parts)
        (push :none parts))
    `(:%slice ,@(nreverse parts))))

(defun %parse-call-args ()
  "( ARGS ) → positional expressions, then (:kw NAME EXPR)."
  (let ((open (%expect-op "(")) (args '()) (kwargs '()) (comma-p nil))
    (loop until (%op-p (%cur) ")")
          do (when comma-p
               (%expect-op ",")
               (when (%op-p (%cur) ")") (return)))
             (let ((tok (%cur)))
               (cond ((%op-p tok "*" "**")
                      (%fail tok "*args and **kwargs are not supported"))
                     ((and (%name-p tok) (%op-p (%look) "="))
                      (%advance) (%advance)
                      (push `(:kw ,(tok-value tok) ,(%parse-expression)) kwargs))
                     (t
                      (when kwargs
                        (%fail open "invalid syntax for function call expression"))
                      (push (%parse-expression) args))))
             (setf comma-p t))
    (%expect-op ")")
    (append (nreverse args) (nreverse kwargs))))

(defun %parse-call (callee)
  (let ((tok (%cur)))
    (%lower-call callee (%parse-call-args) tok)))

(defun %kw-p (x) (and (consp x) (eq (car x) :kw)))

(defun %innermost-for-recursive-p ()
  (dolist (f *frames* nil)
    (cond ((eq f :macro) (return nil))
          ((and (consp f) (eq (car f) :block)) (return nil))
          ((and (consp f) (member (car f) '(:for :for-else))) (return (second f))))))

(defun %param-name (param)
  (if (consp param) (first param) param))

(defun %lower-call (callee args tok)
  "A call's lowering (header, EXPRESSIONS, IMPORTS): method, macro, module
macro, macro value, caller, loop, super, self.block, namespace / dict, or
global."
  (declare (ignore tok))
  (cond ((and (null args) (consp callee) (eq (car callee) :get)
              (equal (second callee) '(:var "self")) (stringp (third callee)))
         `(:capture (:block-ref ,(third callee))))
        ((and (consp callee) (eq (car callee) :get) (stringp (third callee))
              (consp (second callee)) (eq (car (second callee)) :var)
              (member (second (second callee)) *module-names* :test #'string=))
         `(:call-expr ,callee ,args))
        ((and (consp callee) (eq (car callee) :get) (stringp (third callee)))
         `(:method ,(second callee) ,(third callee) ,@args))
        ((and (consp callee) (eq (car callee) :macro))
         `(:call-expr ,(second callee) ,args))
        ((not (and (consp callee) (eq (car callee) :var)))
         `(:call-expr ,callee ,args))
        (t
         (let ((n (second callee)))
           (cond ((and (jinja-syntax-i18n *syntax*)
                       (member n +i18n-global-names+ :test #'string=)
                       (not (member n *local-names* :test #'string=))
                       (not (member n *macro-names* :test #'string=)))
                  ;; I18N: the keyword arguments as one leading variables dict (i18n.lisp).
                  `(:global ,n (:dict ,@(loop for (nil k v) in (remove-if-not #'%kw-p args)
                                             collect (list k v)))
                            ,@(remove-if #'%kw-p args)))
                 ((member n *macro-names* :test #'string=) `(:call-expr ,n ,args))
                 ((and (string= n "caller") (member :macro *frames*))
                  `(:call-expr "caller" ,args))
                 ((and (string= n "super") (null args) (%innermost-block-p))
                  '(:capture (:call-super)))
                 ((and (string= n "loop") (= (length args) 1) (not (%kw-p (first args)))
                       (%innermost-for-recursive-p))
                  `(:recurse ,(first args)))
                 ((member n *local-names* :test #'string=)
                  `(:call-expr ,callee ,args))
                 ((member n '("namespace" "dict") :test #'string=)
                  (let ((kws (remove-if-not #'%kw-p args)))
                    `(:global ,n ,@(remove-if #'%kw-p args)
                              ,@(when kws
                                  `((:dict ,@(loop for (nil k v) in kws collect (list k v))))))))
                 ((member n +parser-globals+ :test #'string=)
                  `(:global ,n ,@args))
                 ;; Not local, not a known global: the variable (a macro an
                 ;; includer passes), else the environment's global.
                 (t `(:call-name ,n ,args)))))))

(defun %parse-filter-specs ()
  "| NAME [(ARGS)] ... → ((NAME . ARGS) ...)."
  (let ((specs '()))
    (loop while (%accept-op "|")
          do (let ((name (%expect-name)))
               (loop while (%accept-op ".")
                     do (setf name (concatenate 'string name "." (%expect-name))))
               (push (cons name (when (%op-p (%cur) "(") (%parse-call-args))) specs)))
    (nreverse specs)))

(defun %apply-filter-specs (node specs)
  (dolist (spec specs node)
    (setf node `(:filter ,(car spec) ,node ,@(cdr spec)))))

(defun %parse-filter (node)
  (%apply-filter-specs node (%parse-filter-specs)))

(defun %parse-test (node)
  (%advance)
  (let* ((negated (and (%accept-name "not") t))
         (name (%expect-name)))
    (loop while (%accept-op ".")
          do (setf name (concatenate 'string name "." (%expect-name))))
    (let* ((tok (%cur))
           (args (cond ((%op-p tok "(") (%parse-call-args))
                       ((and (or (member (tok-kind tok) '(:name :string :integer :float))
                                 (%op-p tok "[" "{"))
                             (not (%name-p tok "else" "or" "and")))
                        (when (%name-p tok "is")
                          (%fail tok "You cannot chain multiple tests with is"))
                        (list (%parse-postfix (%parse-primary))))
                       (t '())))
           (test `(:test ,name ,node ,@args)))
      (if negated `(:not ,test) test))))
