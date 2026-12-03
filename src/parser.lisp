(in-package #:template-backend-jinja)

;;; Jinja → template-protocol 0.2.2 IR (0.2.0's ops; 0.2.2 lets break / continue
;;; leave a block set). NORMATIVE for T1; tests/parser-test.lisp
;;; holds the tables. Grammar, precedence, literals and whitespace control
;;; are Jinja 3.1.6's. Scoping is template-protocol's (ir.lisp, SCOPES),
;;; which is Jinja's: the lowering never adds hidden variables, buffers or
;;; reordered calls. What follows is how each construct lowers.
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
;;;   [a, b] (a, b)  (:list A B); (a) → A
;;;   {k: v}         (:dict (K V) ...)
;;;   m(args)        m a macro of the template: (:call-expr "m" (ARGS')),
;;;                  evaluated where it stands (and / or / if-else
;;;                  short-circuit it); its value is the macro's output.
;;;   caller(args)   inside a macro body: (:call-expr "caller" (ARGS')).
;;;   loop(x)        inside the body or else of a recursive for, with no
;;;                  macro between: (:recurse X').
;;;   g(args)        any other call: (:global "g" ARGS...). For
;;;                  "namespace" and "dict" the keyword arguments become one
;;;                  last positional (:dict ("k" V)...) argument (their names
;;;                  are user data, never keywords): namespace(a=1) →
;;;                  (:global "namespace" (:dict ("a" 1))). An unknown g is
;;;                  left to the validator (forbidden), so are caller()
;;;                  outside a macro and loop() outside a recursive for.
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
;;;                  is a syntax error (a for inside the generation is fine).
;;;
;;; ASSIGNMENT. Each {% set %} is one op where it stands; template-protocol's
;;; frames give Jinja's scoping (a set inside a for body, macro, call block,
;;; block set or generation does not leak; a set inside an if branch does;
;;; a macro sees top-level sets made before it is called).
;;;   {% set x = E %}                 (:set "x" E')
;;;   {% set ns.a = E %}              (:set-attr (:var "ns") "a" E')
;;;   {% set x %}BODY{% endset %}     (:set "x" (:capture . BODY'))
;;;   {% set x | f(A) | g %}BODY{% endset %}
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

(defun %parse-jinja (syntax source name)
  "The IR of SOURCE (a string) for SYNTAX (a JINJA-SYNTAX). NAME goes into
conditions. See the file header."
  (declare (ignore syntax source name))
  (%stub "the Jinja parser"))
