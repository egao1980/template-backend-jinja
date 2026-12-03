(in-package #:template-backend-jinja)

;;; Jinja → template-protocol IR. NORMATIVE for T1; tests/parser-test.lisp
;;; holds the tables. Grammar, precedence, literals and whitespace control
;;; are Jinja 3.1.6's. What follows is how each construct lowers.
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
;;;            forms, :dict entries, :let bindings and :for specs never do.
;;;            The tables compare IR with every (:at …) removed.
;;;
;;; TEXT       Whitespace control is resolved by the parser. Adjacent literal
;;;            text (comments and raw blocks included) is one (:text …);
;;;            empty text makes no op. Line breaks in text become "\n".
;;;
;;; OUTPUT     {{ E }} → (:value (:filter "string" E')), or (:value E') when
;;;            E' is a string literal. "string" is Python's str(), so output
;;;            follows Python's value rules whatever the emitter.
;;;            {{ raise_exception(M) }} → (:raise M').
;;;
;;; EXPRESSIONS (E' is the lowering of E)
;;;   literals       'a' "a" (Python string escapes) → string; 1 → 1;
;;;                  1.5 / 1e3 → double-float (correctly rounded);
;;;                  -1 → -1 (a minus on a number literal folds);
;;;                  true True → :true; false False → :false;
;;;                  none None → :none
;;;   name           (:var "name")
;;;   a.b  a['b']    (:get A "b");  a[i] → (:get A I)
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
;;;   g(args)        (:global "g" ARGS...) when g is not a macro of the
;;;                  template. For "namespace" and "dict" the keyword
;;;                  arguments become one last positional (:dict ("k" V)...)
;;;                  argument (their names are user data, never keywords):
;;;                  namespace(a=1) → (:global "namespace" (:dict ("a" 1))).
;;;                  An unknown g is left to the validator (forbidden).
;;;   m(args)        a call of a macro of the template: see MACROS.
;;;
;;; STATEMENTS
;;;   {% if A %}X{% elif B %}Y{% else %}Z{% endif %}
;;;                  (:if A' (X) ((:if B' (Y) (Z)))); no else → (:if A' (X))
;;;   {% for T in I [if F] [recursive] %}X[{% else %}Y]{% endfor %}
;;;                  (:for (T I' [:filter F']) (X) [:else (Y)]); T a string,
;;;                  or a list of strings for "a, b" / "(a, b)". loop.x is
;;;                  (:get (:var "loop") "x"). recursive: out of scope.
;;;   {% break %} {% continue %}  (:break) (:continue)
;;;   {% raw %}…{% endraw %}      text
;;;   {% generation %}X{% endgeneration %}  (generation tag only) X spliced
;;;                  in place, as its own scope.
;;;
;;; SCOPES       The template body, a for body (and its else), a macro body,
;;;              a call-block body, a block-set body and a generation body.
;;;              An if branch is not a scope: its assignments outlive it.
;;;
;;; ASSIGNMENT
;;;   {% set x = E %}REST (directly in a scope body)
;;;                  (:let (("x" E')) . REST), REST the lowered rest of the
;;;                  scope body. Tuple targets: out of scope.
;;;   STATEMENT      an expression run for its effect is
;;;                  (:let (("" EXPR))) — the name "" is never a Jinja name.
;;;   {% set ns.a = E %}
;;;                  (:let (("" (:method (:var "ns") "jinja:set" "a" E'))))
;;;   ASSIGNMENT INSIDE IF BRANCHES. Let x1…xn be the names a {% set %}
;;;   assigns inside the branches (at any if depth, not inside a nested
;;;   scope) of an if op that sits directly in a scope body, in order of
;;;   first assignment. That op lowers to
;;;     (:let (("jinja:set:x1" (:global "namespace" (:dict ("value" (:var "x1")))))
;;;            …)
;;;       IF-OP
;;;       (:let (("x1" (:get (:var "jinja:set:x1") "value")) …) . REST))
;;;   and inside the branches {% set xi = E %}BRANCH-REST is
;;;     (:let (("xi" E'))
;;;       (:let (("" (:method (:var "jinja:set:xi") "jinja:set" "value" (:var "xi")))))
;;;       . BRANCH-REST)
;;;   so after the if, xi is the branch's value or the one it had before.
;;;
;;; OUTPUT TARGETS. Inside a macro body, a call-block body or a block-set
;;; body, output is collected in a JINJA-BUFFER (values.lisp) instead of
;;; going to the emitter: (:text S) becomes
;;;     (:let (("" (:method (:var B) "jinja:write" S))))
;;; and (:value X) becomes
;;;     (:let (("" (:method (:var B) "jinja:write" X))))
;;; with X as above, B the buffer's variable: "jinja:out" in a macro body,
;;; "jinja:buf:N" in a block set or call block. (:raise …) is unchanged.
;;;
;;; BUFFERS. "jinja:buf:N": N counts from 1 per template, in source order of
;;; the construct's first character (the "{" of a block set or call block,
;;; the macro name of a macro call).
;;;
;;;   {% set x %}BODY{% endset %}REST       ({% set x | f %} filters it)
;;;     (:let (("jinja:buf:N" (:global "jinja:buffer")))
;;;       BODY-WRITING-TO-"jinja:buf:N"…
;;;       (:let (("x" (:method (:var "jinja:buf:N") "jinja:string"))) . REST))
;;;     with the filter: ("x" (:filter "f" (:method …))).
;;;
;;; MACROS. {% macro m(a, b=D) %}BODY{% endmacro %} makes no op where it
;;; stands; the header gets ("m" ("a" ("b" D') "jinja:out") . BODY') with
;;; BODY' writing to "jinja:out". A macro returns its output as a string, so
;;; a call m(ARGS) anywhere in the expressions of an op O is replaced by
;;; (:method (:var "jinja:buf:N") "jinja:string") and O becomes
;;;     (:let (("jinja:buf:N" (:global "jinja:buffer")) …)   ; every call of O, N order
;;;       (:call "m" (ARGS' … (:kw "jinja:out" (:var "jinja:buf:N")))) …
;;;       O')
;;; with one :call per macro call in evaluation order (the calls inside a
;;; call's arguments first, then left to right). O' is O with the
;;; replacements; for a set, REST is inside O' as usual. The calls run
;;; before O even when they sit under and / or / if-else (Jinja would
;;; skip them); output is the same unless a macro has an effect.
;;;   {{ caller() }} in a macro body → (:call "caller" ()) (written into
;;;   the caller's buffer, which is the macro's: see call blocks).
;;;   {% call m(ARGS) %}BODY{% endcall %}
;;;     (:let (("jinja:buf:N" (:global "jinja:buffer")))
;;;       (:call "m" (ARGS' (:kw "jinja:out" (:var "jinja:buf:N")))
;;;              :caller (BODY-WRITING-TO-"jinja:buf:N"))
;;;       OUTPUT (:method (:var "jinja:buf:N") "jinja:string"))
;;;   OUTPUT X: the output op of X in the current target.
;;;   Out of scope: caller(args), varargs, kwargs, macro calls in a for's
;;;   if filter, macros imported from other templates.
;;;
;;; SYNTAX ERRORS: TEMPLATE-SYNTAX-ERROR, NAME the :name given, LINE and
;;; COLUMN of:
;;;   an unterminated {{ {% {#         its opener
;;;   an unclosed block (if, for, macro, block set, call, raw, generation)
;;;                                    the opening tag's "{"
;;;   a stray end / else / elif tag, an unknown tag
;;;                                    that tag's "{"
;;;   an unexpected token in an expression
;;;                                    that token's first character
;;;   an unterminated string literal   its opening quote
;;;   an expression ending too early   the closing "}}" or "%}"

(defun %parse-jinja (syntax source name)
  "The IR of SOURCE (a string) for SYNTAX (a JINJA-SYNTAX). NAME goes into
conditions. See the file header."
  (declare (ignore syntax source name))
  (%stub "the Jinja parser"))
