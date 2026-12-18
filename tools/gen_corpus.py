"""Generate the frozen conformance corpora of template-backend-jinja.

Run once, by hand; the Lisp tests never run Python:

    uv run --with 'jinja2==3.1.6' --with 'transformers==5.25.1' --with huggingface_hub \
        python -I tools/gen_corpus.py jinja            # tests/corpus/jinja/*.sexp
    uv run ... python -I tools/gen_corpus.py chat      # tests/corpus/chat/<model>/
    uv run ... python -I tools/gen_corpus.py i18n      # tests/corpus/i18n/cases.sexp
    uv run ... python -I tools/gen_corpus.py gated DIR # Llama / Gemma into DIR (never committed)

Run from the checkout root. The `jinja` corpus renders each case with plain
Jinja 3.1 (a SandboxedEnvironment with Jinja's defaults: its own tojson and
globals, Undefined) and the case's own trim_blocks / lstrip_blocks /
keep_trailing_newline / loopcontrols. Cases of syntax `hf-chat` render through
transformers' own compile function, so they get transformers' environment:
trim and lstrip on, loopcontrols, the `{% generation %}` tag, its tojson,
raise_exception, strftime_now, dict and namespace. A sandbox SecurityError from
an unsafe attribute (a name starting with "_") is recorded as an undefined
error naming it; transformers refusing to store such a name, as its message.
A template Jinja parses but Python cannot compile (break inside
{% generation %}) is a compile-error with Python's message. The `chat` corpus renders real
chat templates through transformers' render_jinja_template, the function
apply_chat_template calls. strftime_now reads a fixed clock: 2026-07-04
09:05:03.

A case may give other templates (:templates, a DictLoader) for include and
extends; a missing one is recorded as :not-found with the names Jinja tried. A
case marked :gap renders differently in template-protocol today (the issue
named); the tests skip and count it.

Output format (read by tests/support.lisp): Lisp forms, one per case. Values:
dict (:dict (KEY VALUE)...), list #(...), True :true, False :false,
None :null, str "...", int, float as a double (1.5d0).
"""

import datetime as _dt
import json
import os
import platform
import re
import sys

import jinja2
import jinja2.ext
import jinja2.sandbox

FIXED_NOW = _dt.datetime(2026, 7, 4, 9, 5, 3)
ROOT = os.getcwd()


# ---------------------------------------------------------------- sexp output

def sx_string(s):
    return '"' + s.replace("\\", "\\\\").replace('"', '\\"') + '"'


def sx(v):
    if v is None:
        return ":null"
    if v is True:
        return ":true"
    if v is False:
        return ":false"
    if isinstance(v, str):
        return sx_string(v)
    if isinstance(v, int):
        return str(v)
    if isinstance(v, float):
        r = repr(v)
        if "inf" in r or "nan" in r:
            raise ValueError("no inf / nan in the corpus")
        if "e" in r:
            m, e = r.split("e")
            if "." not in m:
                m += ".0"
            return m + "d" + str(int(e))
        return r + "d0"
    if isinstance(v, dict):
        return "(:dict" + "".join(" (" + sx(k) + " " + sx(x) + ")" for k, x in v.items()) + ")"
    if isinstance(v, (list, tuple)):
        return "#(" + " ".join(sx(x) for x in v) + ")"
    raise TypeError(f"cannot write {v!r}")


def versions():
    import transformers
    return (f"jinja2 {jinja2.__version__}, transformers {transformers.__version__}, "
            f"Python {platform.python_version()}")


# ---------------------------------------------------------------- environments

def chat_utils():
    from transformers.utils import chat_template_utils as c

    class FixedDatetime(_dt.datetime):
        @classmethod
        def now(cls, tz=None):
            return FIXED_NOW

    c.datetime = FixedDatetime
    c._compile_jinja_template.cache_clear()
    return c


def hf_env():
    """transformers' chat-template Environment (its filters and globals)."""
    c = chat_utils()
    return c._cached_compile_jinja_template("x").environment


def jinja_env(trim, lstrip, keep, loopcontrols, templates=None):
    """Plain Jinja: its defaults, in its sandbox (the :untrusted profile).
    TEMPLATES (name -> source) are what include / extends reach."""
    return jinja2.sandbox.SandboxedEnvironment(
        trim_blocks=trim, lstrip_blocks=lstrip, keep_trailing_newline=keep,
        extensions=[jinja2.ext.loopcontrols] if loopcontrols else [],
        loader=jinja2.DictLoader(templates or {}))


# ---------------------------------------------------------------- jinja corpus
#
# (name, template, context, options). Options: trim, lstrip, keep, loop
# (Jinja's trim_blocks, lstrip_blocks, keep_trailing_newline, the loopcontrols
# extension; default False), or syntax="hf-chat" (transformers' environment).

TREE = [{"v": 1, "c": [{"v": 2, "c": [{"v": 3}]}, {"v": 3}]}, {"v": 4}]

MSGS = [{"role": "system", "content": "Be brief."},
        {"role": "user", "content": "Hi"},
        {"role": "assistant", "content": "Hello!"},
        {"role": "user", "content": "Bye"}]

GROUPS = {}
GAPS = {}  # group -> {case name: issue}: Jinja's output, not yet expressible in the IR


def group(name):
    def add(cases):
        GROUPS[name] = cases
    return add


group("whitespace")([
    ("plain-text", "Hello, world!", {}, {}),
    ("empty", "", {}, {}),
    ("trailing-newline-dropped", "a\n", {}, {}),
    ("trailing-newlines-one-dropped", "a\n\n", {}, {}),
    ("trailing-newline-kept", "a\n", {}, {"keep": True}),
    ("crlf-normalized", "a\r\nb\r\n{{ x }}\rc", {"x": 1}, {}),
    ("value-adjacent-text", "<{{ x }}>", {"x": "v"}, {}),
    ("strip-left-value", "a  \n  {{- x }}", {"x": "v"}, {}),
    ("strip-right-value", "{{ x -}}  \n  b", {"x": "v"}, {}),
    ("strip-both-block", "a \n{%- if true -%}\n b \n{%- endif -%}\n c", {}, {}),
    ("strip-comment", "a  {#- note -#}  b", {}, {}),
    ("comment-removed", "a{# note #}b", {}, {}),
    ("comment-multiline", "a{# one\ntwo #}b\nc", {}, {}),
    ("block-newlines-default", "{% if true %}\nyes\n{% endif %}\nend", {}, {}),
    ("trim-blocks", "{% if true %}\nyes\n{% endif %}\nend", {}, {"trim": True}),
    ("trim-blocks-not-values", "{{ x }}\nnext", {"x": 1}, {"trim": True}),
    ("trim-blocks-comment", "{# c #}\nnext", {}, {"trim": True}),
    ("lstrip-blocks", "  {% if true %}\n  yes\n  {% endif %}\nend", {}, {"lstrip": True}),
    ("lstrip-blocks-tabs", "\t {% if true %}x{% endif %}", {}, {"lstrip": True}),
    ("lstrip-not-after-text", "a  {% if true %}x{% endif %}", {}, {"lstrip": True}),
    ("lstrip-comment", "  {# c #}x", {}, {"lstrip": True}),
    ("trim-and-lstrip", "<ul>\n  {% for i in xs %}\n  <li>{{ i }}</li>\n  {% endfor %}\n</ul>",
     {"xs": [1, 2]}, {"trim": True, "lstrip": True}),
    ("plus-disables-lstrip", "  {%+ if true %}x{% endif %}", {}, {"lstrip": True}),
    ("plus-disables-trim", "{% if true +%}\nx{% endif %}", {}, {"trim": True}),
    ("minus-beats-trim", "{% if true -%}\n\n  x{% endif %}", {}, {"trim": True}),
    ("hf-chat-style", "{%- for m in messages %}\n{{- m.role }}: {{ m.content }}\n{% endfor %}",
     {"messages": MSGS}, {"trim": True, "lstrip": True}),
    ("raw-block", "{% raw %}{{ not }} {% evaluated %}{% endraw %}", {}, {}),
    ("raw-block-strip", "a {%- raw -%} {{ x }} {%- endraw -%} b", {}, {}),
    ("unicode-text", "Привет, {{ who }} — 世界 ✓", {"who": "мир"}, {}),
    ("braces-in-text", "{ not a tag } {x}", {}, {}),
])

group("expressions")([
    ("literal-int", "{{ 42 }}", {}, {}),
    ("literal-negative", "{{ -7 }}", {}, {}),
    ("literal-float", "{{ 1.5 }} {{ 2.0 }} {{ 0.1 }} {{ 1e3 }}", {}, {}),
    ("literal-bools", "{{ true }} {{ false }} {{ True }} {{ False }}", {}, {}),
    ("literal-none", "{{ none }}|{{ None }}", {}, {}),
    ("string-quotes", "{{ 'single' }} {{ \"double\" }} {{ 'it\\'s' }} {{ \"say \\\"hi\\\"\" }}", {}, {}),
    ("string-escapes", "{{ 'a\\nb\\tc\\\\d' }}", {}, {}),
    ("string-unicode-escape", "{{ '\\u00e9\\u4e16' }}", {}, {}),
    ("var-string", "{{ s }}", {"s": "text"}, {}),
    ("var-int-float", "{{ i }} {{ f }} {{ g }}", {"i": 3, "f": 2.5, "g": 1e20}, {}),
    ("var-bool-null", "{{ t }} {{ f }} {{ n }}", {"t": True, "f": False, "n": None}, {}),
    ("var-list-repr", "{{ xs }}", {"xs": [1, "a", None, True, 1.5]}, {}),
    ("var-dict-repr", "{{ d }}", {"d": {"a": 1, "b": "it's", "c": [None]}}, {}),
    ("undefined-prints-empty", "[{{ missing }}]", {}, {}),
    ("attribute-lookup", "{{ m.role }}", {"m": {"role": "user"}}, {}),
    ("item-lookup", "{{ m['role'] }}", {"m": {"role": "user"}}, {}),
    ("nested-lookup", "{{ messages[1]['content'] }} {{ messages[0].role }}", {"messages": MSGS}, {}),
    ("negative-index", "{{ xs[-1] }}", {"xs": [1, 2, 3]}, {}),
    ("missing-key-undefined", "[{{ m.nope }}]", {"m": {}}, {}),
    ("undefined-attribute-errors", "{{ missing.attr }}", {}, {}),
    ("undefined-item-errors", "{{ missing['k'] }}", {}, {}),
    ("missing-key-attribute-errors", "{{ m.nope.x }}", {"m": {}}, {}),
    ("undefined-attribute-errors-hf-chat", "{{ messages[0].nope.x }}", {"messages": MSGS}, {"syntax": "hf-chat"}),
    ("undefined-iterates-empty", "{% for i in missing %}x{% endfor %}ok", {}, {}),
    ("slice-tail", "{{ xs[1:] }}", {"xs": [1, 2, 3]}, {}),
    ("slice-head", "{{ xs[:2] }}", {"xs": [1, 2, 3]}, {}),
    ("slice-reverse", "{{ xs[::-1] }}", {"xs": [1, 2, 3]}, {}),
    ("slice-step", "{{ xs[::2] }} {{ xs[1:-1] }}", {"xs": [1, 2, 3, 4, 5]}, {}),
    ("slice-string", "{{ s[1:3] }} {{ s[::-1] }} {{ s[-3:] }}", {"s": "abcdef"}, {}),
    ("slice-messages", "{% for m in messages[1:] %}{{ m.role }} {% endfor %}", {"messages": MSGS}, {}),
    ("arith", "{{ 1 + 2 }} {{ 7 - 10 }} {{ 3 * 4 }} {{ 7 / 2 }} {{ 7 // 2 }} {{ 7 % 3 }} {{ 2 ** 10 }}", {}, {}),
    ("arith-float", "{{ 0.1 + 0.2 }} {{ 1 / 3 }} {{ 6 / 3 }} {{ -7 // 2 }}", {}, {}),
    ("precedence", "{{ 1 + 2 * 3 }} {{ (1 + 2) * 3 }} {{ -2 ** 2 }} {{ 2 ** 3 ** 2 }}", {}, {}),
    ("string-plus", "{{ 'a' + 'b' }}", {}, {}),
    ("list-plus", "{{ [1] + [2, 3] }}", {}, {}),
    ("string-times", "{{ '-' * 5 }}", {}, {}),
    ("tilde-concat", "{{ 'n=' ~ 1 ~ ' ' ~ none ~ ' ' ~ true ~ ' ' ~ 1.5 }}", {}, {}),
    ("tilde-undefined", "[{{ 'a' ~ missing ~ 'b' }}]", {}, {}),
    ("compare", "{{ 1 < 2 }} {{ 2 <= 1 }} {{ 'a' < 'b' }} {{ 1 == 1.0 }} {{ 'x' != 'y' }} {{ 3 >= 3 }} {{ 4 > 5 }}", {}, {}),
    ("compare-chain", "{{ 1 < 2 < 3 }} {{ 3 > 2 > 2 }}", {}, {}),
    ("equality-mixed", "{{ 1 == '1' }} {{ none == none }} {{ [1, 2] == [1, 2] }}", {}, {}),
    ("in-operator", "{{ 'b' in 'abc' }} {{ 2 in [1, 2] }} {{ 'k' in d }} {{ 'z' not in d }}", {"d": {"k": 1}}, {}),
    ("and-or-values", "{{ 0 or 'x' }} {{ 1 and 'y' }} {{ '' and 'z' }} {{ none or false }}", {}, {}),
    ("not", "{{ not true }} {{ not '' }} {{ not xs }}", {"xs": []}, {}),
    ("conditional-expr", "{{ 'yes' if x else 'no' }} {{ 'a' if not x }}", {"x": True}, {}),
    ("conditional-no-else", "[{{ 'a' if x }}]", {"x": False}, {}),
    ("list-literal", "{{ [1, 'two', [3]] }}", {}, {}),
    ("tuple-literal", "{{ (1, 2) }} {{ (1,) }}", {}, {}),
    ("dict-literal", "{{ {'a': 1, 'b': [true]} }}", {}, {}),
    ("parenthesized", "{{ (('x')) }}", {}, {}),
    ("truthiness", "{% for v in [0, 1, '', 'a', [], [0], none, true] %}{{ 'T' if v else 'F' }}{% endfor %}", {}, {}),
    # 2026-12-17 review (template-backend-jinja#29, #32, #35)
    ("literal-float-out-of-range", "{{ 1e400 }} {{ 1e-400 }} {{ 1e308 }} {{ 5e-324 }} {{ 0e999 }} {{ 1.5e3 }}", {}, {}),
    ("namespace-holds-itself", "{% set ns = namespace() %}{% set ns.x = ns %}{{ ns }}", {}, {}),
    ("namespace-holds-itself-in-list", "{% set ns = namespace(a=1) %}{% set ns.l = [ns, {'k': ns}] %}{{ ns }}", {}, {}),
    ("percent-tuple", "{{ '%s-%s' % (1, 2) }} {{ '%05.1f|%-3d|%x' % (2.25, 7, 255) }} {{ '%r' % ('a',) }}", {}, {}),
    # Python operator rules on plain data (#35; template-protocol#50)
    ("bools-as-ints", "{{ true + 1 }} {{ 1 + false }} {{ true - 1 }} {{ true * 3 }} {{ 3 * true }} {{ true / 2 }} {{ true // 1 }} {{ true % 2 }} {{ 7 % true }} {{ true ** 2 }} {{ -true }} {{ -false }} {{ true + true }} {{ 1.5 + true }}", {}, {}),
    ("bools-compare", "{{ 1 == true }} {{ 0 == false }} {{ true == 1.0 }} {{ true != 1 }} {{ false < true }} {{ true < 2 }} {{ true >= 1 }} {{ 1 in [true] }} {{ true in [1] }} {{ false in (0,) }} {{ none == false }} {{ true == 'True' }}", {}, {}),
    ("bools-repeat", "{{ true * 'ab' }}|{{ 'ab' * false }}|{{ [1] * true }}|{{ false * [1] }}", {}, {}),
    ("bools-from-context", "{{ t + 1 }} {{ f * 2 }} {{ t == 1 }} {{ 0 == f }}", {"t": True, "f": False}, {}),
    ("bool-plus-str", "{{ true + 'a' }}", {}, {}),
    ("percent-any", "{{ '%d items' % 3 }} {{ '%s' % none }} {{ '%s' % [1, 2] }} {{ '%d' % true }} {{ '%s' % false }} {{ '%5.1f' % 2.25 }} {{ '%s' % 'x' }} {{ '%r' % 'x' }} {{ '%x' % 255 }} {{ '100%%' % () }}", {}, {}),
    ("percent-mapping", "{{ '%(a)s-%(b)d' % d }} {{ '%s' % {'k': 1} }} {{ '%(k)r' % {'k': 'v'} }}", {"d": {"a": "x", "b": 2}}, {}),
])

group("statements")([
    ("if-true", "{% if x %}yes{% endif %}", {"x": 1}, {}),
    ("if-false", "[{% if x %}yes{% endif %}]", {"x": 0}, {}),
    ("if-else", "{% if x %}yes{% else %}no{% endif %}", {"x": ""}, {}),
    ("if-elif", "{% for n in [1, 2, 3] %}{% if n == 1 %}one{% elif n == 2 %}two{% else %}many{% endif %} {% endfor %}", {}, {}),
    ("if-elif-no-else", "{% for n in [1, 2, 3] %}{% if n == 1 %}a{% elif n == 2 %}b{% endif %}{% endfor %}", {}, {}),
    ("if-nested", "{% if a %}{% if b %}ab{% else %}a{% endif %}{% endif %}", {"a": True, "b": False}, {}),
    ("for-list", "{% for x in xs %}{{ x }},{% endfor %}", {"xs": [1, 2, 3]}, {}),
    ("for-else", "{% for x in xs %}{{ x }}{% else %}empty{% endfor %}", {"xs": []}, {}),
    ("for-else-undefined", "{% for x in nope %}{{ x }}{% else %}empty{% endfor %}", {}, {}),
    ("for-string", "{% for c in 'abc' %}{{ c }}.{% endfor %}", {}, {}),
    ("for-dict-keys", "{% for k in d %}{{ k }} {% endfor %}", {"d": {"b": 1, "a": 2}}, {}),
    ("for-items-unpack", "{% for k, v in d.items() %}{{ k }}={{ v }};{% endfor %}", {"d": {"b": 1, "a": 2}}, {}),
    ("for-unpack-paren", "{% for (a, b) in pairs %}{{ a }}{{ b }} {% endfor %}", {"pairs": [[1, 2], [3, 4]]}, {}),
    ("loop-vars", "{% for x in 'abc' %}{{ loop.index }}{{ loop.index0 }}{{ loop.revindex }}{{ loop.revindex0 }}{{ loop.first }}{{ loop.last }}{{ loop.length }} {% endfor %}", {}, {}),
    ("loop-prev-next", "{% for x in [1, 2, 3] %}[{{ loop.previtem }}|{{ loop.nextitem }}]{% endfor %}", {}, {}),
    ("loop-nested", "{% for a in [1, 2] %}{% for b in 'xy' %}{{ loop.index }}{{ b }}{% endfor %}{{ loop.index }};{% endfor %}", {}, {}),
    ("for-filter", "{% for x in range(10) if x is odd %}{{ x }}{% endfor %}", {}, {}),
    ("for-filter-loop-index", "{% for x in xs if x %}{{ loop.index }}:{{ x }} {% endfor %}", {"xs": [0, "a", "", "b"]}, {}),
    ("break", "{% for x in range(10) %}{% if x == 3 %}{% break %}{% endif %}{{ x }}{% endfor %}", {}, {"loop": True}),
    ("continue", "{% for x in range(5) %}{% if x is even %}{% continue %}{% endif %}{{ x }}{% endfor %}", {}, {"loop": True}),
    ("break-hf-chat", "{% for x in range(10) %}{% if x == 3 %}{% break %}{% endif %}{{ x }}{% endfor %}", {}, {"syntax": "hf-chat"}),
    ("for-recursive", "{% for n in tree recursive %}{{ n.v }}{% if n.c %}[{{ loop(n.c) }}]{% endif %}{% endfor %}", {"tree": TREE}, {}),
    ("for-recursive-depth", "{% for n in tree recursive %}{{ loop.depth }}{{ loop.depth0 }}{{ loop.index }}{% if n.c %}({{ loop(n.c) }}){% endif %} {% endfor %}", {"tree": TREE}, {}),
    ("for-recursive-scope", "{% set x = 'o' %}{% for n in tree recursive %}{{ x }}{% set x = n.v %}{{ x }}{% if n.c %}({{ loop(n.c) }}){% endif %}{% endfor %}{{ x }}", {"tree": TREE}, {}),
    ("for-recursive-filter", "{% for n in tree if n.v != 3 recursive %}{{ n.v }}{% if n.c %}[{{ loop(n.c) | trim }}]{% endif %}{% endfor %}", {"tree": TREE}, {}),
    ("for-recursive-in-set", "{% for n in tree recursive %}{% set inner %}{{ loop(n.c) if n.c }}{% endset %}<{{ n.v }}{{ inner }}>{% endfor %}", {"tree": TREE}, {}),
    ("loop-depth-plain", "{% for x in [1] %}{% for y in [2] %}{{ loop.depth }}{{ loop.depth0 }}{% endfor %}{% endfor %}", {}, {}),
    ("set-simple", "{% set x = 'v' %}{{ x }}", {}, {}),
    ("set-shadows-context", "{{ x }}{% set x = 2 %}{{ x }}", {"x": 1}, {}),
    ("set-expression", "{% set n = xs | length %}{{ n * 2 }}", {"xs": [1, 2]}, {}),
    ("set-in-if-leaks", "{% if true %}{% set x = 'in' %}{% endif %}{{ x }}", {}, {}),
    ("set-in-if-not-taken", "{% if false %}{% set x = 'in' %}{% endif %}[{{ x }}]", {"x": "ctx"}, {}),
    ("set-in-if-else", "{% if c %}{% set x = 'a' %}{% else %}{% set x = 'b' %}{% endif %}{{ x }}", {"c": False}, {}),
    ("set-in-elif", "{% if a %}{% set x = 1 %}{% elif b %}{% set x = 2 %}{% endif %}{{ x }}", {"a": False, "b": True}, {}),
    ("set-in-nested-if", "{% if a %}{% if b %}{% set x = 'ab' %}{% endif %}{% endif %}{{ x }}", {"a": True, "b": True}, {}),
    ("set-in-for-scoped", "{% set x = 'out' %}{% for i in [1] %}{% set x = 'in' %}{{ x }}{% endfor %}{{ x }}", {}, {}),
    ("set-in-for-reads-outer-first", "{% set x = 'out' %}{% for i in [1, 2] %}{{ x }}{% set x = i %}{{ x }}{% endfor %}{{ x }}", {}, {}),
    ("set-in-for-not-carried", "{% for i in [1, 2] %}[{{ y }}]{% set y = i %}{% endfor %}[{{ y }}]", {}, {}),
    ("set-in-if-in-for-scoped", "{% if true %}{% set x = 1 %}{% endif %}{% for i in [1] %}{% if true %}{% set x = 2 %}{% endif %}{{ x }}{% endfor %}{{ x }}", {}, {}),
    ("set-replaces-in-frame", "{% set x = 1 %}{% set x = x + 1 %}{{ x }}", {}, {}),
    ("set-in-if-in-for", "{% for i in [1, 2] %}{% if i == 2 %}{% set y = i %}{% endif %}[{{ y }}]{% endfor %}", {}, {}),
    ("set-system-message", "{% if messages[0].role == 'system' %}{% set sys = messages[0].content %}{% set rest = messages[1:] %}{% else %}{% set rest = messages %}{% endif %}{{ sys }}|{% for m in rest %}{{ m.role }} {% endfor %}", {"messages": MSGS}, {}),
    ("set-block", "{% set x %}a{{ 1 + 1 }}b{% endset %}[{{ x }}]", {}, {}),
    ("set-block-loop", "{% set x %}{% for i in range(3) %}{{ i }}{% endfor %}{% endset %}{{ x | length }}:{{ x }}", {}, {}),
    ("set-block-filter", "{% set x | upper %}abc{% endset %}{{ x }}", {}, {}),
    ("set-block-nested", "{% set a %}<{% set b %}in{% endset %}{{ b }}>{% endset %}{{ a }}", {}, {}),
    ("set-block-filter-chain", "{% set x | replace('a', 'b') | upper %}aa{% endset %}{{ x }}", {}, {}),
    ("set-block-scoped", "{% set a %}{% set z = 1 %}{{ z }}{% endset %}{{ a }}[{{ z }}]", {}, {}),
    # {% break %} / {% continue %} inside a block set in a loop (template-protocol 0.2.2):
    # the loop breaks or continues, the partial capture is dropped, no assignment.
    ("set-block-break", "{% for i in [1, 2, 3] %}{% set x %}a{{ i }}{% if i == 2 %}{% break %}{% endif %}b{% endset %}[{{ x }}]{% endfor %}", {}, {"loop": True}),
    ("set-block-continue", "{% for i in [1, 2, 3] %}{% set x %}a{{ i }}{% if i == 2 %}{% continue %}{% endif %}b{% endset %}[{{ x }}]{% endfor %}", {}, {"loop": True}),
    ("set-block-break-keeps-value", "{% set ns = namespace(v='init') %}{% for i in [1, 2, 3] %}{% set ns.v %}a{{ i }}{% if i == 2 %}{% break %}{% endif %}b{% endset %}[{{ ns.v }}]{% endfor %}<{{ ns.v }}>", {}, {"loop": True}),
    ("set-block-continue-output-kept", "{% for i in [1, 2, 3] %}<{{ i }}{% set x %}a{% if i == 2 %}{% continue %}{% endif %}{% endset %}{{ x }}>{% endfor %}|", {}, {"loop": True}),
    ("set-block-nested-break", "{% for i in [1, 2, 3] %}{% set y %}o{{ i }}{% set x %}a{{ i }}{% if i == 2 %}{% break %}{% endif %}b{% endset %}({{ x }}){% endset %}[{{ y }}]{% endfor %}", {}, {"loop": True}),
    ("set-block-filter-continue", "{% for i in [1, 2, 3] %}{% set x | upper %}a{{ i }}{% if i == 2 %}{% continue %}{% endif %}{% endset %}{{ x }}{% endfor %}", {}, {"loop": True}),
    ("set-block-break-hf-chat", "{% for m in messages %}{% set x %}{{ m.role }}{% if loop.index == 2 %}{% break %}{% endif %};{% endset %}{{ x }}{% endfor %}", {"messages": MSGS}, {"syntax": "hf-chat"}),
    ("set-block-continue-hf-chat", "{% set ns = namespace(s='') %}{% for m in messages %}{% set ns.s %}{{ ns.s }}{{ m.role[0] }}{% if m.role == 'user' %}{% continue %}{% endif %}{% endset %}{% endfor %}{{ ns.s }}", {"messages": MSGS}, {"syntax": "hf-chat"}),
    ("namespace", "{% set ns = namespace(found=false) %}{% for x in [1, 2, 3] %}{% if x == 2 %}{% set ns.found = true %}{% endif %}{% endfor %}{{ ns.found }}", {}, {}),
    ("namespace-counter", "{% set ns = namespace(n=0) %}{% for x in 'abc' %}{% set ns.n = ns.n + 1 %}{% endfor %}{{ ns.n }}", {}, {}),
    ("namespace-accumulate", "{% set ns = namespace(s='', last=none) %}{% for m in messages %}{% set ns.s = ns.s ~ m.role[0] %}{% set ns.last = loop.index0 %}{% endfor %}{{ ns.s }} {{ ns.last }}", {"messages": MSGS}, {}),
    ("namespace-new-attr", "{% set ns = namespace() %}{% set ns.x = 'late' %}{{ ns.x }}", {}, {}),
    ("namespace-dict-arg", "{% set ns = namespace({'a': 1}, b=2) %}{{ ns.a }}{{ ns.b }}", {}, {}),
    ("namespace-hf-chat", "{% set ns = namespace(n=0) %}{% for x in 'ab' %}{% set ns.n = ns.n + 1 %}{% endfor %}{{ ns.n }} {{ ns }}", {}, {"syntax": "hf-chat"}),
    ("namespace-underscore-read", "{% set ns = namespace(_x=1, a=2) %}[{{ ns._x }}][{{ ns._x is defined }}][{{ ns['_x'] }}]{{ ns.a }} {{ ns }}", {}, {}),
    ("namespace-underscore-set", "{% set ns = namespace() %}{% set ns._y = 2 %}[{{ ns._y }}][{{ ns._y is undefined }}]{{ ns }}", {}, {}),
    ("namespace-underscore-access-errors", "{% set ns = namespace(_x={'k': 1}) %}{{ ns._x.k }}", {}, {}),
    ("namespace-underscore-hf-chat", "{% set ns = namespace(a=1) %}[{{ ns._a }}][{{ ns._a is defined }}][{{ ns['_a'] }}]", {}, {"syntax": "hf-chat"}),
    ("namespace-underscore-make-hf-chat", "{% set ns = namespace(_x=1) %}ok", {}, {"syntax": "hf-chat"}),
    ("namespace-underscore-set-hf-chat", "{% set ns = namespace(a=1) %}{% set ns._x = 1 %}ok", {}, {"syntax": "hf-chat"}),
    ("dict-underscore-key", "{{ d._x }}|{{ d['_x'] }}|{{ d._x is defined }}", {"d": {"_x": 1}}, {}),
    ("dict-underscore-key-hf-chat", "{{ d._x }}|{{ d['_x'] }}|{{ d._x is defined }}", {"d": {"_x": 1}}, {"syntax": "hf-chat"}),
    ("dunder-attribute-undefined", "[{{ d.__class__ }}][{{ d.__class__ is defined }}][{{ 'a'.__class__ is defined }}][{{ xs.__len__ is defined }}]", {"d": {"a": 1}, "xs": [1]}, {}),
    ("dunder-attribute-undefined-hf-chat", "[{{ d.__class__ }}][{{ d.__class__ is defined }}][{{ 'a'.__class__ is defined }}]", {"d": {"a": 1}}, {"syntax": "hf-chat"}),
    ("dunder-access-errors", "{{ d.__class__.__name__ }}", {"d": {"a": 1}}, {}),
    ("macro-simple", "{% macro hi(name) %}Hi {{ name }}!{% endmacro %}{{ hi('Bob') }}", {}, {}),
    ("macro-defaults", "{% macro f(a, b='B', c=1 + 1) %}{{ a }}{{ b }}{{ c }}{% endmacro %}{{ f(1) }} {{ f(1, 2) }} {{ f(1, c=3) }}", {}, {}),
    ("macro-kwargs", "{% macro f(a, b) %}{{ a }}-{{ b }}{% endmacro %}{{ f(b='y', a='x') }}", {}, {}),
    ("macro-context", "{% macro f() %}{{ who }}{% endmacro %}{{ f() }}", {"who": "ctx"}, {}),
    ("macro-in-expression", "{% macro f(x) %} {{ x }} {% endmacro %}[{{ f('a') | trim }}] {{ f('b') | length }}", {}, {}),
    ("macro-in-set", "{% macro f(x) %}<{{ x }}>{% endmacro %}{% set y = f(1) ~ f(2) %}{{ y }}", {}, {}),
    ("macro-method-on-result", "{% macro f() %}text/nothink{% endmacro %}{{ f().endswith('/nothink') }}", {}, {}),
    ("macro-recursive", "{% macro count(n) %}{{ n }}{% if n > 0 %},{{ count(n - 1) }}{% endif %}{% endmacro %}{{ count(3) }}", {}, {}),
    ("macro-calls-macro", "{% macro a() %}A{% endmacro %}{% macro b() %}[{{ a() }}]{% endmacro %}{{ b() }}", {}, {}),
    ("macro-short-circuit", "{% macro f(x) %}<{{ x }}>{% endmacro %}{{ false and f(1) }}|{{ true or f(2) }}|{{ f(3) if false else 'n' }}|{{ f(4) if true }}", {}, {}),
    ("macro-sees-top-level-set", "{% set x = 1 %}{% macro f() %}{{ x }}{% endmacro %}{% set x = 2 %}{{ f() }}", {}, {}),
    ("macro-sees-set-in-if", "{% macro f() %}{{ x }}{% endmacro %}{% if true %}{% set x = 3 %}{% endif %}{{ f() }}", {}, {}),
    ("macro-not-loop-locals", "{% macro f() %}[{{ i }}]{% endmacro %}{% for i in [1] %}{{ f() }}{% endfor %}", {}, {}),
    ("macro-set-scoped", "{% macro f() %}{% set z = 1 %}{{ z }}{% endmacro %}{{ f() }}[{{ z }}]", {}, {}),
    ("call-block", "{% macro wrap(tag) %}<{{ tag }}>{{ caller() }}</{{ tag }}>{% endmacro %}{% call wrap('b') %}bold {{ x }}{% endcall %}", {"x": 1}, {}),
    ("call-block-twice", "{% macro twice() %}{{ caller() }}{{ caller() }}{% endmacro %}{% call twice() %}ab{% endcall %}", {}, {}),
    ("call-block-params", "{% macro w() %}{{ caller(1, 2) }}|{{ caller(3) | trim }}{% endmacro %}{% call(a, b=5, c=9) w() %} {{ a }}{{ b }}{{ c }} {% endcall %}", {}, {}),
    ("call-block-sees-locals", "{% macro w() %}{{ caller() }}{% endmacro %}{% for i in [7] %}{% call w() %}{{ i }}{% set q = 1 %}{% endcall %}{% endfor %}[{{ q }}]", {}, {}),
    ("raise-in-if", "{% if x %}{{ raise_exception('x is set') }}{% endif %}ok", {"x": False}, {"syntax": "hf-chat"}),
    ("raise", "{% if x %}{{ raise_exception('x is set: ' ~ x) }}{% endif %}ok", {"x": 5}, {"syntax": "hf-chat"}),
    ("raise-in-expression", "{{ 'fine' if ok else raise_exception('not ok') }}", {"ok": False}, {"syntax": "hf-chat"}),
    ("generation-tag", "{% for m in messages %}{% if m.role == 'assistant' %}{% generation %}{{ m.content }}{% endgeneration %}{% else %}{{ m.content }}{% endif %}|{% endfor %}", {"messages": MSGS}, {"syntax": "hf-chat"}),
    ("generation-scope", "{% set x = 'o' %}{% generation %}{% set x = 'g' %}{{ x }}{% endgeneration %}{{ x }}", {}, {"syntax": "hf-chat"}),
    ("hf-chat-trims", "{% for m in messages %}\n  {% if loop.first %}\n[{{ m.role }}]\n  {% endif %}\n{% endfor %}", {"messages": MSGS}, {"syntax": "hf-chat"}),
    ("generation-loop-inside", "{% generation %}{% for x in [1, 2, 3] %}{% if x == 2 %}{% break %}{% endif %}{{ x }}{% endfor %}{% endgeneration %}", {}, {"syntax": "hf-chat"}),
    # {% with %} (template-backend-jinja#22): a scope; the values are read
    # outside it, so a later target does not see an earlier one.
    ("with", "{% with a = 1 %}[{{ a }}]{% endwith %}[{{ a }}]", {"a": 0}, {}),
    ("with-values-read-outside", "{% with a = 1, b = a %}{{ a }}{{ b }}{% endwith %}", {"a": 0}, {}),
    ("with-empty", "{% with %}{% set a = 2 %}{{ a }}{% endwith %}[{{ a }}]", {}, {}),
    ("with-set-does-not-leak", "{% with a = 1 %}{% set b = 2 %}{% endwith %}[{{ a }}{{ b }}]", {"a": 0}, {}),
    ("with-sees-set-inside", "{% with f = 'X' %}{% set g = f %}{{ g }}{% endwith %}", {}, {}),
    ("with-in-loop", "{% for x in [1, 2] %}{% with y = x * 10 %}{{ y }},{% endwith %}{% endfor %}", {}, {}),
    ("with-break", "{% for x in [1, 2] %}{{ x }}{% with %}{% break %}{% endwith %}{% endfor %}", {}, {"loop": True}),
    ("with-loop-name", "{% with loop = 'W' %}{{ loop }}{% endwith %}", {}, {}),
    ("with-trim-hf-chat", "{% with a = 'x' %}\n  {{ a }}\n{% endwith %}\n", {}, {"syntax": "hf-chat"}),
])

group("filters")([
    ("abs", "{{ -3 | abs }} {{ 2.5 | abs }}", {}, {}),
    ("capitalize", "{{ 'hELLO world' | capitalize }}", {}, {}),
    ("default", "[{{ missing | default('d') }}] [{{ none | default('d') }}] [{{ '' | default('d', true) }}] [{{ x | d('z') }}]", {"x": 0}, {}),
    ("dictsort", "{% for k, v in d | dictsort %}{{ k }}{{ v }}{% endfor %}", {"d": {"b": 2, "a": 1, "C": 3}}, {}),
    ("first-last", "{{ xs | first }} {{ xs | last }} {{ 'abc' | first }}", {"xs": [1, 2, 3]}, {}),
    ("float-int", "{{ '3.5' | float }} {{ 3.9 | int }} {{ '42' | int }} {{ 'x' | int }} {{ 'x' | float }} {{ 2 | float }}", {}, {}),
    ("indent", "{{ 'a\nb\n\nc' | indent }}|{{ 'a\nb' | indent(2, true) }}|{{ 'a\nb' | indent(first=true, width='> ') }}", {}, {}),
    ("items", "{% for k, v in d | items %}{{ k }}:{{ v }} {% endfor %}", {"d": {"x": 1, "y": 2}}, {}),
    ("join", "{{ [1, 2, 3] | join }} {{ ['a', 'b'] | join(', ') }} {{ users | join(', ', attribute='name') }}", {"users": [{"name": "a"}, {"name": "b"}]}, {}),
    ("length-count", "{{ [1, 2] | length }} {{ 'abc' | length }} {{ {'a': 1} | length }} {{ xs | count }}", {"xs": [1]}, {}),
    ("list", "{{ 'abc' | list }} {{ (1, 2) | list }} {{ {'k': 1} | list }}", {}, {}),
    ("lower-upper", "{{ 'MiXeD' | lower }} {{ 'MiXeD' | upper }}", {}, {}),
    ("map-attribute", "{{ messages | map(attribute='role') | join(',') }}", {"messages": MSGS}, {}),
    ("map-filter", "{{ ['a', 'b'] | map('upper') | list }}", {}, {}),
    ("max-min", "{{ [3, 1, 2] | max }} {{ [3, 1, 2] | min }} {{ ['b', 'a'] | min }}", {}, {}),
    ("select-reject", "{{ [1, 2, 3, 4] | select('odd') | list }} {{ [1, 2, 3, 4] | reject('odd') | list }} {{ [0, 1, '', 'a'] | select | list }}", {}, {}),
    ("selectattr", "{{ messages | selectattr('role', 'equalto', 'user') | map(attribute='content') | join('/') }}", {"messages": MSGS}, {}),
    ("selectattr-defined", "{{ ms | selectattr('tool_calls', 'defined') | list | length }}", {"ms": [{"role": "a", "tool_calls": []}, {"role": "b"}]}, {}),
    ("rejectattr", "{{ messages | rejectattr('role', '==', 'system') | list | length }}", {"messages": MSGS}, {}),
    ("replace", "{{ 'a-b-c' | replace('-', '+') }} {{ 'aaa' | replace('a', 'b', 2) }}", {}, {}),
    ("reverse", "{{ [1, 2, 3] | reverse | list }} {{ 'abc' | reverse }}", {}, {}),
    ("round", "{{ 2.5 | round }} {{ 3.14159 | round(2) }} {{ 2.1 | round(0, 'ceil') }} {{ 2.9 | round(method='floor') }}", {}, {}),
    ("safe", "{{ '<b>' | safe }}", {}, {}),
    ("sort", "{{ [3, 1, 2] | sort }} {{ ['b', 'A', 'c'] | sort }} {{ [3, 1, 2] | sort(reverse=true) }} {{ users | sort(attribute='age') | map(attribute='name') | join }}", {"users": [{"name": "x", "age": 3}, {"name": "y", "age": 1}]}, {}),
    ("string", "{{ 1 | string }} {{ none | string }} {{ [1, 'a'] | string }} {{ {'k': none} | string }} {{ true | string }}", {}, {}),
    ("string-of-dict-context", "{{ tool | string }}", {"tool": {"name": "f", "parameters": {"type": "object", "required": ["a"]}, "strict": False, "x": 1.0}}, {}),
    ("sum", "{{ [1, 2, 3] | sum }} {{ [1.5, 1] | sum }} {{ users | sum(attribute='n') }} {{ [1] | sum(start=10) }}", {"users": [{"n": 1}, {"n": 2}]}, {}),
    ("title", "{{ 'hello wORLD-x' | title }}", {}, {}),
    ("tojson-scalars", "{{ 1 | tojson }} {{ 1.5 | tojson }} {{ 'a\"b' | tojson }} {{ none | tojson }} {{ true | tojson }} {{ false | tojson }}", {}, {"syntax": "hf-chat"}),
    ("tojson-containers", "{{ [1, 'a', none] | tojson }} {{ {'b': 1, 'a': [true]} | tojson }}", {}, {"syntax": "hf-chat"}),
    ("tojson-context-order", "{{ tools | tojson }}", {"tools": [{"type": "function", "function": {"name": "get_weather", "description": "Get the weather", "parameters": {"type": "object", "properties": {"city": {"type": "string"}}, "required": ["city"]}}}]}, {"syntax": "hf-chat"}),
    ("tojson-unicode", "{{ s | tojson }} {{ s | tojson(ensure_ascii=true) }}", {"s": "é世 <&> '\n\t\u0001"}, {"syntax": "hf-chat"}),
    ("tojson-indent", "{{ d | tojson(indent=2) }}|{{ d | tojson(indent=4) }}|{{ [] | tojson(indent=2) }}|{{ {} | tojson(indent=2) }}", {"d": {"a": [1, {"b": None}], "c": {}}}, {"syntax": "hf-chat"}),
    ("tojson-separators-sort", "{{ d | tojson(separators=(',', ':')) }} {{ d | tojson(sort_keys=true) }}", {"d": {"b": 1, "a": [1, 2]}}, {"syntax": "hf-chat"}),
    ("tojson-runtime-jinja", "{{ d | tojson }}", {"d": {"b": "<\u00e9>", "a": 1}}, {}),
    ("tojson-runtime-hf-chat", "{{ d | tojson }}", {"d": {"b": "<\u00e9>", "a": 1}}, {"syntax": "hf-chat"}),
    ("jinja-tojson", "{{ 1 | tojson }} {{ 1.5 | tojson }} {{ none | tojson }} {{ true | tojson }} {{ {'b': 1, 'a': [true, 'x']} | tojson }} {{ s | tojson }}", {"s": "é世 <&> 'q' \"d\"\n"}, {}),
    ("jinja-tojson-context-sorted", "{{ tools | tojson }}", {"tools": [{"type": "function", "function": {"name": "f", "parameters": {"type": "object", "required": ["a"]}}}]}, {}),
    ("jinja-tojson-indent", "{{ d | tojson(indent=2) }}|{{ [] | tojson(indent=2) }}", {"d": {"b": [1, {"c": None}], "a": {}}}, {}),
    ("trim", "[{{ '  a b \n' | trim }}] [{{ 'xxaxx' | trim('x') }}]", {}, {}),
    ("unique", "{{ [1, 2, 1, 3, 2] | unique | list }} {{ ['a', 'A', 'b'] | unique | list }}", {}, {}),
    ("wordcount", "{{ 'one two  three' | wordcount }}", {}, {}),
    ("chained", "{{ '  Hello  ' | trim | lower | replace('l', 'L') | length }}", {}, {}),
    ("filter-precedence", "{{ 1 + [1, 2] | length }} {{ -3 | abs }} {{ not '' | length }}", {}, {}),
    # 2026-12-17 review (template-backend-jinja#29, #30, #33, #35)
    ("float-int-exponents", "{{ '1e400' | float }} {{ '-1e400' | float }} {{ '1e-400' | float }} {{ '1e-400' | int }} {{ ('9' * 400) | float }} {{ ('0.' ~ '0' * 400 ~ '1e400') | float }} {{ '-0.0' | float }} {{ '1_000.5' | float }}", {}, {}),
    ("int-digits", "{{ ('9' * 5000) | int }} {{ ('9' * 4300) | int | string | length }}", {}, {}),
    ("round-extremes", "{{ 1.5 | round(400) }} {{ 1.5 | round(-400) }} {{ -1.5 | round(-400) }} {{ 1 | round(-400) }} {{ 15 | round(-1) }} {{ 5 | round(-1) }} {{ 2.675 | round(2) }} {{ 1e300 | round(-308) }} {{ 42 | round }} {{ 1.5 | round(308, 'ceil') }} {{ 1.5 | round(-323, 'ceil') }} {{ 15 | round(-1, 'ceil') }}", {}, {}),
    ("unique-mixed", "{{ [1, 1.0, true, 'a', 'A', none, (1, 2), (1, 2), 2] | unique | list }} {{ ['a', 'A'] | unique(case_sensitive=true) | list }}", {}, {}),
    ("unique-unhashable", "{{ [[1], [1]] | unique | list }}", {}, {}),
    ("format-positional", "{{ '%s' | format('a') }} {{ '%s-%s' | format(1, 2) }} {{ '%%|%s' | format(true) }} {{ '%d %i %u' | format(3.9, true, -2.5) }} {{ '%s' | format([1, 'a']) }}", {}, {}),
    ("format-keywords", "{{ '%(a)s+%(b)r' | format(a=1, b='x') }} {{ '%s %(a)s' | format(a=1) }}", {}, {}),
    ("format-flags-width-precision", "{{ '%5.2f|%-6d|%06.1f|%+d|% d' | format(3.14159, 42, 2.5, 7, 7) }} {{ '%.3s|%10s|%-10s|' | format('abcdef', 'r', 'l') }} {{ '%*d|%-*d|%.*f' | format(5, 1, 4, 2, 2, 3.14159) }} {{ '%5s|%-5s|' | format(none, true) }}", {}, {}),
    ("format-integers-chars", "{{ '%x %X %o %#x %#o %c %c' | format(255, 255, 8, 255, 8, 65, 'z') }} {{ '%r %a' | format('\u00e9', '\u00e9') }}", {}, {}),
    ("format-floats", "{{ '%e %E %g %G %g %g' | format(12345.678, 0.000123, 12345.678, 1e-10, 100000, 1000000) }} {{ '%.0f %.1f %f' | format(2.5, 0.25, 1e20) }} {{ '%g %g %g %#g' | format(0.0001, 0.00001, 123456789, 1.5) }} {{ '%.2e' | format(0) }} {{ '%f' | format(-0.0) }}", {}, {}),
    ("format-hf-chat", "{{ '%s: %d' | format('n', 3) }}", {}, {"syntax": "hf-chat"}),
    # template-backend-jinja#37
    ("center", "[{{ 'ab' | center(7) }}][{{ 'ab' | center(5) }}][{{ 'abc' | center(6) }}][{{ 'abc' | center(2) }}][{{ 'abc' | center | length }}][{{ '' | center(3) }}][{{ x | center(4) }}]", {"x": "q"}, {}),
    ("center-keyword", "[{{ 'a' | center(width=4) }}][{{ 'abcd' | center(9) }}]", {}, {}),
])

group("tests")([
    ("defined", "{{ x is defined }} {{ y is defined }} {{ y is undefined }} {{ m.k is defined }} {{ m.z is not defined }}", {"x": None, "m": {"k": 1}}, {}),
    ("none", "{{ x is none }} {{ y is none }} {{ z is not none }}", {"x": None, "y": 0, "z": ""}, {}),
    ("string", "{{ 'a' is string }} {{ 1 is string }} {{ x is string }} {{ xs is not string }}", {"x": "s", "xs": ["s"]}, {}),
    ("number-integer-float", "{{ 1 is number }} {{ 1.5 is number }} {{ 1 is integer }} {{ 1.5 is integer }} {{ 1.5 is float }} {{ true is number }} {{ 'a' is number }}", {}, {}),
    ("boolean-true-false", "{{ true is boolean }} {{ 1 is boolean }} {{ true is true }} {{ 1 is true }} {{ false is false }} {{ none is false }}", {}, {}),
    ("mapping-sequence-iterable", "{{ d is mapping }} {{ xs is mapping }} {{ xs is sequence }} {{ 'a' is sequence }} {{ d is sequence }} {{ xs is iterable }} {{ 1 is iterable }} {{ 'a' is iterable }}", {"d": {"a": 1}, "xs": [1]}, {}),
    ("odd-even-divisible", "{{ 3 is odd }} {{ 3 is even }} {{ 9 is divisibleby 3 }} {{ 9 is divisibleby(2) }}", {}, {}),
    ("comparison-tests", "{{ 1 is eq 1 }} {{ 1 is equalto 2 }} {{ 1 is ne 2 }} {{ 1 is lt 2 }} {{ 1 is le 1 }} {{ 2 is gt 1 }} {{ 2 is ge 3 }}", {}, {}),
    ("in-test", "{{ 2 is in [1, 2] }} {{ 'x' is in 'abc' }}", {}, {}),
    ("lower-upper-tests", "{{ 'abc' is lower }} {{ 'Abc' is lower }} {{ 'ABC' is upper }}", {}, {}),
    ("sameas", "{{ none is sameas none }} {{ true is sameas true }} {{ 1 is sameas true }}", {}, {}),
    ("test-in-condition", "{% for m in messages %}{% if m.content is string and m.role is not none %}{{ loop.index }}{% endif %}{% endfor %}", {"messages": MSGS}, {}),
])

group("methods")([
    ("strip", "[{{ '  a  '.strip() }}] [{{ 'xxaxx'.strip('x') }}] [{{ '  a  '.lstrip() }}] [{{ '  a  '.rstrip() }}] [{{ '\n\ta\n'.strip() }}]", {}, {}),
    ("lstrip-rstrip-chars", "[{{ 'abcba'.lstrip('ab') }}] [{{ 'abcba'.rstrip('ab') }}]", {}, {}),
    ("startswith-endswith", "{{ 'hello'.startswith('he') }} {{ 'hello'.endswith('lo') }} {{ 'hello'.startswith(('x', 'h')) }} {{ 'hello'.endswith('x') }}", {}, {}),
    ("startswith-list-errors", "{{ 'abc'.startswith(['a']) }}", {}, {}),
    ("endswith-list-errors", "{{ 'abc'.endswith(['c']) }}", {}, {}),
    ("startswith-context-list-errors", "{{ s.startswith(p) }}", {"s": "abc", "p": ["a"]}, {}),
    ("endswith-none-errors", "{{ 'abc'.endswith(none) }}", {}, {}),
    ("startswith-dict-errors-hf-chat", "{{ 'abc'.startswith({'a': 1}) }}", {}, {"syntax": "hf-chat"}),
    ("split", "{{ 'a,b,,c'.split(',') }} {{ ' a  b '.split() }} {{ 'a,b,c'.split(',', 1) }} {{ 'abc'.split('x') }}", {}, {}),
    ("rsplit", "{{ 'a,b,c'.rsplit(',', 1) }} {{ 'a b'.rsplit() }}", {}, {}),
    ("split-index", "{{ 'x</think>y'.split('</think>')[-1] }} {{ 'x</think>y'.split('</think>')[0] }}", {}, {}),
    ("case-methods", "{{ 'aB'.lower() }} {{ 'aB'.upper() }} {{ 'hello world'.title() }} {{ 'hELLO'.capitalize() }}", {}, {}),
    ("replace", "{{ 'aaa'.replace('a', 'b') }} {{ 'aaa'.replace('a', 'b', 1) }}", {}, {}),
    ("find-count", "{{ 'hello'.find('l') }} {{ 'hello'.find('z') }} {{ 'hello'.count('l') }}", {}, {}),
    ("join-method", "{{ ', '.join(['a', 'b']) }}", {}, {}),
    ("splitlines", "{{ 'a\nb\r\nc'.splitlines() }}", {}, {}),
    ("chained-methods", "{{ content.split('</think>')[-1].lstrip('\\n') }}", {"content": "<think>r</think>\n\nanswer"}, {}),
    ("dict-items-keys-values", "{{ d.items() | list }} {{ d.keys() | list }} {{ d.values() | list }}", {"d": {"b": 1, "a": 2}}, {}),
    ("dict-get", "{{ d.get('a') }} {{ d.get('z') }} {{ d.get('z', 'dflt') }}", {"d": {"a": 1}}, {}),
    ("method-on-context-string", "{{ m.content.strip() | upper }}", {"m": {"content": "  hi  "}}, {}),
])

group("globals")([
    ("range", "{{ range(3) | list }} {{ range(1, 4) | list }} {{ range(10, 0, -3) | list }}", {}, {}),
    ("range-loop", "{% for i in range(2) %}{{ i }}{% endfor %}", {}, {}),
    ("dict-global", "{{ dict(a=1, b='x') }} {{ dict(a=1).a }}", {}, {}),
    ("dict-global-hf-chat", "{{ dict(a=1, b='x') }} {{ dict(a=1).a }}", {}, {"syntax": "hf-chat"}),
    ("strftime-now", "{{ strftime_now('%Y-%m-%d') }} {{ strftime_now('%d %B %Y') }} {{ strftime_now('%B %d, %Y') }}", {}, {"syntax": "hf-chat"}),
    ("strftime-now-more", "{{ strftime_now('%H:%M:%S %a %A %b %y %j %p %I') }}", {}, {"syntax": "hf-chat"}),
    ("raise-exception", "{{ raise_exception('Only user and assistant roles are supported!') }}", {}, {"syntax": "hf-chat"}),
    ("raise-exception-concat", "{% for m in messages %}{% if m.role not in ['user', 'assistant'] %}{{ raise_exception('Unexpected role: ' + m.role) }}{% endif %}{% endfor %}", {"messages": MSGS}, {"syntax": "hf-chat"}),
])

# Template inheritance and include (template-backend-jinja#9). Options:
# "templates", the other templates by name (a DictLoader); the case's own
# template renders with from_string. Cases Jinja renders differently from
# what template-protocol 0.4.0 can express name the gap in GAPS: the test
# skips them and counts them.

BASE = "<title>{% block title %}Site{% endblock %}</title>\n<main>{% block body %}empty{% endblock %}</main>\n"
LAYOUT = {"base.html": BASE}

INHERITANCE_GAPS = {}

GAPS["inheritance"] = INHERITANCE_GAPS

group("inheritance")([
    ("extends-default-blocks", "{% extends 'base.html' %}", {}, {"templates": LAYOUT}),
    ("extends-override", "{% extends 'base.html' %}{% block title %}Home{% endblock %}", {},
     {"templates": LAYOUT}),
    ("extends-both-blocks",
     "{% extends 'base.html' %}\n{% block body %}Hi {{ user }}{% endblock %}\n{% block title %}T{% endblock %}\n",
     {"user": "Ann"}, {"templates": LAYOUT}),
    ("extends-text-outside-blocks-dropped",
     "{% extends 'base.html' %}junk{{ user }}{% block title %}T{% endblock %}more", {"user": "x"},
     {"templates": LAYOUT}),
    ("extends-text-before-tag-kept", "pre {% extends 'base.html' %}{% block title %}T{% endblock %}", {},
     {"templates": LAYOUT}),
    ("extends-trim-lstrip",
     "{% extends 'base.html' %}\n{% block title %}\n  T\n{% endblock %}\n  {% block body %}\n  B\n  {% endblock %}\n",
     {}, {"templates": LAYOUT, "trim": True, "lstrip": True}),
    ("extends-set-before", "{% set who = 'Bo' %}{% extends 'base.html' %}{% block body %}{{ who }}{% endblock %}",
     {}, {"templates": LAYOUT}),
    ("extends-set-after", "{% extends 'base.html' %}{% set who = 'Cy' %}{% block body %}{{ who }}{% endblock %}",
     {}, {"templates": LAYOUT}),
    ("extends-parent-sees-child-set", "{% extends 'p' %}{% set v = 5 %}", {},
     {"templates": {"p": "v={{ v }}{% block b %}{% endblock %}"}}),
    ("extends-output-in-tags-dropped",
     "{% extends 'base.html' %}{% for i in [1, 2] %}X{% endfor %}{% if true %}Y{% endif %}", {},
     {"templates": LAYOUT}),
    ("extends-block-in-if", "{% extends 'base.html' %}{% if false %}{% block title %}In if{% endblock %}{% endif %}",
     {}, {"templates": LAYOUT}),
    ("extends-block-only-in-child", "{% extends 'base.html' %}{% block extra %}never{% endblock %}", {},
     {"templates": LAYOUT}),
    ("extends-render-data", "{% extends 'p' %}{% block b %}[{{ x }}]{% endblock %}", {"x": 7},
     {"templates": {"p": "{{ x }}{% block b %}{% endblock %}"}}),
    ("extends-macro-in-override",
     "{% extends 'base.html' %}{% macro em(t) %}*{{ t }}*{% endmacro %}{% block title %}{{ em('M') }}{% endblock %}",
     {}, {"templates": LAYOUT}),
    ("extends-three-levels", "{% extends 'mid' %}{% block a %}C{{ super() }}{% endblock %}", {},
     {"templates": {"base": "[{% block a %}B{% endblock %}|{% block b %}b{% endblock %}]",
                    "mid": "{% extends 'base' %}{% block a %}M{{ super() }}{% endblock %}{% block b %}m{% endblock %}"}}),
    ("extends-nested-blocks", "{% extends 'p' %}{% block inner %}X{% endblock %}", {},
     {"templates": {"p": "{% block outer %}<{% block inner %}I{% endblock %}>{% endblock %}"}}),
    ("extends-override-outer-keeps-inner",
     "{% extends 'p' %}{% block outer %}({% block inner %}J{% endblock %}){% endblock %}", {},
     {"templates": {"p": "{% block outer %}<{% block inner %}I{% endblock %}>{% endblock %}"}}),
    ("extends-block-sees-parent-loop", "{% extends 'p' %}{% block item %}<{{ i }}>{% endblock %}", {},
     {"templates": {"p": "{% for i in [1, 2] %}{% block item scoped %}{{ i }}{% endblock %}{% endfor %}"}}),
    ("super-call", "{% extends 'base.html' %}{% block title %}{{ super() }} - Home{% endblock %}", {},
     {"templates": LAYOUT}),
    ("super-filtered", "{% extends 'base.html' %}{% block title %}{{ super() | upper }}{% endblock %}", {},
     {"templates": LAYOUT}),
    ("super-twice", "{% extends 'base.html' %}{% block title %}{{ super() }}{{ super() }}{% endblock %}", {},
     {"templates": LAYOUT}),
    ("super-in-loop", "{% extends 'base.html' %}{% block title %}{% for i in [1, 2] %}{{ super() }}{% endfor %}{% endblock %}",
     {}, {"templates": LAYOUT}),
    ("super-no-parent", "{% block b %}[{{ super() }}]{% endblock %}", {}, {}),
    ("block-standalone", "a{% block b %}B{% endblock %}c", {}, {}),
    ("block-endblock-name", "{% block b %}B{% endblock b %}", {}, {}),
    ("block-sees-top-level-set", "{% set v = 1 %}{% block b %}[{{ v }}]{% endblock %}", {}, {}),
    ("block-scoped-in-loop", "{% for i in [1, 2] %}{% block b scoped %}[{{ i }}]{% endblock %}{% endfor %}", {}, {}),
    ("block-unscoped-in-loop", "{% for i in [1, 2] %}{% block b %}[{{ i }}]{% endblock %}{% endfor %}", {}, {}),
    ("block-required-overridden", "{% extends 'p' %}{% block t %}X{% endblock %}", {},
     {"templates": {"p": "<{% block t required %}{% endblock %}>"}}),
    ("self-block", "{% block t %}T{% endblock %}|{{ self.t() }}|{{ self.t() | lower }}", {}, {}),
    ("self-block-before-definition", "{{ self.t() }}|{% block t %}T{% endblock %}", {}, {}),
    ("self-block-overridden", "{% extends 'p' %}{% block t %}C{% endblock %}", {},
     {"templates": {"p": "{% block t %}P{% endblock %}={{ self.t() }}"}}),
    ("self-ancestor-block", "{% extends 'base.html' %}{% block body %}{{ self.title() }}{% endblock %}", {},
     {"templates": LAYOUT}),
    ("include", "a{% include 'i' %}c", {}, {"templates": {"i": "B"}}),
    ("include-sees-data", "{% include 'i' %}", {"x": 1}, {"templates": {"i": "x={{ x }}"}}),
    ("include-sees-locals", "{% set y = 2 %}{% for z in [3] %}{% include 'i' %}{% endfor %}", {"x": 1},
     {"templates": {"i": "[{{ x }}|{{ y }}|{{ z }}]"}}),
    ("include-with-context", "{% set y = 2 %}{% include 'i' with context %}", {},
     {"templates": {"i": "[{{ y }}]"}}),
    ("include-in-macro", "{% macro m(a) %}{% include 'i' %}{% endmacro %}{{ m(3) }}{{ m(4) }}", {},
     {"templates": {"i": "[{{ a }}]"}}),
    ("include-set-does-not-leak", "{% set y = 2 %}{% include 'i' %}{{ y }}", {},
     {"templates": {"i": "{% set y = 9 %}{{ y }}"}}),
    ("include-variable-name", "{% include name %}", {"name": "i"}, {"templates": {"i": "I"}}),
    ("include-list", "{% include ['missing', 'i2', 'i'] %}", {}, {"templates": {"i": "I", "i2": "I2"}}),
    ("include-ignore-missing", "a{% include 'missing' ignore missing %}b", {}, {}),
    ("include-ignore-missing-with-context", "a{% include 'i' ignore missing with context %}b", {},
     {"templates": {"i": "I"}}),
    ("include-missing", "a{% include 'missing' %}b", {}, {}),
    ("include-list-missing", "{% include ['m1', 'm2'] %}", {}, {}),
    ("include-nested", "{% include 'i' %}", {}, {"templates": {"i": "<{% include 'j' %}>", "j": "J"}}),
    ("include-own-blocks", "{% include 'i' %}", {}, {"templates": {"i": "{% block b %}I{% endblock %}"}}),
    ("include-in-override", "{% extends 'base.html' %}{% block body %}{% include 'card' %}{% endblock %}",
     {"user": "Di"}, {"templates": {**LAYOUT, "card": "[card {{ user }}]"}}),
    ("include-in-override-same-block", "{% extends 'base.html' %}{% block title %}{% include 'i' %}{% endblock %}",
     {}, {"templates": {**LAYOUT, "i": "{% block title %}I{% endblock %}"}}),
    ("include-trim-lstrip", "a\n  {% include 'i' %}\nb", {}, {"templates": {"i": "I\n"}, "trim": True, "lstrip": True}),
    ("include-sees-macros", "{% macro m() %}M{% endmacro %}{% include 'i' %}", {}, {"templates": {"i": "{{ m() }}"}}),
    ("include-without-context", "{% set y = 2 %}{% include 'i' without context %}", {"x": 1},
     {"templates": {"i": "[{{ x }}|{{ y }}]"}}),
    ("include-without-context-in-loop", "{% for z in [3] %}{% include 'i' without context %}{% endfor %}", {},
     {"templates": {"i": "[{{ z }}]"}}),
    ("include-without-context-no-macros", "{% macro m() %}M{% endmacro %}{% include 'i' without context %}", {},
     {"templates": {"i": "[{{ m is defined }}]"}}),
    ("include-without-context-own-blocks",
     "{% extends 'base.html' %}{% block title %}{% include 'i' without context %}{% endblock %}", {},
     {"templates": {**LAYOUT, "i": "{% block title %}I{% endblock %}"}}),
    ("include-without-context-globals", "{% include 'i' without context %}", {},
     {"templates": {"i": "{{ range(2) | list }}"}}),
    ("include-ignore-missing-without-context", "a{% include 'missing' ignore missing without context %}b", {}, {}),
    ("include-without-context-set-does-not-leak", "{% set y = 2 %}{% include 'i' without context %}{{ y }}", {},
     {"templates": {"i": "{% set y = 9 %}{{ y }}"}}),
    ("super-no-parent-filtered", "{% block b %}{{ super() | upper }}{% endblock %}", {}, {}),
    ("self-ancestor-block-in-loop",
     "{% extends 'base.html' %}{% block body %}{% for i in [1] %}{{ self.title() }}{{ i }}{% endfor %}{% endblock %}",
     {}, {"templates": LAYOUT}),
    ("self-block-unscoped-sees-top-level",
     "{% set v = 1 %}{% block t %}[{{ v }}]{% endblock %}{% for v in [2] %}{{ self.t() }}{% endfor %}", {}, {}),
    ("extends-missing", "{% extends 'missing' %}", {}, {}),
    # Name lookup (template-backend-jinja#17; template-protocol 0.7.0 :hide,
    # :call-name, super() without a parent).
    ("include-sees-macros-in-loop", "{% macro m() %}M{% endmacro %}{% for i in [1, 2] %}{% include 'i' %}{% endfor %}",
     {}, {"templates": {"i": "{{ m() }}{{ i }}"}}),
    ("include-nested-sees-macros", "{% macro m() %}M{% endmacro %}{% include 'i' %}", {},
     {"templates": {"i": "<{% include 'j' %}>", "j": "{{ m() }}"}}),
    ("include-macro-shadowed-by-loop-target", "{% macro m() %}M{% endmacro %}{% for m in ['L'] %}{% include 'i' %}{% endfor %}",
     {}, {"templates": {"i": "{{ m }}"}}),
    ("include-macro-shadowed-by-set", "{% macro m() %}M{% endmacro %}{% set m = 'S' %}{% include 'i' %}", {},
     {"templates": {"i": "{{ m }}"}}),
    ("include-macro-after-set", "{% set m = 'S' %}{% macro m() %}M{% endmacro %}{% include 'i' %}", {},
     {"templates": {"i": "{{ m() }}"}}),
    ("include-macro-set-after-tag", "{% macro m() %}M{% endmacro %}{% include 'i' %}{% set m = 'S' %}{{ m }}", {},
     {"templates": {"i": "{{ m() }}|"}}),
    ("include-macro-shadowed-by-param", "{% macro m() %}M{% endmacro %}{% macro w(m) %}{% include 'i' %}{% endmacro %}{{ w('P') }}",
     {}, {"templates": {"i": "{{ m }}"}}),
    ("include-macro-shadowed-by-data", "{% macro m() %}M{% endmacro %}{% include 'i' %}", {"m": "D"},
     {"templates": {"i": "{{ m() }}"}}),
    ("include-call-block-on-includer-macro", "{% macro w() %}<{{ caller() }}>{% endmacro %}{% include 'i' %}", {},
     {"templates": {"i": "{% call w() %}x{% endcall %}"}}),
    ("call-block-unknown-name", "{% call nope() %}x{% endcall %}", {}, {}),
    ("include-calls-unknown", "{% include 'i' %}", {}, {"templates": {"i": "{{ nope() }}"}}),
    ("include-calls-local-macro", "{% macro m() %}M{% endmacro %}{% include 'i' %}", {},
     {"templates": {"i": "{% macro m() %}I{% endmacro %}{{ m() }}"}}),
    ("include-in-loop-no-loop", "{% for i in [1] %}{% include 'i' %}{% endfor %}", {},
     {"templates": {"i": "[{{ loop is defined }}|{{ i }}]"}}),
    ("include-in-loop-loop-from-data", "{% for i in [1] %}{% include 'i' %}{% endfor %}", {"loop": "D"},
     {"templates": {"i": "[{{ loop }}]"}}),
    ("include-in-loop-if", "{% for i in [1] %}{% if true %}{% include 'i' %}{% endif %}{% endfor %}", {},
     {"templates": {"i": "[{{ loop is defined }}]"}}),
    ("include-in-nested-loop", "{% for i in [1] %}{% for j in [2] %}{% include 'i' %}{% endfor %}{% endfor %}", {},
     {"templates": {"i": "[{{ loop is defined }}|{{ i }}{{ j }}]"}}),
    ("include-in-loop-else", "{% for i in [] %}{% else %}{% include 'i' %}{% endfor %}", {},
     {"templates": {"i": "[{{ loop is defined }}]"}}),
    ("include-in-scoped-block-in-loop",
     "{% for i in [1] %}{% block b scoped %}{% include 'i' %}{% endblock %}{% endfor %}", {},
     {"templates": {"i": "[{{ loop is defined }}|{{ i }}]"}}),
    ("include-in-call-block-in-loop",
     "{% macro w() %}{{ caller() }}{% endmacro %}{% for i in [1] %}{% call w() %}{% include 'i' %}{% endcall %}{% endfor %}",
     {}, {"templates": {"i": "[{{ loop is defined }}|{{ i }}]"}}),
    ("include-in-loop-in-macro", "{% macro w() %}{% for i in [1] %}{% include 'i' %}{% endfor %}{% endmacro %}{{ w() }}",
     {}, {"templates": {"i": "[{{ loop is defined }}|{{ i }}]"}}),
    ("include-outside-loop-sees-set-loop", "{% set loop = 'S' %}{% include 'i' %}", {},
     {"templates": {"i": "[{{ loop }}]"}}),
    # A top-level {% set loop %} reaches an include inside a for, a {% with
    # loop %} around it too (template-backend-jinja#22; template-protocol
    # 0.8.0 :hide-scope :inner).
    ("include-in-loop-sees-top-level-set-loop", "{% set loop = 'S' %}{% for x in [1] %}{% include 'i' %}{% endfor %}",
     {"loop": "D"}, {"templates": {"i": "[{{ loop }}]"}}),
    ("include-in-nested-loop-sees-top-level-set-loop",
     "{% set loop = 'S' %}{% for x in [1] %}{% for y in [2] %}{% include 'i' %}{% endfor %}{% endfor %}",
     {"loop": "D"}, {"templates": {"i": "[{{ loop }}]"}}),
    ("include-in-loop-if-sees-top-level-set-loop",
     "{% if true %}{% set loop = 'S' %}{% endif %}{% for x in [1] %}{% include 'i' %}{% endfor %}",
     {"loop": "D"}, {"templates": {"i": "[{{ loop }}]"}}),
    ("include-in-loop-in-macro-sees-top-level-set-loop",
     "{% set loop = 'S' %}{% macro w() %}{% for x in [1] %}{% include 'i' %}{% endfor %}{% endmacro %}{{ w() }}",
     {"loop": "D"}, {"templates": {"i": "[{{ loop }}]"}}),
    ("include-in-loop-set-loop-after", "{% for x in [1] %}{% include 'i' %}{% endfor %}{% set loop = 'S' %}",
     {"loop": "D"}, {"templates": {"i": "[{{ loop }}]"}}),
    ("include-in-loop-in-included", "{% set loop = 'S' %}{% include 'o' %}", {"loop": "D"},
     {"templates": {"o": "{% for x in [1] %}{% include 'i' %}{% endfor %}", "i": "[{{ loop }}]"}}),
    ("include-in-with-loop-in-loop", "{% for x in [1] %}{% with loop = 'W' %}{% include 'i' %}{% endwith %}{% endfor %}",
     {"loop": "D"}, {"templates": {"i": "[{{ loop }}]"}}),
    ("include-in-loop-in-with-loop", "{% with loop = 'W' %}{% for x in [1] %}{% include 'i' %}{% endfor %}{% endwith %}",
     {"loop": "D"}, {"templates": {"i": "[{{ loop }}]"}}),
    ("include-in-loop-in-with-loop-in-loop",
     "{% for x in [1] %}{% with loop = 'W' %}{% for y in [2] %}{% include 'i' %}{% endfor %}{% endwith %}{% endfor %}",
     {"loop": "D"}, {"templates": {"i": "[{{ loop }}]{{ x }}{{ y }}"}}),
    ("include-in-loop-in-macro-param-loop",
     "{% macro w(loop) %}{% for x in [1] %}{% include 'i' %}{% endfor %}{% endmacro %}{{ w('P') }}",
     {"loop": "D"}, {"templates": {"i": "[{{ loop }}]"}}),
    ("include-in-loop-in-with-other", "{% with a = 'A' %}{% for x in [1] %}{% include 'i' %}{% endfor %}{% endwith %}",
     {"loop": "D"}, {"templates": {"i": "[{{ loop }}|{{ a }}]"}}),
    ("include-in-loop-without-context", "{% for i in [1] %}{% include 'i' without context %}{% endfor %}", {"loop": "D"},
     {"templates": {"i": "[{{ loop }}]"}}),
    ("call-unknown-name", "a{{ nope() }}b", {}, {}),
    ("call-unknown-name-in-condition", "{{ nope() if false else 'x' }}", {}, {}),
    ("super-outside-block", "{{ super() }}", {}, {}),
    ("caller-outside-macro", "{{ caller() }}", {}, {}),
    ("super-no-parent-in-loop", "{% for i in [1] %}{% block b scoped %}{{ super() }}{% endblock %}{% endfor %}", {}, {}),
    ("super-no-parent-from-child", "{% extends 'p' %}{% block b %}<{{ super() }}>{% endblock %}", {},
     {"templates": {"p": "{% block b %}[{{ super() }}]{% endblock %}"}}),
    ("super-no-parent-child-only-block", "{% extends 'p' %}{% block c %}{{ super() }}{% endblock %}{% block b %}{{ self.c() }}{% endblock %}",
     {}, {"templates": {"p": "{% block b %}P{% endblock %}"}}),
])


# Imports, macro values and computed extends (template-backend-jinja#11;
# template-protocol 0.5.0 :import, :macro, callee expressions). Not here:
# {% extends [a, b] %}, which Jinja 3.1.6 refuses at render time (its template
# cache keys on the list: TypeError); the backend takes the first name the
# loader has (tests/parser-test.lisp, imports-and-macro-values).

FORMS = ("{% macro input(name, value='') %}<input name=\"{{ name }}\" value=\"{{ value }}\">{% endmacro %}\n"
         "{% macro dialog(title) %}<dialog>{{ title }}:{{ caller() }}</dialog>{% endmacro %}\n"
         "{% macro row(label) %}[{{ label }}|{{ input(label) }}]{% endmacro %}\n"
         "{% set version = '1.2' %}{% set _secret = 's' %}forms loaded\n")
CTX = "{% macro m() %}[{{ x }}]{% endmacro %}{% set seen = x %}"
GREET = "{% set greeting = 'hi' %}{% macro g(n) %}{{ greeting }} {{ n }}{% endmacro %}"
LIBS = {"forms": FORMS, "ctx": CTX, "greet": GREET,
        "outer": "{% import 'greet' as gr %}{% macro twice(n) %}{{ gr.g(n) }}/{{ gr.g(n) }}{% endmacro %}",
        "base.html": BASE}

LOOP_LIBS = {"lp": "{% macro m() %}[{{ loop is defined }}|{{ i }}]{% endmacro %}{% set seen = loop is defined %}"}

GAPS["imports"] = {}

group("imports")([
    ("import-call", "{% import 'forms' as f %}{{ f.input('user') }}", {}, {"templates": LIBS}),
    ("import-call-kw", "{% import 'forms' as f %}{{ f.input('user', value='ann') }}|{{ f.input(name='n') }}", {},
     {"templates": LIBS}),
    ("import-exported-set", "{% import 'forms' as f %}{{ f.version }}", {}, {"templates": LIBS}),
    ("import-module-string", "{% import 'forms' as f %}[{{ f }}]", {}, {"templates": LIBS}),
    ("import-missing-export", "{% import 'forms' as f %}[{{ f.nope }}][{{ f.nope is defined }}]", {},
     {"templates": LIBS}),
    ("import-private-not-exported", "{% import 'forms' as f %}[{{ f._secret is defined }}]", {},
     {"templates": LIBS}),
    ("import-macro-calls-sibling", "{% import 'forms' as f %}{{ f.row('a') }}", {}, {"templates": LIBS}),
    ("import-macro-sees-module-set", "{% import 'greet' as gr %}{{ gr.g('Bo') }}", {}, {"templates": LIBS}),
    ("import-nested", "{% import 'outer' as o %}{{ o.twice(1) }}", {}, {"templates": LIBS}),
    ("import-call-filtered", "{% import 'forms' as f %}{{ f.input('u') | upper }}", {}, {"templates": LIBS}),
    ("import-call-in-condition", "{% import 'forms' as f %}{{ ok and f.input('u') }}|{{ f.input('v') if ok else 'no' }}",
     {"ok": False}, {"templates": LIBS}),
    ("import-call-block", "{% import 'forms' as f %}{% call f.dialog('T') %}body {{ x }}{% endcall %}", {"x": 1},
     {"templates": LIBS}),
    ("import-variable-name", "{% import name as f %}{{ f.version }}", {"name": "forms"}, {"templates": LIBS}),
    ("import-missing", "a{% import 'missing' as f %}b", {}, {"templates": LIBS}),
    ("import-without-context-default", "{% import 'ctx' as c %}{{ c.m() }}|{{ c.seen }}", {"x": 1},
     {"templates": LIBS}),
    ("import-without-context-explicit", "{% import 'ctx' as c without context %}{{ c.m() }}", {"x": 1},
     {"templates": LIBS}),
    ("import-with-context", "{% import 'ctx' as c with context %}{{ c.m() }}|{{ c.seen }}", {"x": 1},
     {"templates": LIBS}),
    ("import-with-context-sees-set", "{% set x = 2 %}{% import 'ctx' as c with context %}{{ c.m() }}", {"x": 1},
     {"templates": LIBS}),
    ("import-in-macro", "{% macro w() %}{% import 'forms' as f %}{{ f.input('m') }}{% endmacro %}{{ w() }}", {},
     {"templates": LIBS}),
    ("import-in-loop", "{% for n in ['a', 'b'] %}{% import 'forms' as f %}{{ f.input(n) }}{% endfor %}", {},
     {"templates": LIBS}),
    ("import-trim-lstrip", "{% import 'forms' as f %}\n  {{ f.input('t') }}\n", {},
     {"templates": LIBS, "trim": True, "lstrip": True}),
    ("from-import", "{% from 'forms' import input %}{{ input('a') }}", {}, {"templates": LIBS}),
    ("from-import-as", "{% from 'forms' import input as i, dialog %}{{ i('a') }}{% call dialog('D') %}x{% endcall %}",
     {}, {"templates": LIBS}),
    ("from-import-set-value", "{% from 'forms' import version, input as i %}{{ version }}", {}, {"templates": LIBS}),
    ("from-import-missing-name", "{% from 'forms' import nope %}[{{ nope is defined }}]", {}, {"templates": LIBS}),
    ("from-import-missing-name-called", "{% from 'forms' import nope %}{{ nope() }}", {}, {"templates": LIBS}),
    ("from-import-with-context", "{% from 'ctx' import m with context %}{{ m() }}", {"x": 3}, {"templates": LIBS}),
    ("from-import-without-context", "{% from 'ctx' import m %}{{ m() }}", {"x": 3}, {"templates": LIBS}),
    ("from-import-missing-template", "{% from 'missing' import a %}x", {}, {"templates": LIBS}),
    ("macro-value-set", "{% macro m(x) %}<{{ x }}>{% endmacro %}{% set f = m %}{{ f(1) }}", {}, {}),
    ("macro-value-argument",
     "{% macro twice(f, x) %}{{ f(x) }}{{ f(x) }}{% endmacro %}{% macro m(x) %}<{{ x }}>{% endmacro %}{{ twice(m, 1) }}",
     {}, {}),
    ("macro-value-imported-argument",
     "{% import 'forms' as f %}{% macro apply(g) %}{{ g('q') }}{% endmacro %}{{ apply(f.input) }}", {},
     {"templates": LIBS}),
    ("macro-value-loop", "{% macro a() %}A{% endmacro %}{% macro b() %}B{% endmacro %}{% for g in [a, b] %}{{ g() }}{% endfor %}",
     {}, {}),
    ("macro-value-truthy", "{% macro m() %}{% endmacro %}{% if m %}yes{% endif %}", {}, {}),
    ("macro-value-module-truthy", "{% import 'forms' as f %}{% if f and f.input %}yes{% endif %}", {},
     {"templates": LIBS}),
    ("import-in-child-template",
     "{% extends 'base.html' %}{% import 'forms' as f %}{% block body %}{{ f.input('b') }}{% endblock %}", {},
     {"templates": LIBS}),
    ("from-import-in-block",
     "{% extends 'base.html' %}{% block body %}{% from 'forms' import input %}{{ input('c') }}{% endblock %}", {},
     {"templates": LIBS}),
    ("extends-variable", "{% extends layout %}{% block title %}V{% endblock %}", {"layout": "base.html"},
     {"templates": LIBS}),
    ("extends-variable-missing", "{% extends layout %}", {"layout": "nope"}, {"templates": LIBS}),
    ("extends-set-name", "{% set l = 'base.html' %}{% extends l %}{% block title %}S{% endblock %}", {},
     {"templates": LIBS}),
    # An import with context inside a for never sees its loop (template-protocol 0.7.0 :hide).
    ("import-with-context-in-loop",
     "{% for i in [1] %}{% import 'lp' as l with context %}{{ l.m() }}|{{ l.seen }}{% endfor %}", {},
     {"templates": LOOP_LIBS}),
    ("from-import-with-context-in-loop",
     "{% for i in [1] %}{% from 'lp' import m, seen with context %}{{ m() }}|{{ seen }}{% endfor %}", {},
     {"templates": LOOP_LIBS}),
    ("import-with-context-in-loop-loop-from-data",
     "{% for i in [1] %}{% import 'lp' as l with context %}{{ l.m() }}{% endfor %}", {"loop": "D"},
     {"templates": {"lp": "{% macro m() %}[{{ loop }}]{% endmacro %}"}}),
    ("import-with-context-in-loop-sees-top-level-set-loop",
     "{% set loop = 'S' %}{% for i in [1] %}{% import 'lp' as l with context %}{{ l.m() }}{% endfor %}", {"loop": "D"},
     {"templates": {"lp": "{% macro m() %}[{{ loop }}]{% endmacro %}"}}),
    ("from-import-with-context-in-loop-sees-top-level-set-loop",
     "{% set loop = 'S' %}{% for i in [1] %}{% from 'lp' import m with context %}{{ m() }}{% endfor %}", {"loop": "D"},
     {"templates": {"lp": "{% macro m() %}[{{ loop }}]{% endmacro %}"}}),
    ("import-with-context-in-with-loop-in-loop",
     "{% for i in [1] %}{% with loop = 'W' %}{% import 'lp' as l with context %}{{ l.m() }}{% endwith %}{% endfor %}",
     {"loop": "D"}, {"templates": {"lp": "{% macro m() %}[{{ loop }}]{% endmacro %}"}}),
    ("import-with-context-in-loop-in-with-loop",
     "{% with loop = 'W' %}{% for i in [1] %}{% import 'lp' as l with context %}{{ l.m() }}{% endfor %}{% endwith %}",
     {"loop": "D"}, {"templates": {"lp": "{% macro m() %}[{{ loop }}]{% endmacro %}"}}),
    ("from-import-with-context-in-loop-in-with-loop",
     "{% with loop = 'W' %}{% for i in [1] %}{% from 'lp' import m with context %}{{ m() }}{% endfor %}{% endwith %}",
     {"loop": "D"}, {"templates": {"lp": "{% macro m() %}[{{ loop }}]{% endmacro %}"}}),
    ("import-with-context-in-loop-in-macro-param-loop",
     "{% macro w(loop) %}{% for i in [1] %}{% import 'lp' as l with context %}{{ l.m() }}{% endfor %}{% endmacro %}{{ w('P') }}",
     {"loop": "D"}, {"templates": {"lp": "{% macro m() %}[{{ loop }}]{% endmacro %}"}}),
    ("import-with-context-outside-loop", "{% import 'lp' as l with context %}{{ l.m() }}", {"i": 7},
     {"templates": LOOP_LIBS}),
])


group("syntax-errors")([
    ("block-defined-twice", "{% block a %}{% endblock %}\n{% block a %}{% endblock %}", {}, {}),
    ("block-unclosed", "x\n{% block a %}y", {}, {}),
    ("endblock-wrong-name", "{% block a %}x\n{% endblock b %}", {}, {}),
    ("block-name-missing", "{% block %}{% endblock %}", {}, {}),
    ("unknown-tag", "line1\n{% frobnicate %}", {}, {}),
    ("stray-endif", "a\nb\n{% endif %}", {}, {}),
    ("stray-endfor", "{% if x %}\n{% endfor %}", {}, {}),
    ("bad-expression", "ok\n{{ 1 + }}", {}, {}),
    ("unclosed-paren", "\n\n{{ (1 + 2 }}", {}, {}),
    ("stray-else", "x\n{% else %}", {}, {}),
    ("bad-token", "{{ a $ b }}", {}, {}),
    ("break-without-loop-controls", "{% for x in xs %}\n{% break %}{% endfor %}", {}, {}),
    ("generation-break-hf-chat", "{% for m in messages %}\n{% generation %}{% break %}{% endgeneration %}{% endfor %}", {"messages": MSGS}, {"syntax": "hf-chat"}),
    ("generation-continue-hf-chat", "{% for m in messages %}\n{% generation %}{{ m.role }}{% continue %}{% endgeneration %}{% endfor %}", {"messages": MSGS}, {"syntax": "hf-chat"}),
    ("call-block-break-hf-chat", "{% macro w() %}{{ caller() }}{% endmacro %}{% for x in [1] %}{% call w() %}{% break %}{% endcall %}{% endfor %}", {}, {"syntax": "hf-chat"}),
    ("break-outside-loop-hf-chat", "a\n{% break %}", {}, {"syntax": "hf-chat"}),
    ("from-import-underscore", "x\n{% from 'forms' import _secret %}", {}, {}),
    ("import-without-as", "{% import 'forms' %}", {}, {}),
    ("from-import-nothing", "\n{% from 'forms' import %}", {}, {}),
    # Jinja refuses any store to loop inside a for (template-backend-jinja#22).
    ("for-target-loop", "x\n{% for loop in [1] %}{% endfor %}", {}, {}),
    ("set-loop-in-loop", "{% for x in [1] %}\n{% set loop = 'L' %}{% endfor %}", {}, {}),
    ("set-block-loop-in-loop", "{% for x in [1] %}{% if true %}\n\n{% set loop %}L{% endset %}{% endif %}{% endfor %}", {}, {}),
    ("set-loop-in-macro-in-loop", "{% for x in [1] %}\n{% macro m() %}{% set loop = 1 %}{% endmacro %}{% endfor %}", {}, {}),
    ("set-loop-in-with-in-loop", "{% for x in [1] %}{% with %}\n{% set loop = 1 %}{% endwith %}{% endfor %}", {}, {}),
    ("set-loop-in-loop-else", "{% for x in [] %}{% else %}\n{% set loop = 1 %}{% endfor %}", {}, {}),
    ("with-tuple-target", "\n{% with a, b = 1, 2 %}{% endwith %}", {}, {}),
    ("with-unclosed", "{% with a = 1 %}\nx", {}, {}),
])


def options_sexp(o):
    if o.get("syntax") == "hf-chat":
        return ":hf-chat"
    return "(:trim-blocks {} :lstrip-blocks {} :keep-trailing-newline {} :loop-controls {})".format(
        "t" if o.get("trim") else "nil", "t" if o.get("lstrip") else "nil",
        "t" if o.get("keep") else "nil", "t" if o.get("loop") else "nil")


def undefined_name(message):
    """The name an UndefinedError is about: the last quoted word of
    "'x' is undefined" / "'dict object' has no attribute 'x'"."""
    return re.findall(r"'([^']*)'", message)[-1]


def render_case(template, context, o):
    """(kind, value): ('expected', str), ('error', message: a TemplateError's or a
    TypeError's),
    ('undefined-error', name), ('not-found', names tried), ('syntax-error', line) or ('compile-error',
    Python's SyntaxError message)."""
    try:
        if o.get("syntax") == "hf-chat":
            t = chat_utils()._cached_compile_jinja_template(template)
        else:
            t = jinja_env(o.get("trim", False), o.get("lstrip", False), o.get("keep", False),
                          o.get("loop", False), o.get("templates")).from_string(template)
    except jinja2.TemplateSyntaxError as e:
        return "syntax-error", e.lineno
    except SyntaxError as e:
        # Jinja accepted the template but Python refused the code generated
        # for it ({% break %} inside a {% generation %} or call block): the
        # template cannot be compiled. Python's line is not the template's.
        return "compile-error", e.msg
    try:
        return "expected", t.render(**context)
    except jinja2.TemplatesNotFound as e:
        # include of a list: the names tried, in order.
        return "not-found", list(e.templates)
    except jinja2.TemplateNotFound as e:
        return "not-found", [e.name]
    except jinja2.UndefinedError as e:
        return "undefined-error", undefined_name(e.message)
    except jinja2.exceptions.SecurityError as e:
        m = re.match(r"access to attribute '([^']*)' of '[^']*' object is unsafe\.$", e.message or "")
        if m:
            # The sandbox's unsafe undefined (is_safe_attribute refused the
            # attribute), used: an undefined error about that attribute.
            return "undefined-error", m.group(1)
        # transformers' TemplateNamespace refusing an underscore name.
        return "error", e.message
    except jinja2.TemplateError as e:
        if type(e) is not jinja2.TemplateError:
            raise
        return "error", e.message
    except TypeError as e:
        # A Python TypeError raised while rendering ('abc'.startswith(['a'])):
        # the backend signals a render error with Python's message.
        return "error", str(e)


def gen_jinja():
    out_dir = os.path.join(ROOT, "tests", "corpus", "jinja")
    os.makedirs(out_dir, exist_ok=True)
    total = 0
    for gname, cases in GROUPS.items():
        names = set()
        lines = [f";;; Jinja conformance corpus, group {gname}. Generated by tools/gen_corpus.py",
                 f";;; ({versions()}). Do not edit: regenerate.", ""]
        for name, template, context, o in cases:
            assert name not in names, name
            names.add(name)
            try:
                kind, value = render_case(template, context, o)
            except Exception as e:
                sys.exit(f"case {gname}/{name}: {type(e).__name__}: {e}")
            if gname == "syntax-errors":
                assert kind in ("syntax-error", "compile-error"), (name, kind, value)
            else:
                assert kind not in ("syntax-error", "compile-error"), (name, value)
            extra = ""
            if o.get("templates"):
                extra += f" :templates {sx(o['templates'])}\n"
            if name in GAPS.get(gname, {}):
                extra += f" :gap {sx_string(GAPS[gname][name])}\n"
            lines.append(f"(:case {sx_string(name)}\n :syntax {options_sexp(o)}\n"
                         f" :template {sx_string(template)}\n :context {sx(context)}\n"
                         f"{extra} :{kind} {sx(value)})\n")
            total += 1
        with open(os.path.join(out_dir, gname + ".sexp"), "w", encoding="utf-8", newline="\n") as f:
            f.write("\n".join(lines))
    print(f"jinja corpus: {total} cases in {len(GROUPS)} groups")


# ---------------------------------------------------------------- i18n corpus
#
# jinja2.ext.i18n with newstyle gettext (install_gettext_translations(...,
# newstyle=True)) over a small catalog per locale, in Jinja's sandbox. A case
# gives its locale ("de", "ru"; None: no catalog entries, NullTranslations)
# and autoescape. Catalog entries are written as MAKE-MEMORY-CATALOG reads
# them: (MSGID MSGSTR [:context C]), MSGSTR a string or #(plural forms).

I18N_CATALOGS = {
    "de": [
        ("Hello", "Hallo", None),
        ("Hello %(name)s!", "Hallo %(name)s!", None),
        ("Hello %(user)s!", "Hallo %(user)s!", None),
        ("Hello world", "Hallo Welt", None),
        ("100%% sure", "100%% sicher", None),
        ("Hi <b>%(name)s</b>", "Hallo <b>%(name)s</b> & Co", None),
        ("%(count)s apple", ["%(count)s Apfel", "%(count)s Äpfel"], None),
        ("%(num)s file", ["%(num)s Datei", "%(num)s Dateien"], None),
        ("%(num)d message", ["%(num)d Nachricht", "%(num)d Nachrichten"], None),
        ("%(user)s has %(count)s apple", ["%(user)s hat %(count)s Apfel", "%(user)s hat %(count)s Äpfel"], None),
        ("Open", "Öffnen", "menu"),
        ("Open", "Geöffnet", "state"),
        ("%(count)s message", ["%(count)s Nachricht (Post)", "%(count)s Nachrichten (Post)"], "mail"),
        ("%(num)d new", ["%(num)d neue (%(context)s)", "%(num)d neue (%(context)s, viele)"], "mail"),
    ],
    "ru": [
        ("Hello", "Привет", None),
        ("%(count)s apple", ["%(count)s яблоко", "%(count)s яблока", "%(count)s яблок"], None),
    ],
}

I18N_PLURAL = {
    "de": lambda n: 0 if n == 1 else 1,
    "ru": lambda n: (0 if n % 10 == 1 and n % 100 != 11
                     else 1 if 2 <= n % 10 <= 4 and not 12 <= n % 100 <= 14 else 2),
}


class CatalogTranslations:
    """gettext.NullTranslations-like translations over I18N_CATALOGS."""

    def __init__(self, locale):
        self.plural = I18N_PLURAL.get(locale, lambda n: 0 if n == 1 else 1)
        self.messages = {(c, k): v for k, v, c in I18N_CATALOGS.get(locale, [])}

    def _get(self, context, key, n=None):
        v = self.messages.get((context, key))
        if v is None:
            return None
        if isinstance(v, str):
            return v
        return v[min(self.plural(n), len(v) - 1)] if n is not None else v[0]

    def gettext(self, s):
        r = self._get(None, s)
        return s if r is None else r

    def ngettext(self, s, p, n):
        r = self._get(None, s, n)
        return (s if n == 1 else p) if r is None else r

    def pgettext(self, c, s):
        r = self._get(c, s)
        return s if r is None else r

    def npgettext(self, c, s, p, n):
        r = self._get(c, s, n)
        return (s if n == 1 else p) if r is None else r


I18N_CASES = [
    # (name, template, context, locale, autoescape)
    ("trans-plain", "{% trans %}Hello{% endtrans %}", {}, "de", False),
    ("trans-plain-ru", "{% trans %}Hello{% endtrans %}", {}, "ru", False),
    ("trans-untranslated", "{% trans %}Goodbye{% endtrans %}", {}, "de", False),
    ("trans-no-catalog", "{% trans %}Hello{% endtrans %}", {}, None, False),
    ("trans-context-variable", "{% trans %}Hello {{ name }}!{% endtrans %}", {"name": "Ada"}, "de", False),
    ("trans-bound-variable", "{% trans user=u.name %}Hello {{ user }}!{% endtrans %}", {"u": {"name": "Ada"}}, "de", False),
    ("trans-bound-shorthand", "{% trans name %}Hello {{ name }}!{% endtrans %}", {"name": "Bo"}, "de", False),
    ("trans-undefined-variable", "[{% trans %}Hello {{ nobody }}!{% endtrans %}]", {}, "de", False),
    ("trans-variable-int", "{% trans name=42 %}Hello {{ name }}!{% endtrans %}", {}, "de", False),
    ("trans-percent", "{% trans %}100% sure{% endtrans %}", {}, "de", False),
    ("trans-percent-untranslated", "{% trans %}50% off, {{ x }}{% endtrans %}", {"x": "now"}, "de", False),
    ("trans-trimmed", "{% trans trimmed %}\n   Hello\n      world\n{% endtrans %}", {}, "de", False),
    ("trans-notrimmed", "[{% trans notrimmed %}\n   Hello\n      world\n{% endtrans %}]", {}, "de", False),
    ("trans-trimmed-with-var", "{% trans trimmed name=n %}\n  Hello\n  {{ name }}!\n{% endtrans %}", {"n": "Ada"}, "de", False),
    ("pluralize-one", "{% trans count=n %}{{ count }} apple{% pluralize %}{{ count }} apples{% endtrans %}", {"n": 1}, "de", False),
    ("pluralize-many", "{% trans count=n %}{{ count }} apple{% pluralize %}{{ count }} apples{% endtrans %}", {"n": 3}, "de", False),
    ("pluralize-zero", "{% trans count=n %}{{ count }} apple{% pluralize %}{{ count }} apples{% endtrans %}", {"n": 0}, "de", False),
    ("pluralize-ru", "{% for n in [1, 2, 5, 11, 21, 22, 111] %}{% trans count=n %}{{ count }} apple{% pluralize %}{{ count }} apples{% endtrans %};{% endfor %}", {}, "ru", False),
    ("pluralize-untranslated", "{% for n in [1, 2] %}{% trans count=n %}{{ count }} pear{% pluralize %}{{ count }} pears{% endtrans %};{% endfor %}", {}, "de", False),
    ("pluralize-length", "{% trans count=xs|length %}{{ count }} apple{% pluralize %}{{ count }} apples{% endtrans %}", {"xs": [1, 2]}, "de", False),
    ("pluralize-call", "{% trans count=xs.count(1) %}{{ count }} apple{% pluralize %}{{ count }} apples{% endtrans %}", {"xs": [1, 1, 2]}, "de", False),
    ("pluralize-first-variable", "{% trans %}{{ count }} apple{% pluralize %}{{ count }} apples{% endtrans %}", {"count": 2}, "de", False),
    ("pluralize-named", "{% trans user=u, count=n %}{{ user }} has {{ count }} apple{% pluralize count %}{{ user }} has {{ count }} apples{% endtrans %}", {"u": "Ada", "n": 4}, "de", False),
    ("pluralize-num", "{% trans num=n %}{{ num }} file{% pluralize %}{{ num }} files{% endtrans %}", {"n": 2}, "de", False),
    ("trans-context", "{% trans \"menu\" %}Open{% endtrans %}|{% trans \"state\" %}Open{% endtrans %}|{% trans %}Open{% endtrans %}", {}, "de", False),
    ("trans-context-plural", "{% for n in [1, 3] %}{% trans \"mail\" count=n %}{{ count }} message{% pluralize %}{{ count }} messages{% endtrans %};{% endfor %}", {}, "de", False),
    ("trans-context-trimmed", "{% trans \"menu\" trimmed %}\n  Open\n{% endtrans %}", {}, "de", False),
    ("underscore", "{{ _('Hello') }} {{ _('Goodbye') }}", {}, "de", False),
    ("gettext-variables", "{{ gettext('Hello %(name)s!', name=n) }}", {"n": "Ada"}, "de", False),
    ("gettext-percent", "{{ gettext('100%% sure') }} {{ _('5%% more') }}", {}, "de", False),
    ("ngettext", "{% for n in [1, 2] %}{{ ngettext('%(num)d message', '%(num)d messages', n) }};{% endfor %}", {}, "de", False),
    ("ngettext-untranslated", "{% for n in [1, 2] %}{{ ngettext('%(num)d dog', '%(num)d dogs', n) }};{% endfor %}", {}, "de", False),
    ("pgettext", "{{ pgettext('menu', 'Open') }} {{ pgettext('state', 'Open') }} {{ pgettext('other', 'Open') }}", {}, "de", False),
    ("npgettext", "{% for n in [1, 2] %}{{ npgettext('mail', '%(num)d new', '%(num)d new', n) }};{% endfor %}", {}, "de", False),
    ("gettext-in-set", "{% set t = _('Hello') %}{{ t | upper }} {{ t | length }}", {}, "de", False),
    ("gettext-as-filter-arg", "{{ ['Hello', 'Open'] | map('string') | join(_('Hello')) }}", {}, "de", False),
    ("gettext-no-catalog", "{{ _('Hello') }} {{ ngettext('%(num)d dog', '%(num)d dogs', 3) }} {{ pgettext('menu', 'Open') }}", {}, None, False),
    ("trans-autoescape", "<p>{% trans name=n %}Hi <b>{{ name }}</b>{% endtrans %}</p>", {"n": "<i>&"}, "de", True),
    ("trans-autoescape-untranslated", "<p>{% trans name=n %}Bye <b>{{ name }}</b> & co{% endtrans %}</p>", {"n": "<i>"}, "de", True),
    ("trans-autoescape-plural", "{% trans count=n, user=u %}{{ user }} has {{ count }} apple{% pluralize %}{{ user }} has {{ count }} apples{% endtrans %}", {"n": 2, "u": "<Ada>"}, "de", True),
    # Syntax errors: Jinja's line.
    ("error-control-structure", "{% trans %}a{% if x %}b{% endif %}{% endtrans %}", {}, "de", False),
    ("error-nested-trans", "{% trans %}a{% trans %}b{% endtrans %}", {}, "de", False),
    ("error-unclosed", "x\n{% trans %}Hello\n", {}, "de", False),
    ("error-attribute-in-body", "{% trans %}Hi {{ u.name }}{% endtrans %}", {}, "de", False),
    ("error-filter-in-body", "{% trans %}Hi {{ name|upper }}{% endtrans %}", {}, "de", False),
    ("error-pluralize-no-variables", "{% trans %}a{% pluralize %}b{% endtrans %}", {}, "de", False),
    ("error-pluralize-unknown", "{% trans count=n %}{{ count }} a{% pluralize x %}b{% endtrans %}", {}, "de", False),
    ("error-two-pluralize", "{% trans count=n %}a{% pluralize %}b{% pluralize %}c{% endtrans %}", {}, "de", False),
    ("error-defined-twice", "\n{% trans a=1, a=2 %}{{ a }}{% endtrans %}", {}, "de", False),
]


def i18n_env(locale, autoescape):
    env = jinja2.sandbox.SandboxedEnvironment(extensions=["jinja2.ext.i18n"], autoescape=autoescape)
    env.install_gettext_translations(CatalogTranslations(locale), newstyle=True)
    return env


def gen_i18n():
    out_dir = os.path.join(ROOT, "tests", "corpus", "i18n")
    os.makedirs(out_dir, exist_ok=True)
    lines = [";;; jinja2.ext.i18n corpus (newstyle gettext). Generated by tools/gen_corpus.py i18n",
             f";;; ({versions()}). Do not edit: regenerate.", ""]
    for locale, entries in I18N_CATALOGS.items():
        es = []
        for k, v, c in entries:
            msgstr = sx_string(v) if isinstance(v, str) else sx(v)
            es.append(f"({sx_string(k)} {msgstr}" + (f" :context {sx_string(c)}" if c else "") + ")")
        lines.append(f"(:catalog {sx_string(locale)}\n :messages (" + "\n             ".join(es) + "))\n")
    names = set()
    for name, template, context, locale, autoescape in I18N_CASES:
        assert name not in names, name
        names.add(name)
        try:
            t = i18n_env(locale, autoescape).from_string(template)
            kind, value = "expected", str(t.render(**context))
        except jinja2.TemplateSyntaxError as e:
            kind, value = "syntax-error", e.lineno
        assert (kind == "syntax-error") == name.startswith("error-"), (name, kind, value)
        lines.append(f"(:case {sx_string(name)}\n :locale {sx(locale)}\n :autoescape {sx(autoescape)}\n"
                     f" :template {sx_string(template)}\n :context {sx(context)}\n :{kind} {sx(value)})\n")
    with open(os.path.join(out_dir, "cases.sexp"), "w", encoding="utf-8", newline="\n") as f:
        f.write("\n".join(lines))
    print(f"i18n corpus: {len(I18N_CASES)} cases")


# ---------------------------------------------------------------- chat corpus

# Templates whose licence allows redistribution. Revisions are pinned.
CHAT_MODELS = [
    # (directory, repo, revision, licence, features)
    ("qwen2.5-7b-instruct", "Qwen/Qwen2.5-7B-Instruct", "a09a35458c702b33eeacc393d103063234e8bc28", "apache-2.0", {"tools"}),
    ("qwen3-8b", "Qwen/Qwen3-8B", "b968826d9c46dd6066d109eabc6255188de91218", "apache-2.0", {"tools", "thinking"}),
    ("mistral-7b-instruct-v0.3", "mistralai/Mistral-7B-Instruct-v0.3", "c170c708c41dac9275d15a8fff4eca08d52bab71", "apache-2.0", {"tools", "no-system-alone"}),
    ("mistral-small-3.1-24b-instruct-2503", "mistralai/Mistral-Small-3.1-24B-Instruct-2503", "6422280d08bb8453a133c022ef110d6fdef41559", "apache-2.0", {"tools"}),
    ("phi-3.5-mini-instruct", "microsoft/Phi-3.5-mini-instruct", "2fe192450127e6a83f7441aef6e3ca586c338b77", "mit", set()),
    ("phi-4-mini-instruct", "microsoft/Phi-4-mini-instruct", "cfbefacb99257ffa30c83adab238a50856ac3083", "mit", {"tools"}),
    ("smollm2-1.7b-instruct", "HuggingFaceTB/SmolLM2-1.7B-Instruct", "31b70e2e869a7173562077fd711b654946d38674", "apache-2.0", set()),
    ("smollm3-3b", "HuggingFaceTB/SmolLM3-3B", "a07cc9a04f16550a088caea529712d1d335b0ac1", "apache-2.0", {"tools", "thinking"}),
    ("granite-3.3-8b-instruct", "ibm-granite/granite-3.3-8b-instruct", "51dd4bc2ade4059a6bd87649d68aa11e4fb2529b", "apache-2.0", {"tools", "documents"}),
    ("granite-4.0-h-tiny", "ibm-granite/granite-4.0-h-tiny", "791e0d3d28c86e106c9b6e0b4cecdee0375b6124", "apache-2.0", {"tools", "documents"}),
    ("olmo-2-1124-7b-instruct", "allenai/OLMo-2-1124-7B-Instruct", "470b1fba1ae01581f270116362ee4aa1b97f4c84", "apache-2.0", set()),
    ("olmo-3-7b-instruct", "allenai/Olmo-3-7B-Instruct", "6e5971d9eba42665f5bd5a0fcf047f299ce1dccc", "apache-2.0", {"tools"}),
    ("deepseek-r1", "deepseek-ai/DeepSeek-R1", "56d4cbbb4d29f4355bab4b9a39ccb717a14ad5ad", "mit", {"tools", "thinking"}),
    ("gpt-oss-20b", "openai/gpt-oss-20b", "6cee5e81ee83917806bbde320786a8fb61efebee", "apache-2.0", {"tools", "thinking"}),
    ("glm-4.5", "zai-org/GLM-4.5", "cbb2c7cfb52fa128a9660cb1a7a78e017899e115", "mit", {"tools", "thinking"}),
]

# Gated or restrictively licensed: rendered only into a local directory.
GATED_MODELS = [
    ("llama-3.1-8b-instruct", "meta-llama/Llama-3.1-8B-Instruct", "0e9e39f249a16976918f6564b8830bc894c89659", "llama3.1", {"tools"}),
    ("llama-3.2-1b-instruct", "meta-llama/Llama-3.2-1B-Instruct", "9213176726f574b556790deb65791e0c5aa438b6", "llama3.2", {"tools"}),
    ("gemma-2-2b-it", "google/gemma-2-2b-it", "299a8560bedf22ed1c72a8a11e7dce4a7f9f51f8", "gemma", {"no-system"}),
    ("gemma-3-4b-it", "google/gemma-3-4b-it", "093f9f388b31de276ce2de164bdc2081324b9767", "gemma", set()),
]

TOOLS = [{"type": "function", "function": {
    "name": "get_weather",
    "description": "Get the current weather in a city.",
    "parameters": {"type": "object",
                   "properties": {"city": {"type": "string", "description": "The city name"},
                                  "unit": {"type": "string", "enum": ["celsius", "fahrenheit"]}},
                   "required": ["city"]}}}]

TOOL_CALL = {"id": "call12345", "type": "function",
             "function": {"name": "get_weather", "arguments": {"city": "Paris", "unit": "celsius"}}}

DOCUMENTS = [{"doc_id": 1, "title": "Weather", "text": "Paris is sunny in July."}]

CONVERSATIONS = [
    # (name, messages, kwargs, required features)
    ("user", [{"role": "user", "content": "Hello!"}], {}, set()),
    ("system-user", [{"role": "system", "content": "You are a helpful assistant."},
                     {"role": "user", "content": "What is 2+2?"}], {}, set()),
    ("multi-turn", [{"role": "system", "content": "You are terse."},
                    {"role": "user", "content": "Hi"},
                    {"role": "assistant", "content": "Hello."},
                    {"role": "user", "content": "Name a colour."},
                    {"role": "assistant", "content": "Blue."},
                    {"role": "user", "content": "Another?"}], {}, set()),
    ("unicode", [{"role": "user", "content": "Привет, 世界! \"Quotes\" and 'apostrophes' — ok?\n  Indented line\ttab"}],
     {}, set()),
    ("whitespace-content", [{"role": "user", "content": "  padded  \n\n"},
                            {"role": "assistant", "content": "\n answer \n"},
                            {"role": "user", "content": "x"}], {}, set()),
    ("tools", [{"role": "system", "content": "You can call tools."},
               {"role": "user", "content": "Weather in Paris?"}], {"tools": TOOLS}, {"tools"}),
    ("tool-call-round", [{"role": "user", "content": "Weather in Paris?"},
                         {"role": "assistant", "content": "", "tool_calls": [TOOL_CALL]},
                         {"role": "tool", "tool_call_id": "call12345", "name": "get_weather",
                          "content": "{\"temperature\": 22, \"unit\": \"celsius\"}"},
                         {"role": "assistant", "content": "It is 22 °C in Paris."},
                         {"role": "user", "content": "Thanks!"}], {"tools": TOOLS}, {"tools"}),
    ("thinking", [{"role": "user", "content": "What is 2+2?"},
                  {"role": "assistant", "content": "4", "reasoning_content": "Two plus two is four."},
                  {"role": "user", "content": "And 3+3?"}], {}, {"thinking"}),
    ("thinking-off", [{"role": "user", "content": "Quick: 1+1?"}], {"enable_thinking": False}, {"thinking"}),
    ("documents", [{"role": "user", "content": "Is Paris sunny?"}], {"documents": DOCUMENTS}, {"documents"}),
    ("bad-roles", [{"role": "user", "content": "a"}, {"role": "user", "content": "b"}], {}, set()),
]


def special_tokens(config):
    out = {}
    for key in ("bos_token", "eos_token", "unk_token", "pad_token"):
        v = config.get(key)
        if isinstance(v, dict):
            v = v.get("content")
        if isinstance(v, str):
            out[key] = v
    return out


def fetch_model(repo, revision):
    from huggingface_hub import hf_hub_download, list_repo_files
    files = list_repo_files(repo, revision=revision)
    config = json.load(open(hf_hub_download(repo, "tokenizer_config.json", revision=revision), encoding="utf-8"))
    if "chat_template.jinja" in files:
        source = "chat_template.jinja"
        template = open(hf_hub_download(repo, source, revision=revision), encoding="utf-8", newline="").read()
    elif "chat_template.json" in files:
        source = "chat_template.json"
        template = json.load(open(hf_hub_download(repo, source, revision=revision), encoding="utf-8"))["chat_template"]
    else:
        source = "tokenizer_config.json"
        template = config["chat_template"]
        if not isinstance(template, str):
            template = {t["name"]: t["template"] for t in template}["default"]
    licence_file = next((f for f in ("LICENSE", "LICENSE.txt", "LICENSE.md") if f in files), None)
    licence_text = None
    if licence_file:
        licence_text = open(hf_hub_download(repo, licence_file, revision=revision), encoding="utf-8").read()
    return template, source, special_tokens(config), licence_text


def render_chat(c, template, messages, kwargs, agp, tokens):
    from transformers.tokenization_utils_base import _normalize_chat_messages
    chat = _normalize_chat_messages(messages)
    extra = dict(tokens)
    extra.update({k: v for k, v in kwargs.items() if k not in ("tools", "documents")})
    seen = c._alias_reasoning_fields(c._plain_template_data(chat))
    try:
        rendered, _ = c.render_jinja_template(
            conversations=[chat], tools=kwargs.get("tools"), documents=kwargs.get("documents"),
            chat_template=template, add_generation_prompt=agp, **extra)
        result = ("expected", rendered[0])
    except jinja2.TemplateError as e:
        if type(e) is not jinja2.TemplateError:
            raise
        result = ("error", e.message)
    return seen, extra, result


def gen_chat(models, out_root, committed):
    c = chat_utils()
    total = 0
    for directory, repo, revision, licence, features in models:
        template, source, tokens, licence_text = fetch_model(repo, revision)
        d = os.path.join(out_root, directory)
        os.makedirs(d, exist_ok=True)
        if licence_text is not None:
            with open(os.path.join(d, "LICENSE"), "w", encoding="utf-8", newline="\n") as f:
                f.write(licence_text)
        with open(os.path.join(d, "template.jinja"), "w", encoding="utf-8", newline="") as f:
            f.write(template)
        lines = [f";;; Chat-template corpus for {repo}. Generated by tools/gen_corpus.py",
                 f";;; ({versions()}) through transformers' render_jinja_template. Do not edit.", "",
                 f"(:model :repo {sx_string(repo)}\n :revision {sx_string(revision)}\n"
                 f" :file {sx_string(source)}\n :license {sx_string(licence)}\n"
                 f" :committed {'t' if committed else 'nil'})", ""]
        n = 0
        for name, messages, kwargs, needs in CONVERSATIONS:
            if not needs <= features:
                continue
            for agp in (False, True):
                if name == "bad-roles" and agp:
                    continue
                try:
                    seen, extra, (kind, value) = render_chat(c, template, messages, kwargs, agp, tokens)
                except Exception as e:  # not a raise_exception: the template cannot take this chat
                    print(f"  skip {directory}/{name} agp={agp}: {type(e).__name__}: {str(e)[:80]}")
                    continue
                if name == "bad-roles" and kind != "error":
                    continue
                lines.append(
                    f"(:case {sx_string(name + ('/gen' if agp else ''))}\n"
                    f" :messages {sx(seen)}\n :tools {sx(kwargs.get('tools'))}\n"
                    f" :documents {sx(kwargs.get('documents'))}\n"
                    f" :add-generation-prompt {sx(agp)}\n :extra {sx(extra)}\n"
                    f" :{kind} {sx(value)})\n")
                n += 1
        with open(os.path.join(d, "cases.sexp"), "w", encoding="utf-8", newline="\n") as f:
            f.write("\n".join(lines))
        print(f"{directory}: {n} cases ({source}, {licence})")
        total += n
    print(f"chat corpus: {total} cases in {len(models)} templates")


def main():
    what = sys.argv[1] if len(sys.argv) > 1 else "jinja"
    if what == "jinja":
        gen_jinja()
    elif what == "chat":
        gen_chat(CHAT_MODELS, os.path.join(ROOT, "tests", "corpus", "chat"), True)
    elif what == "i18n":
        gen_i18n()
    elif what == "gated":
        gen_chat(GATED_MODELS, sys.argv[2], False)
    else:
        sys.exit(f"unknown corpus {what!r}: jinja, chat, i18n or gated DIR")


if __name__ == "__main__":
    main()
