# template-backend-jinja

A Jinja front end for [template-protocol](https://github.com/egao1980/template-protocol) 0.13.0. It parses Jinja 3.1 source into the template IR, so any template-protocol emitter can render it. Jinja's scoping, `namespace()`, block `set`, macro calls in expressions, call blocks with parameters and recursive loops map straight onto the 0.2.0 IR. The first target is Hugging Face chat templates, rendered byte for byte as transformers' `apply_chat_template` does.

Loading the system registers two syntaxes:

| Syntax | What it is |
|--------|-----------|
| `:jinja` | Jinja 3.1 with its defaults, sandboxed: its own `tojson` (HTML-safe, sorted keys), `namespace`, `dict`, `range` |
| `:hf-chat` | Jinja as transformers renders chat templates: `trim_blocks` and `lstrip_blocks` on, loop controls, the `{% generation %}` tag, transformers' `tojson` (`json.dumps`), `raise_exception`, `strftime_now`, `dict` and `namespace` |

It also registers the filters, tests, and string and dict methods that chat templates use, all allowed by the `:untrusted` profile. Names are Jinja's own in both syntaxes: `make-jinja-environment` and `make-hf-chat-environment` register each runtime's `tojson`, `namespace` and the rest in the environment's own registry, which template-protocol reads before the global one. As in Jinja's sandbox, a namespace attribute whose name starts with `_` reads as undefined. Both environments use Jinja's default `Undefined` (template-protocol's `:shallow` mode): a missing name renders empty, an attribute of it is an error. `tojson` goes through json-protocol 0.3.0 (`encode :style :python`).

```lisp
(template-backend-jinja:render-chat-template
 "{% for m in messages %}<|{{ m.role }}|>{{ m.content }}{% endfor %}"
 (vector (let ((m (make-hash-table :test 'equal)))
           (setf (gethash "role" m) "user" (gethash "content" m) "Hi")
           m))
 :add-generation-prompt t)
;; => "<|user|>Hi"
```

## Inheritance and include

`extends`, `block` (`scoped` or not), `super()`, `self.name()` and `include` (`ignore missing`, a list of names, `with context` / `without context`) lower onto template-protocol's `:include` and `:block`. Templates come from the environment's `:loader`:

```lisp
(let ((env (template-backend-jinja:make-jinja-environment
            :loader (template-protocol:make-string-loader
                     '(("base.html" . "<title>{% block title %}Site{% endblock %}</title>"))))))
  (template-protocol:render-template
   (template-protocol:compile-template
    "{% extends 'base.html' %}{% block title %}{{ super() }} - Home{% endblock %}" :env env)
   nil))
;; => "<title>Site - Home</title>"
```

`extends` takes any expression: a variable, or a list (the first name the loader has). A missing template signals `template-not-found` (USE-VALUE a source, CONTINUE renders nothing). Since 0.5.0 (template-protocol 0.6.0) blocks follow Jinja 3.1: a plain `block` sees only top-level names, `block scoped` sees the loop around it, `self.name()` renders the active definition (also of a block only an ancestor defines), an included template's blocks are its own, `include … without context` sees only globals, and `include` with context sees the includer's macros. `super()` with no parent block signals `template-undefined-error` naming the block, as Jinja (since 0.6.0 template-protocol 0.7.0 signals it itself).

Since 0.6.0 (template-protocol 0.7.0) names resolve as in Jinja. A call of a name that is neither local nor a known global (`{{ m() }}`) looks up the variable first, then the environment's global, so an included template reaches the includer's macros; an unknown name is `template-undefined-error` naming it. A local of the same name (a loop target, a parameter, a later `set`) shadows a macro passed to an include. An `include` or `import … with context` inside a `for` never sees that loop's `loop`. Since 0.7.1 (template-protocol 0.8.0 `:hide-scope :inner`) it still sees a top-level `{% set loop %}` and a `{% with loop = … %}` around the `for`, as in Jinja (#22). Since 0.8.1 (template-protocol 0.9.0 `:hide-scope :loop`) the same holds for `import … with context` and a macro parameter named `loop` (template-protocol#39). `{% with %}` is supported; a `set` or `for` target named `loop` inside a `for` is a syntax error, as in Jinja. The corpus has no gaps left.

## Imports and macro values

`import`, `from … import a as b, c`, `with context` / `without context`, `{% call ns.m() %}` and macros passed around as values lower onto template-protocol 0.5.0's `:import` and `:macro`:

```lisp
(let ((env (template-backend-jinja:make-jinja-environment
            :loader (template-protocol:make-string-loader
                     '(("forms" . "{% macro input(n) %}<input name={{ n }}>{% endmacro %}"))))))
  (template-protocol:render-template
   (template-protocol:compile-template
    "{% import 'forms' as f %}{% from 'forms' import input as i %}{{ f.input('a') }}{{ i('b') }}" :env env)
   nil))
;; => "<input name=a><input name=b>"
```

A module sees no render data unless imported `with context`. Names starting with `_` are not exported (and `from` refuses them, as Jinja does). A missing module is `template-not-found` (USE-VALUE a source, CONTINUE: the module is undefined). Calling an undefined name or export signals `template-undefined-error` naming it, as Jinja.

## Text positions

Jinja's lexer merges adjacent literal text (around comments, `{% raw %}` and whitespace control) into one `(:text S (:at LINE COLUMN))` op, so the op's one position covers only its first source run. Since 0.7.0 `parse-template` on a Jinja syntax returns a second value, the text map, and `text-segments` reads where each run of a text op came from (#19). The IR and the rendered output are unchanged.

```lisp
(multiple-value-bind (ir map) (template-protocol:parse-template :jinja (format nil "ab{# c~%d #}ef"))
  (template-backend-jinja:text-segments map (third ir)))
;; => ((0 1 1) (2 2 5))   ; "ab" from 1:1, "ef" from 2:5
```

Each entry is `(OFFSET LINE COLUMN)`: the character at OFFSET of S is at that line and column, the ones after it follow on until the next entry. An op the map does not hold gives `((0 LINE COLUMN))` from its own `(:at …)`.

## i18n (jinja2.ext.i18n)

Since 0.8.0 (#21): `jinja2.ext.i18n` with newstyle gettext, on [i18n-protocol](https://github.com/egao1980/i18n-protocol) 0.2.0 catalogs. Off by default; `make-hf-chat-environment` never has it.

```lisp
(let ((env (template-backend-jinja:make-jinja-environment
            :i18n t
            :catalog (i18n-protocol:make-memory-catalog
                      :locale "de" :messages '(("Hello %(name)s!" "Hallo %(name)s!"))))))
  (template-protocol:render-template
   (template-protocol:compile-template "{% trans %}Hello {{ name }}!{% endtrans %}" :env env)
   (template-protocol:template-dict '("name" "Ada"))))
;; => "Hallo Ada!"
```

- **Opt-in.** `:i18n t` makes the default syntax a `jinja-syntax` with `:i18n t` (reader `jinja-syntax-i18n`); a `:syntax` you pass is kept. Since 0.9.0 a `:catalog` alone turns i18n on too; `:catalog` with `:i18n nil` is an error (#26). Without it `{% trans %}` is an unknown tag and `_()` / `gettext()` are unknown names.
- **Tags.** `{% trans ["context"] [trimmed|notrimmed] [name[=expr], …] %}…[{% pluralize [name] %}…]{% endtrans %}`, Jinja's rules: only `{{ name }}` in the body, `%` doubles to `%%` in the msgid, the first variable (or the one `pluralize` names) is the count, a count expression is evaluated once, `trimmed` collapses whitespace. Syntax errors on Jinja's line.
- **Globals.** `_` / `gettext(s, **vars)`, `ngettext(s, p, n, **vars)` (`num` defaults to n), `pgettext(c, s, **vars)` (`context` defaults to c), `npgettext(c, s, p, n, **vars)`, all safe under `:untrusted`. Since 0.9.0 (template-protocol 0.10.0 `:rest-keywords`) they get `**vars` as keyword arguments, and a template variable named `_`, `gettext`, … (render data, `set`, `import`, an includer's variables) wins over the global, `{% trans %}` included, as in Jinja (#26). The translation is always `%`-formatted with the variables (`%(name)s`, `%(name)r`, `%(num)d`, `%%`); other conversions and missing keys are `template-render-error`s, as Python's TypeError / KeyError.
- **Catalog.** The environment's `:catalog`, else `i18n-protocol:*message-catalog*` at render time, so one compiled template renders in several locales (`with-catalog`). A missing entry renders the msgid (plural: the singular when n = 1). No catalog at all: `i18n-catalog-error`, reported as a `template-render-error` with it as the cause (USE-VALUE / CONTINUE).
- **Escaping.** The result is built in a capture emitter of the environment's emitter: translation text as template text, each variable as a value. The text emitter gives a plain string; an escaping emitter escapes the variables only, and its safe value is not escaped again.

Since the variables are user data, the parser passes them to the globals as one leading dict, `(:global "gettext" (:dict ("name" (:var "name"))) "Hello %(name)s!")`; a trans tag lowers to `(:value …)` of that call. No IR node, no template-protocol change.

## Limits

Chat templates come from model files and users, so both environments are untrusted and get default limits (`*default-limits*`). Crossing one signals `template-limit-exceeded` (CONTINUE lifts that limit for the rest of the render):

| Limit | Default | What it counts |
|-------|---------|----------------|
| `:loop-iterations` | 100000 | loop iterations in one render |
| `:recursion` | 64 | depth of macro calls, call blocks and recursive loops |
| `:output-size` | 16000000 | characters written |
| `:value-size` | 16000000 | characters or elements of one string or list built by `*`, `+`, `~`, `join`, `str.join`, `indent`, `replace`, `sum`, `tojson` (its whole text, with `indent=` and `separators=`), `format` / `%` (width and precision); checked before building it |
| `:total-value-size` | 64000000 | the sum of every `:value-size` count of one render (0.11.0, template-protocol 0.12.0): many values each under `:value-size`, such as `map('indent', …)` over a long list |
| `:integer-digits` | 4300 | digits of an integer built by `*` or `**` (Python's `int_max_str_digits`); `int()` of a longer digit string is Python's ValueError, so the `int` filter falls back to `float()` as Jinja does |
| `:include-depth` | 64 | nesting of `include` and `extends` (a template including itself stops here) |

The committed chat templates and the Jinja corpus use at most 25 loop iterations, recursion depth 4, 2249 output characters, a 1556-character value and 4-digit integers. The defaults are sized for real conversations: a template walking 10000 messages several times, a 1M-token prompt (about 4 characters a token) four times over. `range()` keeps Jinja's sandbox rule: more than 100000 items is a `template-render-error` ("Range too big").

Some bounds hold in every profile, as in Python (0.10.0, #29, #30, #32, #34): float literals and `float()` / `int()` of a string with a huge exponent are `inf` / `0.0` at once; an integer literal of more than 4300 digits is a syntax error; `round()` keeps Python's precision bounds; `unique` hashes its keys; a value that holds itself prints as `{...}` (`<Namespace {'x': <Namespace {...}>}>`), and one nested deeper than 1000 levels is a render error (Python's RecursionError) when printed or encoded; source nested deeper than template-protocol's `*template-nesting-limit*` (256) is a syntax error from the parser. `map('name')`, `select('name')` and the other by-name filters ask the profile as `x | name` does (template-protocol 0.11.0 `find-permitted-template-entry`, #28).

Override per environment (`(make-hf-chat-environment :limits '(:output-size 4000000))`, key by key) or per render (`render-chat-template … :limits …`, or template-protocol's `render-template … :limits …`). A `nil` limit (no limit) is accepted only with `:profile :trusted`; a trusted environment gets no defaults.

| System | |
|--------|--|
| `template-backend-jinja` | package `template-backend-jinja` (`stack-template-jinja`) |
| `template-backend-jinja/tests` | the sealed Rove contract (T1) |

Brief: cl-stack [`docs/capabilities/template.md`](https://github.com/egao1980/cl-stack/blob/main/docs/capabilities/template.md), milestone T1.

Status: 0.12.0. 0.12.0 moves to template-protocol 0.13.0, whose operator generics take the template's syntax first: the Jinja syntax (and its presets) owns Python's operator rules on plain data (#35). Bools are ints next to a number or a bool (`{{ true + 1 }}` → `2`, `{{ 1 == true }}` → `True`, `{{ true * 'ab' }}` → `ab`, `{{ -true }}` → `-1`); `str % x` formats any value: a tuple's items, a mapping's `%(key)s`, any other value as the one argument (`{{ '%d items' % 3 }}`). Other front ends keep the core rules. Parity: corpus rows `bools-as-ints` … `percent-mapping` from Jinja 3.1.6. 0.11.0 moves to template-protocol 0.12.0: a render's values together are bounded by `:total-value-size` (64M by default; `map` over many values each under `:value-size`, #31); a keyword key of the data iterates as its name, so `{% for k in d %}{{ k == 'name' }}` is true (template-protocol#49); `length`, `count`, `first`, `last`, `list`, `join`, `for` and the other iterating filters ask template-protocol's `template-length` / `template-items` for a value outside Python's data model (an emitter's own value), so a backend value needs those methods only (#37); new filter `center` (#37). 0.10.0 moves to template-protocol 0.11.0 and fixes the 2026-12-17 review (cl-stack#892): by-name filters and tests ask the profile (#28); bounded float exponents (#29), `round`, `int` and `unique` (#30), `tojson` and `format` sizes (#31), self-holding and deep values (#32), parser nesting (#34); entries are registered `:rest-keywords t`, so a keyword in the data is a value, not a keyword argument (#33); the `format` filter and `str % tuple` (#35). Left for template-protocol: keyword keys in a `for` (template-protocol#49), bools as ints and `str %` of other values (template-protocol#50), a per-render allocation budget (template-protocol#51). 0.9.0 moves to template-protocol 0.10.0: i18n calls and trans tags take `**vars` through `:rest-keywords`, a template variable shadows the i18n globals, `:catalog` turns i18n on (#26). 0.8.1 moves to template-protocol 0.9.0: any binding of `loop` but the `for`'s own reaches an include or import with context (template-protocol#39). 0.8.0 adds jinja2.ext.i18n on i18n-protocol (#21) and `list.count` / `tuple.count`. 0.7.0 adds the text map and `text-segments`: source positions inside merged text (#19). 0.6.0 moved to template-protocol 0.7.0: Jinja name lookup for calls, `loop` hidden from includes and imports inside a `for`, macros shadowed by locals in an include, `super()` without a parent from the core (#17). 0.5.0 moved to template-protocol 0.6.0: Jinja's block scoping, `self.name()`, `include … without context` and include block isolation (#13, #15). 0.4.0 added imports, macro values and a computed `extends` (#11); 0.3.0 added template inheritance and include (#9).

Tests: `cl-repo test --system template-backend-jinja` (or `./check-feature.sh`). The expected outputs under `tests/corpus/` were made once with Jinja 3.1.6 and transformers 5.25.1 by `tools/gen_corpus.py`; the tests never run Python. Gated chat templates (Llama, Gemma) are not in the repo: render them locally with `tools/gen_corpus.py gated DIR` and set `TEMPLATE_JINJA_GATED_DIR=DIR` to test them.

MIT licence. The chat templates under `tests/corpus/chat/` keep their own licences; see [NOTICE](NOTICE).
