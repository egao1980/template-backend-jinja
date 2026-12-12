# template-backend-jinja

A Jinja front end for [template-protocol](https://github.com/egao1980/template-protocol) 0.8.0. It parses Jinja 3.1 source into the template IR, so any template-protocol emitter can render it. Jinja's scoping, `namespace()`, block `set`, macro calls in expressions, call blocks with parameters and recursive loops map straight onto the 0.2.0 IR. The first target is Hugging Face chat templates, rendered byte for byte as transformers' `apply_chat_template` does.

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

Since 0.6.0 (template-protocol 0.7.0) names resolve as in Jinja. A call of a name that is neither local nor a known global (`{{ m() }}`) looks up the variable first, then the environment's global, so an included template reaches the includer's macros; an unknown name is `template-undefined-error` naming it. A local of the same name (a loop target, a parameter, a later `set`) shadows a macro passed to an include. An `include` or `import … with context` inside a `for` never sees that loop's `loop`. Since 0.7.1 (template-protocol 0.8.0 `:hide-scope :inner`) it still sees a top-level `{% set loop %}` and a `{% with loop = … %}` around the `for`, as in Jinja (#22). One case left: an `import … with context` in a `for` inside such a `with` reads the data's `loop` (template-protocol#39). `{% with %}` is supported; a `set` or `for` target named `loop` inside a `for` is a syntax error, as in Jinja. The corpus has no gaps left.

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

## Limits

Chat templates come from model files and users, so both environments are untrusted and get default limits (`*default-limits*`). Crossing one signals `template-limit-exceeded` (CONTINUE lifts that limit for the rest of the render):

| Limit | Default | What it counts |
|-------|---------|----------------|
| `:loop-iterations` | 100000 | loop iterations in one render |
| `:recursion` | 64 | depth of macro calls, call blocks and recursive loops |
| `:output-size` | 16000000 | characters written |
| `:value-size` | 16000000 | characters or elements of one string or list built by `*`, `+`, `~`, `join`, `str.join`, `indent`, `replace`, `sum`, `tojson(indent=)`; checked before building it |
| `:integer-digits` | 4300 | digits of an integer built by `*` or `**` (Python's `int_max_str_digits`) |
| `:include-depth` | 64 | nesting of `include` and `extends` (a template including itself stops here) |

The committed chat templates and the Jinja corpus use at most 25 loop iterations, recursion depth 4, 2249 output characters, a 1556-character value and 4-digit integers. The defaults are sized for real conversations: a template walking 10000 messages several times, a 1M-token prompt (about 4 characters a token) four times over. `range()` keeps Jinja's sandbox rule: more than 100000 items is a `template-render-error` ("Range too big").

Override per environment (`(make-hf-chat-environment :limits '(:output-size 4000000))`, key by key) or per render (`render-chat-template … :limits …`, or template-protocol's `render-template … :limits …`). A `nil` limit (no limit) is accepted only with `:profile :trusted`; a trusted environment gets no defaults.

| System | |
|--------|--|
| `template-backend-jinja` | package `template-backend-jinja` (`stack-template-jinja`) |
| `template-backend-jinja/tests` | the sealed Rove contract (T1) |

Brief: cl-stack [`docs/capabilities/template.md`](https://github.com/egao1980/cl-stack/blob/main/docs/capabilities/template.md), milestone T1.

Status: 0.7.0, published on GHCR. 0.7.0 adds the text map and `text-segments`: source positions inside merged text (#19). 0.6.0 moved to template-protocol 0.7.0: Jinja name lookup for calls, `loop` hidden from includes and imports inside a `for`, macros shadowed by locals in an include, `super()` without a parent from the core (#17). 0.5.0 moved to template-protocol 0.6.0: Jinja's block scoping, `self.name()`, `include … without context` and include block isolation (#13, #15). 0.4.0 added imports, macro values and a computed `extends` (#11); 0.3.0 added template inheritance and include (#9).

Tests: `cl-repo test --system template-backend-jinja` (or `./check-feature.sh`). The expected outputs under `tests/corpus/` were made once with Jinja 3.1.6 and transformers 5.25.1 by `tools/gen_corpus.py`; the tests never run Python. Gated chat templates (Llama, Gemma) are not in the repo: render them locally with `tools/gen_corpus.py gated DIR` and set `TEMPLATE_JINJA_GATED_DIR=DIR` to test them.

MIT licence. The chat templates under `tests/corpus/chat/` keep their own licences; see [NOTICE](NOTICE).
