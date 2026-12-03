# template-backend-jinja

A Jinja front end for [template-protocol](https://github.com/egao1980/template-protocol) 0.2.1. It parses Jinja 3.1 source into the template IR, so any template-protocol emitter can render it. Jinja's scoping, `namespace()`, block `set`, macro calls in expressions, call blocks with parameters and recursive loops map straight onto the 0.2.0 IR. The first target is Hugging Face chat templates, rendered byte for byte as transformers' `apply_chat_template` does.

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

| System | |
|--------|--|
| `template-backend-jinja` | package `template-backend-jinja` (`stack-template-jinja`) |
| `template-backend-jinja/tests` | the sealed Rove contract (T1) |

Brief: cl-stack [`docs/capabilities/template.md`](https://github.com/egao1980/cl-stack/blob/main/docs/capabilities/template.md), milestone T1.

Status: **T1 contract** (team-solve). The syntaxes, classes, environments and registry entries are in place; the parser and the runtime functions are stubbed, and the tests fail until they are implemented. Not published yet.

Tests: `cl-repo test --system template-backend-jinja` (or `./check-feature.sh`). The expected outputs under `tests/corpus/` were made once with Jinja 3.1.6 and transformers 5.25.1 by `tools/gen_corpus.py`; the tests never run Python. Gated chat templates (Llama, Gemma) are not in the repo: render them locally with `tools/gen_corpus.py gated DIR` and set `TEMPLATE_JINJA_GATED_DIR=DIR` to test them.

MIT licence. The chat templates under `tests/corpus/chat/` keep their own licences; see [NOTICE](NOTICE).
