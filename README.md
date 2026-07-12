# lisp-agent

A minimal **homoiconic coding agent** for a local [llama-server](https://github.com/ggml-org/llama.cpp), in a single file of Guile Scheme with zero dependencies.

The model does not emit JSON tool calls — it emits **s-expressions**. Each assistant reply is one form like `(sh "ls")`, which the agent `read`s and evaluates against a live tool registry. The LLM's output *is* the program: program as data, end to end.

```
── turn 1
(new-tool (count-lines path) "Count lines in a file."
  (call-with-input-file path (lambda (port) ...)))
→ tool count-lines installed and persisted to scaffold.scm
── turn 2
(count-lines "greeting.txt")
→ 1
```

## Homoiconic features

- **S-expression tool protocol** — no JSON tool-call plumbing, no jinja chat-template dependency; works with any model llama-server can run.
- **Self-scaffolding** — `(new-tool (name args…) "doc" body…)` defines a new Scheme tool at runtime. The defining s-expr is persisted to `scaffold.scm` as a journal and reloaded on startup, so the agent's capabilities grow per environment. Models genuinely use this — including reading back a Scheme error and rewriting their own tool.
- **Self-inspection** — `(eval-scm expr)` evaluates inside the agent's own running process: `(eval-scm (map car *tools*))`.
- **Environment adaptation** — the system prompt is regenerated each session from the live tool registry plus a startup probe (OS, cwd, available CLIs, scaffolded tools).

## Built-in tools

`sh` · `read-file` · `write-file` · `edit-file` (atomic writes) · `eval-scm` · `new-tool` · `done`

Tool errors are fed back to the model as `RESULT: ERROR …` so it can self-correct; nothing is silently swallowed.

## Usage

```sh
./agent.scm "fix the failing test in foo.py"   # one-shot task
./agent.scm                                     # interactive CLI
./agent.scm --selftest                          # offline test suite (31 tests)
```

Interactive mode keeps one persistent conversation across tasks, streams tokens as they generate (model reasoning rendered dim), has readline history, and supports `/help` `/tools` `/env` `/scaffold` `/new` `/quit`. Ctrl-C aborts the running task, not the session.

## Requirements & config

- Guile 3.0+ (uses only bundled modules; readline optional)
- A running llama-server with an OpenAI-compatible `/v1/chat/completions`

| env var | default |
|---|---|
| `LLAMA_URL` | `http://127.0.0.1:8080` |
| `AGENT_SCAFFOLD` | `scaffold.scm` |
| `AGENT_MAX_TURNS` | `30` |

## Security

`sh`, `eval-scm`, and `new-tool` give the local model arbitrary code execution on your machine — that is the point of the exercise. Run it only in directories (or sandboxes) you'd let the model touch.
