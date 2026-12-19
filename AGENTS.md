# AGENTS.md

How we work is written down once, in the compiler repository: **https://github.com/fsharp-wasm/fsharp-wasm/blob/develop/AGENTS.md**. Read it first; it applies here. What matters most:

- **The compiler comes first**: a fault found while building on the stack is fixed in the compiler (fsharp-wasm), never worked around here; this repository is written the natural way.
- Work on `develop`; `main` takes changes by pull request only (2026-12-19; section 5 of the central file); never rewrite pushed history.
- Author and committer **Sascha Dewald** (the git identity of the machine), with the `Co-Authored-By` trailer.
- Do not write it twice: look for what exists in a lower layer first.
- Claims are measured and dated; answers to the maintainer are in German; code, comments and commits in English.
- Nothing outward-facing (deploy, release, pull request, issue) without his go.

This repository: the SaaS boilerplate of the stack and a runnable demo of it: sign-in, the workspace in the shell of `FSharp.Gui`, a data view, settings and plans. What is the product's own is here (the identity, the plans and their limits, the customers, the settings); the widgets are `FSharp.Gui`, the sums are `FSharp.Wasm.Frame`, and nothing of a server is in it: the identity and the data come in through functions that the host gives, and the demo gives it made-up ones.
