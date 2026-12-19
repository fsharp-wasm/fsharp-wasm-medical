# AGENTS.md

How we work is written down once, in the compiler repository: **https://github.com/fsharp-wasm/fsharp-wasm/blob/develop/AGENTS.md**. Read it first; it applies here. What matters most:

- **The compiler comes first**: a fault found while building on the stack is fixed in the compiler (fsharp-wasm), never worked around here; this repository is written the natural way.
- Work on `develop`; `main` takes changes by pull request only (2026-12-19; section 5 of the central file); never rewrite pushed history.
- Author and committer **Sascha Dewald** (the git identity of the machine), with the `Co-Authored-By` trailer.
- Do not write it twice: look for what exists in a lower layer first.
- Claims are measured and dated; answers to the maintainer are in German; code, comments and commits in English.
- Nothing outward-facing (deploy, release, pull request, issue) without his go.

This repository: the planning core of a medical information and planning system (doctor, veterinarian, laboratory, science): `FSharp.Wasm.Medical`, with minutes and civil dates, intervals, opening hours, resources and a schedule that refuses a double booking and finds common free time. Tests run under .NET and as WebAssembly GC (`bash build/test.sh`).

Rules that belong to this domain:

- **No real personal data, ever**: no patient, owner, animal, staff or sample data in a file, a test, a commit, an issue or a request to an outside service. A subject is an opaque id; tests use invented ids.
- **No clinical fact, dose, reference range or compliance claim without a named source** (the guideline, the standard, the edition), and none that is not checked by a person who may say so. The library plans time; it does not advise on medicine.
