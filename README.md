# fsharp-wasm-medical

The planning core of a medical information and planning system (doctor, veterinarian, laboratory, science), in F# for .NET and WebAssembly GC.

`FSharp.Wasm.Medical` holds what any such system plans with, and nothing of medicine itself:

- `Time`: instants and civil dates in whole minutes (the calendar arithmetic follows Howard Hinnant's public-domain algorithms),
- `Interval`: half-open intervals of minutes (overlap, intersection, difference),
- `Planning`: the opening hours of a person, a room or a device; appointments; a `Schedule` that books, cancels and reschedules, refuses a double booking and says **every** reason why (outside the hours, occupied), and finds the common free time of several resources as slots on the grid of the clock.

It holds no personal data: the subject of an appointment is an opaque id. See `AGENTS.md` for the rules of this domain.

```bash
bash build/test.sh dotnet     # the suites under .NET (no submodules: the libraries are NuGet packages, one version in Directory.Build.targets)
bash build/test.sh wasm       # the same suites compiled to WebAssembly GC (the compiler is the tool of .config/dotnet-tools.json; needs wasm-tools, node and FSHARP_WASM_DIR, a checkout of fsharp-wasm for tests/Wasm/run.mjs)
```

Licensed under Apache-2.0.
