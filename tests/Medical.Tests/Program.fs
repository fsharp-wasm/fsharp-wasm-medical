/// The .NET run of the suites: TAP on standard output, exit code = number of failures.  (The WasmGC run is Medical.WasmTests.)
module FSharp.Wasm.Medical.Tests.Program

[<EntryPoint>]
let main _ =
    if Wasmecto.Runner.runAll (fun line -> printfn "%s" line) (TimeTests.suites @ IntervalTests.suites @ PlanningTests.suites) = 0 then 0 else 1
