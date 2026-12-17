/// A small deterministic generator for the property tests: the same sequence under .NET and as WebAssembly GC, so that a failure found in one is the failure in the other.
module FSharp.Wasm.Medical.Tests.Gen

/// A function that draws the next number in [0, bound) at each call.
let create (seed: int64) : int -> int =
    let state = ref seed
    fun bound ->
        state.Value <- state.Value * 6364136223846793005L + 1442695040888963407L
        int ((state.Value >>> 33) &&& 0x7FFFFFFFL) % bound
