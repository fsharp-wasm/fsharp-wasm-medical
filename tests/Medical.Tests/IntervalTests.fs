/// The tests of Interval: half-open spans, the normal form, and (against random lists) that what two lists share plus what one has without the other is the one list.
module FSharp.Wasm.Medical.Tests.IntervalTests

open Wasmecto
open FSharp.Wasm.Medical

let private iv (a: int64) (b: int64) : Interval = { Start = a; End = b }

/// A random list of spans inside [0, 1000): up to `n` of them, overlapping and touching ones included.
let private randomSpans (draw: int -> int) (n: int) : Interval list =
    List.init (draw (n + 1)) (fun _ -> let a = draw 1000 in Interval.make (int64 a) (int64 (a + 1 + draw 120))) |> List.choose id

let basics =
    testList "Interval.basics" [
        testCase "a span is never empty" <| fun () ->
            Expect.equal (Interval.make 5L 5L) None "no length"
            Expect.equal (Interval.make 6L 5L) None "backwards"
            Expect.equal (Interval.make 5L 6L) (Some (iv 5L 6L)) "a minute"
            Expect.equal (Interval.ofLength 10L 30L) (Some (iv 10L 40L)) "by length"
            Expect.equal (Interval.ofLength 10L 0L) None "by no length"
        testCase "half-open: the next one may start where the last one ends" <| fun () ->
            Expect.isFalse (Interval.overlaps (iv 0L 10L) (iv 10L 20L)) "touching"
            Expect.isTrue (Interval.overlaps (iv 0L 11L) (iv 10L 20L)) "a minute shared"
            Expect.isTrue (Interval.overlaps (iv 0L 100L) (iv 10L 20L)) "inside"
            Expect.isTrue (Interval.contains (iv 0L 100L) (iv 0L 100L)) "itself"
            Expect.isFalse (Interval.contains (iv 0L 100L) (iv 50L 101L)) "sticking out"
            Expect.equal (Interval.intersect (iv 0L 10L) (iv 10L 20L)) None "touching share nothing"
            Expect.equal (Interval.intersect (iv 0L 15L) (iv 10L 20L)) (Some (iv 10L 15L)) "the shared part"
        testCase "normalising sorts and merges the overlapping and the touching" <| fun () ->
            Expect.equal (Interval.normalise [ iv 30L 40L; iv 0L 10L; iv 10L 20L; iv 5L 12L; iv 50L 60L ]) [ iv 0L 20L; iv 30L 40L; iv 50L 60L ] "merged"
            Expect.equal (Interval.normalise []) [] "nothing"
            Expect.equal (Interval.normalise [ iv 0L 100L; iv 10L 20L ]) [ iv 0L 100L ] "swallowed"
        testCase "taking a span out leaves none, one or two" <| fun () ->
            Expect.equal (Interval.subtract (iv 20L 30L) (iv 0L 100L)) [ iv 0L 20L; iv 30L 100L ] "from the middle"
            Expect.equal (Interval.subtract (iv 0L 30L) (iv 0L 100L)) [ iv 30L 100L ] "from the start"
            Expect.equal (Interval.subtract (iv 70L 200L) (iv 0L 100L)) [ iv 0L 70L ] "from the end"
            Expect.equal (Interval.subtract (iv 0L 100L) (iv 10L 20L)) [] "all of it"
            Expect.equal (Interval.subtract (iv 200L 300L) (iv 0L 100L)) [ iv 0L 100L ] "nothing of it"
            Expect.equal (Interval.subtract (iv (-50L) (-10L)) (iv 0L 100L)) [ iv 0L 100L ] "a cut before it"
        testCase "two lists share what both hold" <| fun () ->
            Expect.equal (Interval.intersectAll [ iv 0L 50L; iv 60L 100L ] [ iv 20L 70L; iv 90L 120L ]) [ iv 20L 50L; iv 60L 70L; iv 90L 100L ] "three parts"
            Expect.equal (Interval.intersectAll [ iv 0L 10L ] [ iv 10L 20L ]) [] "touching"
            Expect.equal (Interval.intersectAll [] [ iv 0L 10L ]) [] "nothing"
    ]

let laws =
    testList "Interval.laws" [
        testCase "against random lists: what is shared plus what one has alone is what that one has" <| fun () ->
            let draw = Gen.create 20241207L
            let bad =
                [ for i in 1 .. 300 do
                    let a = Interval.normalise (randomSpans draw 12)
                    let b = Interval.normalise (randomSpans draw 12)
                    let shared = Interval.intersectAll a b
                    let alone = Interval.subtractAll b a
                    if Interval.total shared + Interval.total alone <> Interval.total a then yield (i, "sum")
                    if Interval.intersectAll a b <> Interval.intersectAll b a then yield (i, "symmetry")
                    if Interval.normalise shared <> shared then yield (i, "shared is normal")
                    if Interval.normalise alone <> alone then yield (i, "alone is normal")
                    if not (Interval.intersectAll alone b |> List.isEmpty) then yield (i, "alone does not touch b") ]
            Expect.equal bad [] "every law holds for every draw"
    ]

let suites : Test list = [ basics; laws ]
