namespace FSharp.Wasm.Medical

/// A half-open span of time [Start, End) in minutes (see `Time`): what is booked, what is open, what is free.  Half-open, so that one appointment may start where the last one ends.
/// A span is never empty; build it with `Interval.make`.
type Interval = { Start: int64; End: int64 }

module Interval =
    let make (start: int64) (finish: int64) : Interval option =
        if finish > start then Some { Start = start; End = finish } else None

    let ofLength (start: int64) (length: int64) : Interval option = make start (start + length)

    let length (i: Interval) : int64 = i.End - i.Start

    let overlaps (a: Interval) (b: Interval) : bool = a.Start < b.End && b.Start < a.End

    let contains (outer: Interval) (inner: Interval) : bool = outer.Start <= inner.Start && inner.End <= outer.End

    let intersect (a: Interval) (b: Interval) : Interval option = make (max a.Start b.Start) (min a.End b.End)

    /// Sorted, with the overlapping and the touching spans merged: the one form in which sets of times are compared, intersected and subtracted.
    let normalise (spans: Interval list) : Interval list =
        spans
        |> List.sortBy (fun i -> i.Start)
        |> List.fold (fun acc i ->
            match acc with
            | last :: rest when i.Start <= last.End -> { last with End = max last.End i.End } :: rest
            | _ -> i :: acc) []
        |> List.rev

    /// What is left of a span when `cut` is taken out: none, one or two spans.
    let subtract (cut: Interval) (i: Interval) : Interval list =
        [ make i.Start (min i.End cut.Start); make (max i.Start cut.End) i.End ] |> List.choose id

    /// What is left of normalised `spans` when all of `cuts` are taken out; the result is normalised.
    let subtractAll (cuts: Interval list) (spans: Interval list) : Interval list =
        cuts |> List.fold (fun rest cut -> rest |> List.collect (subtract cut)) spans

    /// The time that both normalised lists hold, in one pass; the result is normalised.
    let intersectAll (a: Interval list) (b: Interval list) : Interval list =
        let rec go acc (a: Interval list) (b: Interval list) =
            match a, b with
            | x :: xs, y :: ys ->
                let acc = match intersect x y with Some i -> i :: acc | None -> acc
                if x.End < y.End then go acc xs b else go acc a ys
            | _ -> List.rev acc
        go [] a b

    /// The minutes that a list of spans holds.
    let total (spans: Interval list) : int64 = spans |> List.sumBy length
