/// The tests of Time: civil dates against dates known from a calendar, the round trip over eight thousand years, the leap rule, minutes before the epoch, the text form and what it refuses.
module FSharp.Wasm.Medical.Tests.TimeTests

open Wasmecto
open FSharp.Wasm.Medical

let private weekdayOf y m d = Time.weekday (Time.daysFromCivil y m d)

let civil =
    testList "Time.civil" [
        testCase "the epoch is day 0 and a Thursday" <| fun () ->
            Expect.equal (Time.daysFromCivil 1970 1 1) 0L "day 0"
            Expect.equal (Time.civilFromDays 0L) (1970, 1, 1) "and back"
            Expect.equal (Time.weekday 0L) 4 "ISO Thursday"
        testCase "known dates have their weekday" <| fun () ->
            Expect.equal (weekdayOf 2000 1 1) 6 "2000-01-01 was a Saturday"
            Expect.equal (weekdayOf 2024 2 29) 4 "2024-02-29 was a Thursday"
            Expect.equal (weekdayOf 1900 3 1) 4 "1900-03-01 was a Thursday"
            Expect.equal (weekdayOf 2024 3 4) 1 "2024-03-04 was a Monday"
            Expect.equal (weekdayOf 2024 3 3) 7 "2024-03-03 was a Sunday"
        testCase "the leap rule: every fourth year, not every hundredth, but every four hundredth" <| fun () ->
            let februaryDays y = Time.daysFromCivil y 3 1 - Time.daysFromCivil y 2 1
            Expect.equal (februaryDays 2024) 29L "2024"
            Expect.equal (februaryDays 2023) 28L "2023"
            Expect.equal (februaryDays 1900) 28L "1900"
            Expect.equal (februaryDays 2000) 29L "2000"
            Expect.equal (februaryDays 2100) 28L "2100"
        testCase "a day number and its date are each other's inverse, before and after the epoch" <| fun () ->
            let bad =
                List.init 40000 (fun i -> int64 (i * 73 - 1460000))   // about 8000 years either side of 1970
                |> List.filter (fun z -> let (y, m, d) = Time.civilFromDays z in Time.daysFromCivil y m d <> z)
            Expect.equal bad [] "no day fails the round trip"
        testCase "a month has its days and the next day starts the next month" <| fun () ->
            Expect.equal (Time.civilFromDays (Time.daysFromCivil 2024 2 29 + 1L)) (2024, 3, 1) "after Feb 29"
            Expect.equal (Time.civilFromDays (Time.daysFromCivil 2023 12 31 + 1L)) (2024, 1, 1) "after New Year's Eve"
            Expect.equal (Time.civilFromDays (Time.daysFromCivil 1970 1 1 - 1L)) (1969, 12, 31) "before the epoch"
    ]

let instants =
    testList "Time.instants" [
        testCase "a minute before the epoch is the last minute of the day before" <| fun () ->
            Expect.equal (Time.instant 1969 12 31 23 59) (-1L) "-1"
            Expect.equal (Time.dayAndMinute (-1L)) (-1L, 1439) "day -1, minute 1439"
            Expect.equal (Time.floorDiv (-1L) 1440L) (-1L) "rounded down"
            Expect.equal (Time.floorMod (-1L) 1440L) 1439L "never negative"
            Expect.equal (Time.ceilDiv 1L 15L) 1L "up"
            Expect.equal (Time.ceilDiv (-1L) 15L) 0L "up over zero"
            Expect.equal (Time.ceilDiv 30L 15L) 2L "exact"
        testCase "the text form" <| fun () ->
            Expect.equal (Time.iso (Time.instant 2024 2 29 9 30)) "2024-02-29T09:30Z" "a leap day"
            Expect.equal (Time.iso (-1L)) "1969-12-31T23:59Z" "before the epoch"
            Expect.equal (Time.iso (Time.instant 99 1 2 3 4)) "0099-01-02T03:04Z" "a year padded to four digits"
        testCase "the text form is read back" <| fun () ->
            let t = Time.instant 2024 2 29 9 30
            Expect.equal (Time.tryParse "2024-02-29T09:30Z") (Some t) "read"
            Expect.equal (Time.tryParse (Time.iso (-1L))) (Some (-1L)) "before the epoch"
            let bad = [ 0L; 1L; 77777L; -123456L; 40000000L ] |> List.filter (fun t -> Time.tryParse (Time.iso t) <> Some t)
            Expect.equal bad [] "iso and tryParse are inverse"
        testCase "what is not a time is refused" <| fun () ->
            for s in [ ""; "2024-02-29"; "2023-02-29T09:30Z"; "2024-13-01T00:00Z"; "2024-00-10T00:00Z"; "2024-02-29T24:00Z"; "2024-02-29T09:60Z"; "2024-02-29T09:30"; "2024-02-29 09:30Z"; "20x4-02-29T09:30Z" ] do
                Expect.equal (Time.tryParse s) None ("refused: " + s)
    ]

let suites : Test list = [ civil; instants ]
