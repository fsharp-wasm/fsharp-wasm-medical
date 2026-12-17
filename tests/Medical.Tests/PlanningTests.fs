/// The tests of the planning core: opening hours (a weekend, a holiday, a break, a zone), the refusal of a booking with every reason, cancelling and moving, free time and slots; and against random
/// schedules: no two appointments share a resource, every slot found can be booked, and every start on the grid that can be booked is found.  Everything here is made up.
module FSharp.Wasm.Medical.Tests.PlanningTests

open Wasmecto
open FSharp.Wasm.Medical

let private iv (a: int64) (b: int64) : Interval = { Start = a; End = b }

/// A local time of a practice at `offset` minutes east of UTC, as an instant.
let private atIn (offset: int) y m d hh mm : int64 = Time.instant y m d hh mm - int64 offset
let private offset = 60   // the practice of these tests is at UTC+1
let private at = atIn offset
let private day y m d = iv (at y m d 0 0) (at y m d 24 0)
let private localDay y m d : int64 = Time.daysFromCivil y m d

let private hours = Hours.weekdays offset (9 * 60) (17 * 60)
let private person (id: string) : Resource = { Id = id; Name = id + " (made up)"; Kind = Person; Hours = hours }
let private room (id: string) : Resource = { Id = id; Name = id + " (made up)"; Kind = Room; Hours = hours }
let private practice : Schedule = Schedule.empty |> Schedule.withResource (person "dr") |> Schedule.withResource (room "room") |> Schedule.withResource { room "scan" with Kind = Device }

let private appt (id: string) (subject: string) (resources: string list) (span: Interval) : Appointment = { Id = id; Subject = subject; Resources = resources; Span = span; What = "visit" }
let private slot (y, m, d) (hh, mm) (minutes: int) : Interval = iv (at y m d hh mm) (at y m d hh mm + int64 minutes)
let private monday = (2024, 3, 4)

let private bookOk (a: Appointment) (s: Schedule) : Schedule = Expect.wantOk (Schedule.book a s) ("booked: " + a.Id)
let private refused (a: Appointment) (s: Schedule) : Conflict list =
    match Schedule.book a s with
    | Error cs -> cs
    | Ok _ -> [ UnknownAppointment "was booked" ]

let openingHours =
    testList "Planning.Hours" [
        testCase "a weekday is open in local time, a weekend is not" <| fun () ->
            Expect.equal (Hours.within hours (day 2024 3 4)) [ slot monday (9, 0) 480 ] "Monday 9-17 local"
            Expect.equal (Hours.within hours (iv (at 2024 3 2 0 0) (at 2024 3 4 0 0))) [] "Saturday and Sunday"
            Expect.equal (List.length (Hours.within hours (iv (at 2024 3 4 0 0) (at 2024 3 9 0 0)))) 5 "five days Monday to Friday"
        testCase "a window cuts the opening hours" <| fun () ->
            Expect.equal (Hours.within hours (iv (at 2024 3 4 12 0) (at 2024 3 4 13 0))) [ slot monday (12, 0) 60 ] "inside"
            Expect.equal (Hours.within hours (iv (at 2024 3 4 16 30) (at 2024 3 4 20 0))) [ slot monday (16, 30) 30 ] "over the closing"
            Expect.equal (Hours.within hours (iv (at 2024 3 4 17 0) (at 2024 3 4 20 0))) [] "after it"
        testCase "a holiday is closed, a break splits the day, two entries that meet are one stretch" <| fun () ->
            let holiday = hours |> Hours.closedOn (localDay 2024 3 4)
            Expect.equal (Hours.within holiday (day 2024 3 4)) [] "closed Monday"
            Expect.equal (List.length (Hours.within holiday (iv (at 2024 3 4 0 0) (at 2024 3 9 0 0)))) 4 "four days left"
            let broken = { hours with Weekly = [ (1, 9 * 60, 12 * 60); (1, 13 * 60, 17 * 60) ] }
            Expect.equal (Hours.within broken (day 2024 3 4)) [ slot monday (9, 0) 180; slot monday (13, 0) 240 ] "a lunch break"
            let met = { hours with Weekly = [ (1, 9 * 60, 12 * 60); (1, 12 * 60, 17 * 60) ] }
            Expect.equal (Hours.within met (day 2024 3 4)) [ slot monday (9, 0) 480 ] "one stretch"
        testCase "the local day decides, not the UTC day: 00:30 local in a zone ahead of UTC is still the day before in UTC" <| fun () ->
            let ahead = { hours with Offset = 8 * 60; Weekly = [ (1, 0, 60) ] }   // Monday 00:00-01:00 at UTC+8
            let opening = Hours.within ahead (iv (Time.instant 2024 3 3 0 0) (Time.instant 2024 3 5 0 0))
            Expect.equal opening [ iv (Time.instant 2024 3 3 16 0) (Time.instant 2024 3 3 17 0) ] "Sunday 16:00 UTC"
        testCase "always is open, and a window before the epoch works" <| fun () ->
            let w = iv (Time.instant 1969 12 31 20 0) (Time.instant 1970 1 1 4 0)
            Expect.equal (Hours.within Hours.always w) [ w ] "the whole window"
    ]

let booking =
    testList "Planning.book" [
        testCase "a free slot in the opening hours is booked" <| fun () ->
            let s = practice |> bookOk (appt "a1" "p1" [ "dr"; "room" ] (slot monday (9, 0) 30))
            Expect.equal (List.map (fun a -> a.Id) s.Appointments) [ "a1" ] "there"
        testCase "the next appointment may start where the last one ends" <| fun () ->
            let s = practice |> bookOk (appt "a1" "p1" [ "dr" ] (slot monday (9, 0) 30)) |> bookOk (appt "a2" "p2" [ "dr" ] (slot monday (9, 30) 30))
            Expect.equal (List.length s.Appointments) 2 "both"
        testCase "a minute shared with another appointment of the resource is refused, and by whom" <| fun () ->
            let s = practice |> bookOk (appt "a1" "p1" [ "dr" ] (slot monday (9, 0) 30))
            Expect.equal (refused (appt "a2" "p2" [ "dr" ] (slot monday (9, 29) 30)) s) [ Occupied("dr", "a1") ] "taken"
            Expect.equal (refused (appt "a3" "p3" [ "dr"; "room" ] (slot monday (8, 59) 2)) s) [ OutsideHours "dr"; Occupied("dr", "a1"); OutsideHours "room" ] "not open yet, and every reason per resource, in the order the resources are named"
        testCase "outside the hours: before, after, over a break, on a weekend, on a holiday" <| fun () ->
            Expect.equal (refused (appt "a" "" [ "dr" ] (slot monday (8, 30) 30)) practice) [ OutsideHours "dr" ] "before"
            Expect.equal (refused (appt "a" "" [ "dr" ] (slot monday (16, 45) 30)) practice) [ OutsideHours "dr" ] "over the closing"
            Expect.equal (refused (appt "a" "" [ "dr" ] (slot (2024, 3, 2) (10, 0) 30)) practice) [ OutsideHours "dr" ] "Saturday"
            let broken = Schedule.empty |> Schedule.withResource { person "dr" with Hours = { hours with Weekly = [ (1, 9 * 60, 12 * 60); (1, 13 * 60, 17 * 60) ] } }
            Expect.equal (refused (appt "a" "" [ "dr" ] (slot monday (11, 45) 30)) broken) [ OutsideHours "dr" ] "over lunch"
            let holiday = Schedule.empty |> Schedule.withResource { person "dr" with Hours = hours |> Hours.closedOn (localDay 2024 3 4) }
            Expect.equal (refused (appt "a" "" [ "dr" ] (slot monday (10, 0) 30)) holiday) [ OutsideHours "dr" ] "holiday"
        testCase "a malformed booking says what is wrong with it" <| fun () ->
            Expect.equal (refused (appt "a" "" [ "nobody" ] (slot monday (10, 0) 30)) practice) [ UnknownResource "nobody" ] "unknown resource"
            Expect.equal (refused (appt "a" "" [] (slot monday (10, 0) 30)) practice) [ NoResource ] "no resource"
            Expect.equal (refused (appt "a" "" [ "dr" ] (iv 10L 10L)) practice |> List.head) EmptySpan "no length"
            let s = practice |> bookOk (appt "a1" "p1" [ "dr" ] (slot monday (9, 0) 30))
            Expect.equal (refused (appt "a1" "p2" [ "room" ] (slot monday (11, 0) 30)) s) [ DuplicateId "a1" ] "the id is taken"
        testCase "one person is not in two places at the same time" <| fun () ->
            let s = practice |> bookOk (appt "a1" "p1" [ "dr" ] (slot monday (9, 0) 30))
            Expect.equal (refused (appt "a2" "p1" [ "room" ] (slot monday (9, 15) 30)) s) [ SubjectBusy "a1" ] "the subject is busy"
            Expect.equal (List.length (bookOk (appt "a2" "p1" [ "room" ] (slot monday (9, 30) 30)) s).Appointments) 2 "afterwards it is fine"
            Expect.equal (List.length (bookOk (appt "a2" "" [ "dr" ] (slot monday (9, 30) 30)) s).Appointments) 2 "a booking with no subject has none to be busy"
        testCase "a resource named twice is checked once" <| fun () ->
            Expect.equal (refused (appt "a" "" [ "dr"; "dr" ] (slot monday (8, 0) 30)) practice) [ OutsideHours "dr" ] "once"
    ]

let changing =
    testList "Planning.cancel and reschedule" [
        testCase "cancelling frees the time" <| fun () ->
            let s = practice |> bookOk (appt "a1" "p1" [ "dr" ] (slot monday (9, 0) 30))
            let s' = Schedule.cancel "a1" s
            Expect.equal s'.Appointments [] "gone"
            Expect.equal (Schedule.cancel "nothing" s) s "cancelling what is not there changes nothing"
            Expect.equal (List.length (bookOk (appt "a2" "p2" [ "dr" ] (slot monday (9, 0) 30)) s').Appointments) 1 "booked again"
        testCase "moving an appointment into its own old place is allowed, onto another one is not, and then nothing changed" <| fun () ->
            let s = practice |> bookOk (appt "a1" "p1" [ "dr" ] (slot monday (9, 0) 30)) |> bookOk (appt "a2" "p2" [ "dr" ] (slot monday (10, 0) 30))
            Expect.equal (Schedule.reschedule "a1" (slot monday (9, 15) 30) s |> Result.map (fun x -> x.Appointments |> List.map (fun a -> a.Span.Start))) (Ok [ at 2024 3 4 9 15; at 2024 3 4 10 0 ]) "a shift of fifteen minutes overlaps only itself"
            Expect.equal (Schedule.reschedule "a1" (slot monday (10, 0) 30) s) (Error [ Occupied("dr", "a2") ]) "onto a2"
            Expect.equal (Schedule.reschedule "zz" (slot monday (10, 0) 30) s) (Error [ UnknownAppointment "zz" ]) "unknown"
        testCase "appointments stay in the order of their start" <| fun () ->
            let s = practice |> bookOk (appt "late" "p1" [ "dr" ] (slot monday (14, 0) 30)) |> bookOk (appt "early" "p2" [ "dr" ] (slot monday (9, 0) 30)) |> bookOk (appt "mid" "p3" [ "dr" ] (slot monday (11, 0) 30))
            Expect.equal (List.map (fun a -> a.Id) s.Appointments) [ "early"; "mid"; "late" ] "sorted"
    ]

let findingTime =
    testList "Planning.free and slots" [
        testCase "the free time of a resource is its hours without its bookings" <| fun () ->
            let s = practice |> bookOk (appt "a1" "p1" [ "dr" ] (slot monday (9, 0) 30)) |> bookOk (appt "a2" "p2" [ "dr"; "room" ] (slot monday (12, 0) 60))
            Expect.equal (Schedule.free "dr" (day 2024 3 4) s) [ slot monday (9, 30) 150; slot monday (13, 0) 240 ] "the doctor"
            Expect.equal (Schedule.free "room" (day 2024 3 4) s) [ slot monday (9, 0) 180; slot monday (13, 0) 240 ] "the room is not the doctor"
            Expect.equal (Schedule.free "nobody" (day 2024 3 4) s) [] "unknown"
        testCase "slots start at the grid of the clock, and every resource has to be free" <| fun () ->
            let s = practice |> bookOk (appt "a1" "p1" [ "dr" ] (slot monday (9, 0) 20))
            let found = Schedule.slots [ "dr" ] 30L 15L (iv (at 2024 3 4 9 0) (at 2024 3 4 10 30)) s
            Expect.equal found [ slot monday (9, 30) 30; slot monday (9, 45) 30; slot monday (10, 0) 30 ] "from 9:30, the first quarter hour after the booking"
            let busyRoom = s |> bookOk (appt "a2" "p2" [ "room" ] (slot monday (9, 30) 30))
            Expect.equal (Schedule.slots [ "dr"; "room" ] 30L 15L (iv (at 2024 3 4 9 0) (at 2024 3 4 10 30)) busyRoom) [ slot monday (10, 0) 30 ] "the room is taken until 10:00"
        testCase "nothing is found for nothing to look for" <| fun () ->
            let w = day 2024 3 4
            Expect.equal (Schedule.slots [] 30L 15L w practice) [] "no resource"
            Expect.equal (Schedule.slots [ "dr" ] 0L 15L w practice) [] "no length"
            Expect.equal (Schedule.slots [ "dr" ] 30L 0L w practice) [] "no step"
            Expect.equal (Schedule.slots [ "dr"; "nobody" ] 30L 15L w practice) [] "an unknown resource is never free"
            Expect.equal (Schedule.slots [ "dr" ] 600L 15L w practice) [] "longer than the day"
    ]

/// A practice at a zone with an offset that is not a whole hour, with a resource that has a break, and random bookings.
let private randomSchedule (draw: int -> int) (zone: int) : Schedule =
    let h = { Hours.weekdays zone (8 * 60 + 30) (16 * 60 + 45) with Weekly = [ for d in 1 .. 5 -> (d, 8 * 60 + 30, 12 * 60) ] @ [ for d in 1 .. 5 -> (d, 13 * 60, 16 * 60 + 45) ] }
    let base' = Schedule.empty |> Schedule.withResource { person "r0" with Hours = h } |> Schedule.withResource { room "r1" with Hours = h } |> Schedule.withResource { room "r2" with Hours = Hours.weekdays zone (9 * 60) (15 * 60) }
    [ 0 .. 60 ]
    |> List.fold (fun s i ->
        let start = atIn zone 2024 3 4 0 0 + int64 (draw 2880)
        let resources = [ "r0"; "r1"; "r2" ] |> List.filter (fun _ -> draw 3 = 0)
        let span = iv start (start + int64 (5 + draw 100))
        match Schedule.book (appt ("x" + string i) (if draw 4 = 0 then "p" + string (draw 6) else "") resources span) s with
        | Ok s' -> s'
        | Error _ -> s) base'

let laws =
    testList "Planning.laws" [
        testCase "against random schedules: no two appointments share a resource, and the slots are exactly the grid starts that can be booked" <| fun () ->
            let draw = Gen.create 4242L
            let bad =
                [ for round in 1 .. 25 do
                    let zone = if round % 2 = 0 then 330 else 60
                    let s = randomSchedule draw zone
                    // 1. the schedule is consistent
                    for a in s.Appointments do
                        for b in s.Appointments do
                            if a.Id < b.Id && Interval.overlaps a.Span b.Span && (a.Resources |> List.exists (fun r -> List.contains r b.Resources)) then yield (round, "double booked " + a.Id + "/" + b.Id)
                    // 2. the slots against every start on the grid
                    let length = int64 (10 + 5 * draw 10)
                    let step = int64 (10 * (1 + draw 3))   // 10, 20, 30
                    let wanted = [ "r0"; "r1"; "r2" ] |> List.filter (fun _ -> draw 2 = 0) |> fun l -> if l.IsEmpty then [ "r0" ] else l
                    let window = iv (atIn zone 2024 3 4 0 0) (atIn zone 2024 3 6 0 0)
                    let found = Schedule.slots wanted length step window s
                    let canBook (t: int64) = (Schedule.conflicts s (appt "probe" "" wanted (iv t (t + length)))).IsEmpty
                    let grid = [ for t in window.Start .. window.End - length do if (t + int64 zone) % step = 0L then yield t ]
                    let expected = grid |> List.filter canBook
                    if found |> List.map (fun i -> i.Start) <> expected then yield (round, "slots differ from the bookable grid starts: " + string (List.length found) + " found, " + string (List.length expected) + " expected")
                    if found |> List.exists (fun i -> Interval.length i <> length) then yield (round, "a slot of the wrong length")
                    // 3. a booked slot takes its time away
                    match found with
                    | first :: _ ->
                        match Schedule.book (appt "probe" "" wanted first) s with
                        | Ok s' -> if (Schedule.slots wanted length step window s' |> List.exists (fun i -> Interval.overlaps i first)) then yield (round, "a booked slot is still offered")
                        | Error cs -> yield (round, "a slot found could not be booked: " + string cs)
                    | [] -> () ]
            Expect.equal bad [] "the laws hold for every random schedule"
        testCase "the random schedules are not empty: there is something to test" <| fun () ->
            let draw = Gen.create 4242L
            let s = randomSchedule draw 60
            Expect.isGreaterThan (List.length s.Appointments) 5 "a good number of appointments were accepted"
    ]

let suites : Test list = [ openingHours; booking; changing; findingTime; laws ]
