namespace FSharp.Wasm.Medical

/// What can be booked: a person (a doctor, a nurse, a technician), a room or a device (an ultrasound, an analyser).
type ResourceKind =
    | Person
    | Room
    | Device

/// When a resource is there: a weekly template in local time, and the days it is closed.
type Hours =
    { /// Minutes east of UTC of the local time the template is written in.  A fixed offset: a zone with daylight saving needs its rules, which this layer does not carry (docs/concept.md).
      Offset: int
      /// ISO weekday (1 = Monday .. 7 = Sunday), minute of the day it opens, minute of the day it closes; several entries on one day make a break.
      Weekly: (int * int * int) list
      /// Local days (days since 1970-01-01 of the local calendar) when it is closed: holidays, leave.
      Closed: int64 list }

module Hours =
    let always : Hours = { Offset = 0; Weekly = [ for day in 1 .. 7 -> (day, 0, 1440) ]; Closed = [] }

    /// Monday to Friday between two minutes of the day (`9 * 60`, `17 * 60`).
    let weekdays (offset: int) (opens: int) (closes: int) : Hours =
        { Offset = offset; Weekly = [ for day in 1 .. 5 -> (day, opens, closes) ]; Closed = [] }

    /// The same hours, closed on one more local day.
    let closedOn (localDay: int64) (h: Hours) : Hours = { h with Closed = localDay :: h.Closed }

    /// The time inside `window` in which the hours are open; normalised.
    let within (h: Hours) (window: Interval) : Interval list =
        let offset = int64 h.Offset
        let firstDay = Time.floorDiv (window.Start + offset) Time.minutesPerDay
        let lastDay = Time.floorDiv (window.End - 1L + offset) Time.minutesPerDay
        [ for day in firstDay .. lastDay do
            if not (List.contains day h.Closed) then
                let weekday = Time.weekday day
                for (d, opens, closes) in h.Weekly do
                    if d = weekday then
                        match Interval.make (day * Time.minutesPerDay + int64 opens - offset) (day * Time.minutesPerDay + int64 closes - offset) |> Option.bind (Interval.intersect window) with
                        | Some i -> yield i
                        | None -> () ]
        |> Interval.normalise

type Resource = { Id: string; Name: string; Kind: ResourceKind; Hours: Hours }

/// A booking.  `Subject` is who or what is cared for, as an opaque id of the system that holds the person or the animal ("" for a booking that has none, such as the servicing of a device);
/// this layer never sees a name, a date of birth or a diagnosis.  `What` is the kind of appointment ("consultation", "ultrasound"), not its medical content.
type Appointment = { Id: string; Subject: string; Resources: string list; Span: Interval; What: string }

/// Why a booking was refused.
type Conflict =
    | EmptySpan
    | NoResource
    | DuplicateId of id: string
    | UnknownAppointment of id: string
    | UnknownResource of id: string
    | OutsideHours of resource: string
    | Occupied of resource: string * by: string
    | SubjectBusy of by: string

type Schedule = { Resources: Resource list; Appointments: Appointment list }

module Schedule =
    let empty : Schedule = { Resources = []; Appointments = [] }

    /// Adds a resource, or replaces the one of the same id (new hours).
    let withResource (r: Resource) (s: Schedule) : Schedule =
        { s with Resources = (s.Resources |> List.filter (fun x -> x.Id <> r.Id)) @ [ r ] }

    let private resource (s: Schedule) (id: string) : Resource option = s.Resources |> List.tryFind (fun r -> r.Id = id)

    let private uses (resourceId: string) (a: Appointment) : bool = List.contains resourceId a.Resources

    /// Everything that speaks against a booking, in the order of the checks; none means it can be booked.
    let conflicts (s: Schedule) (a: Appointment) : Conflict list =
        [ if a.Span.End <= a.Span.Start then yield EmptySpan
          if a.Resources.IsEmpty then yield NoResource
          if s.Appointments |> List.exists (fun o -> o.Id = a.Id) then yield DuplicateId a.Id
          for id in List.distinct a.Resources do
              match resource s id with
              | None -> yield UnknownResource id
              | Some r ->
                  if Hours.within r.Hours a.Span <> [ a.Span ] then yield OutsideHours id
                  for o in s.Appointments do
                      if uses id o && Interval.overlaps o.Span a.Span then yield Occupied(id, o.Id)
          if a.Subject <> "" then
              for o in s.Appointments do
                  if o.Subject = a.Subject && Interval.overlaps o.Span a.Span then yield SubjectBusy o.Id ]

    /// Books an appointment, or says every reason it cannot be.  The appointments stay in the order of their start.
    let book (a: Appointment) (s: Schedule) : Result<Schedule, Conflict list> =
        match conflicts s a with
        | [] -> Ok { s with Appointments = a :: s.Appointments |> List.sortBy (fun x -> x.Span.Start) }
        | cs -> Error cs

    let cancel (id: string) (s: Schedule) : Schedule =
        { s with Appointments = s.Appointments |> List.filter (fun a -> a.Id <> id) }

    /// Moves an appointment to another span; when that is refused the schedule is as it was (it is a value), and the reasons come back.
    let reschedule (id: string) (span: Interval) (s: Schedule) : Result<Schedule, Conflict list> =
        match s.Appointments |> List.tryFind (fun a -> a.Id = id) with
        | None -> Error [ UnknownAppointment id ]
        | Some a -> book { a with Span = span } (cancel id s)

    /// The time of one resource inside `window` that is open and not booked; normalised.  An unknown resource has none.
    let free (resourceId: string) (window: Interval) (s: Schedule) : Interval list =
        match resource s resourceId with
        | None -> []
        | Some r ->
            let busy = s.Appointments |> List.filter (uses resourceId) |> List.map (fun a -> a.Span) |> Interval.normalise
            Hours.within r.Hours window |> Interval.subtractAll busy

    let private starts (offset: int64) (length: int64) (step: int64) (free: Interval) : Interval list =
        // on the local clock of the resource: with a step of 15 the slots start at :00, :15, :30, :45 there, whatever the offset
        let first = Time.ceilDiv (free.Start + offset) step * step - offset
        first |> List.unfold (fun t -> if t + length <= free.End then Some({ Start = t; End = t + length }, t + step) else None)

    /// The places where an appointment of `length` minutes could start at a multiple of `step` minutes (on the local clock of the first resource) with all the resources free at once.
    /// Every slot returned can be booked for exactly those resources (the subject is not asked: a person's other appointments are not known here).
    let slots (resourceIds: string list) (length: int64) (step: int64) (window: Interval) (s: Schedule) : Interval list =
        match List.distinct resourceIds with
        | [] -> []
        | _ when length <= 0L || step <= 0L -> []
        | ids ->
            let common = ids |> List.map (fun id -> free id window s) |> List.reduce Interval.intersectAll
            let offset = match resource s ids.Head with Some r -> int64 r.Hours.Offset | None -> 0L
            common |> List.collect (starts offset length step)
