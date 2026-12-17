namespace FSharp.Wasm.Medical

/// Instants are whole minutes since 1970-01-01T00:00 UTC, an `int64`: a practice books in minutes, and an integer has no rounding, no zone of its own, and sorts and compares as it should.
/// Civil dates are the proleptic Gregorian calendar, years 0000-9999; the arithmetic is Howard Hinnant's (see NOTICE).
module Time =
    let minutesPerDay = 1440L

    /// The quotient rounded down: the day of a minute before the epoch is the day before, not day 0.
    let floorDiv (a: int64) (b: int64) : int64 =
        let q = a / b
        if a % b <> 0L && ((a < 0L) <> (b < 0L)) then q - 1L else q

    /// The remainder that has the sign of the divisor: the minute of the day is never negative.
    let floorMod (a: int64) (b: int64) : int64 = a - floorDiv a b * b

    /// The quotient rounded up.
    let ceilDiv (a: int64) (b: int64) : int64 = -(floorDiv (-a) b)

    /// Days since 1970-01-01 of a civil date.
    let daysFromCivil (year: int) (month: int) (day: int) : int64 =
        let y = if month <= 2 then int64 year - 1L else int64 year
        let era = floorDiv y 400L
        let yoe = y - era * 400L
        let mp = int64 ((month + 9) % 12)
        let doy = (153L * mp + 2L) / 5L + int64 day - 1L
        let doe = yoe * 365L + yoe / 4L - yoe / 100L + doy
        era * 146097L + doe - 719468L

    /// The civil date (year, month, day) of a day number.
    let civilFromDays (days: int64) : int * int * int =
        let z = days + 719468L
        let era = floorDiv z 146097L
        let doe = z - era * 146097L
        let yoe = (doe - doe / 1460L + doe / 36524L - doe / 146096L) / 365L
        let doy = doe - (365L * yoe + yoe / 4L - yoe / 100L)
        let mp = (5L * doy + 2L) / 153L
        let d = doy - (153L * mp + 2L) / 5L + 1L
        let m = if mp < 10L then mp + 3L else mp - 9L
        let y = yoe + era * 400L + (if m <= 2L then 1L else 0L)
        (int y, int m, int d)

    /// ISO weekday of a day number: 1 = Monday .. 7 = Sunday (1970-01-01 was a Thursday).
    let weekday (days: int64) : int = int (floorMod (days + 3L) 7L) + 1

    /// The instant of a civil date and a time of day (`hour` 24 is the end of the day).
    let instant (year: int) (month: int) (day: int) (hour: int) (minute: int) : int64 =
        daysFromCivil year month day * minutesPerDay + int64 (hour * 60 + minute)

    /// The day number and the minute of that day of an instant.
    let dayAndMinute (t: int64) : int64 * int = (floorDiv t minutesPerDay, int (floorMod t minutesPerDay))

    let private pad (width: int) (n: int) : string =
        let s = string n
        String.replicate (max 0 (width - s.Length)) "0" + s

    /// `2024-02-29T09:30Z`: the form in which an instant is written, read and logged.
    let iso (t: int64) : string =
        let (days, minute) = dayAndMinute t
        let (y, m, d) = civilFromDays days
        pad 4 y + "-" + pad 2 m + "-" + pad 2 d + "T" + pad 2 (minute / 60) + ":" + pad 2 (minute % 60) + "Z"

    let private digits (s: string) (at: int) (n: int) : int option =
        if at + n > s.Length then None
        else
            let part = s.Substring(at, n)
            if part |> Seq.forall (fun c -> c >= '0' && c <= '9') then Some (part |> Seq.fold (fun acc c -> acc * 10 + (int c - int '0')) 0) else None

    /// The instant of `2024-02-29T09:30Z`; a date that does not exist (`2023-02-29`), an hour of 24 or more and any other shape are `None`.
    let tryParse (s: string) : int64 option =
        let sep (at: int) (c: char) = s.Length = 17 && s.[at] = c
        if not (s.Length = 17 && sep 4 '-' && sep 7 '-' && sep 10 'T' && sep 13 ':' && sep 16 'Z') then None
        else
            match digits s 0 4, digits s 5 2, digits s 8 2, digits s 11 2, digits s 14 2 with
            | Some y, Some m, Some d, Some hh, Some mm when m >= 1 && m <= 12 && hh < 24 && mm < 60 && civilFromDays (daysFromCivil y m d) = (y, m, d) -> Some (instant y m d hh mm)
            | _ -> None
