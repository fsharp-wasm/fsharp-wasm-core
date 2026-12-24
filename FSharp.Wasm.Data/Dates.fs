/// Times as milliseconds since 1970 (UTC) and their calendar form, by arithmetic on days: no date library, so the same under .NET and WebAssembly GC.
module FSharp.Wasm.Data.Dates

let private two (n: int) : string = if n < 10 then "0" + string n else string n

/// Year, month and day of a count of days since 1970-01-01 (the proleptic Gregorian calendar).
let civil (days: int) : int * int * int =
    let z = days + 719468
    let era = (if z >= 0 then z else z - 146096) / 146097
    let doe = z - era * 146097
    let yoe = (doe - doe / 1460 + doe / 36524 - doe / 146096) / 365
    let doy = doe - (365 * yoe + yoe / 4 - yoe / 100)
    let mp = (5 * doy + 2) / 153
    let day = doy - (153 * mp + 2) / 5 + 1
    let month = if mp < 10 then mp + 3 else mp - 9
    yoe + era * 400 + (if month <= 2 then 1 else 0), month, day

/// The count of days since 1970-01-01 of a date; `civil` backwards.  A day as a number: "a week later" is `+ 7`, two days compare as integers.
let days (year: int, month: int, day: int) : int =
    let y = if month <= 2 then year - 1 else year
    let era = (if y >= 0 then y else y - 399) / 400
    let yoe = y - era * 400
    let doy = (153 * (month + (if month > 2 then -3 else 9)) + 2) / 5 + day - 1
    let doe = yoe * 365 + yoe / 4 - yoe / 100 + doy
    era * 146097 + doe - 719468

/// 0 is Monday, 6 is Sunday.
let weekday (day: int) : int = ((day + 3) % 7 + 7) % 7

let isWeekend (day: int) : bool = weekday day >= 5

let monthNames = [| "Jan"; "Feb"; "Mar"; "Apr"; "May"; "Jun"; "Jul"; "Aug"; "Sep"; "Oct"; "Nov"; "Dec" |]
let weekdayNames = [| "Mon"; "Tue"; "Wed"; "Thu"; "Fri"; "Sat"; "Sun" |]

let monthStart (day: int) : int =
    let y, m, _ = civil day
    days (y, m, 1)

/// The same day of the month `months` later (or earlier), held inside the month it lands in: 31 January and one month is the end of February.
let addMonths (months: int) (day: int) : int =
    let y, m, d = civil day
    let total = y * 12 + (m - 1) + months
    let y2 = (if total >= 0 then total else total - 11) / 12
    let m2 = total - y2 * 12 + 1
    let first = days (y2, m2, 1)
    let next = days ((if m2 = 12 then y2 + 1 else y2), (if m2 = 12 then 1 else m2 + 1), 1)
    first + min (d - 1) (next - first - 1)

let daysInMonth (day: int) : int =
    let first = monthStart day
    addMonths 1 first - first

/// `2026-12-24`
let iso (day: int) : string =
    let y, m, d = civil day
    string y + "-" + two m + "-" + two d

/// `24 Dec`
let short (day: int) : string =
    let _, m, d = civil day
    string d + " " + monthNames.[m - 1]

/// `24 Dec 2026`
let long (day: int) : string =
    let y, _, _ = civil day
    short day + " " + string y

/// `yyyy-mm-dd`, `dd.mm.yyyy` or `dd/mm/yyyy` as a day number; none for anything else and for a day that no calendar has (30 February).
let tryParse (text: string) : int option =
    let number (s: string) =
        if s.Length = 0 || s.Length > 4 then None
        else
            let mutable n = 0
            let mutable ok = true
            for c in s do
                if c >= '0' && c <= '9' then n <- n * 10 + (int c - int '0') else ok <- false
            if ok then Some n else None
    let t = text.Trim()
    let parts, yearFirst =
        if t.Contains "-" then t.Split('-'), true
        elif t.Contains "." then t.Split('.'), false
        else t.Split('/'), false
    if parts.Length <> 3 then None
    else
        match number parts.[if yearFirst then 0 else 2], number parts.[1], number parts.[if yearFirst then 2 else 0] with
        | Some y, Some m, Some d when y >= 1900 && y <= 2200 && m >= 1 && m <= 12 && d >= 1 && d <= daysInMonth (days (y, m, 1)) -> Some(days (y, m, d))
        | _ -> None

/// The serial number a spreadsheet keeps a date as (day 1 is 1900-01-01, with the leap day of 1900 that never was).
let spreadsheetSerial (day: int) : int = day + 25569

/// "2026-11-22 18:20" (UTC); "" when the time is not known (0 or before).
let stamp (ms: int64) : string =
    if ms <= 0L then ""
    else
        let minute = int ((ms % 86400000L) / 60000L)
        iso (int (ms / 86400000L)) + " " + two (minute / 60) + ":" + two (minute % 60)

/// An ISO 8601 time, "2026-11-22T18:20:05Z": seconds, fractions (dropped) and the zone ("Z", "+01:00"; none is UTC) may be left out.
let parse (iso: string) : int64 voption =
    let mutable ok = true
    let number (at: int) (length: int) =
        let mutable n = 0
        for i in at .. at + length - 1 do
            if i < iso.Length && iso.[i] >= '0' && iso.[i] <= '9' then n <- n * 10 + (int iso.[i] - int '0') else ok <- false
        n
    let is (at: int) (c: char) = at < iso.Length && iso.[at] = c
    let year, month, day = number 0 4, number 5 2, number 8 2
    let hour, minute = number 11 2, number 14 2
    ok <- ok && is 4 '-' && is 7 '-' && is 10 'T' && is 13 ':' && month >= 1 && month <= 12 && day >= 1 && day <= 31 && hour < 24 && minute < 60
    let mutable at = 16
    let mutable second = 0
    if is at ':' then
        second <- number (at + 1) 2
        at <- at + 3
        if is at '.' then
            at <- at + 1
            while at < iso.Length && iso.[at] >= '0' && iso.[at] <= '9' do at <- at + 1
    let offset =
        if at = iso.Length || (is at 'Z' && at + 1 = iso.Length) then 0
        elif (is at '+' || is at '-') && at + 6 = iso.Length && is (at + 3) ':' then
            (if is at '-' then -1 else 1) * (number (at + 1) 2 * 60 + number (at + 4) 2)
        else
            ok <- false
            0
    if ok then
        ValueSome(int64 (days (year, month, day)) * 86400000L + int64 ((hour * 60 + minute - offset) * 60 + second) * 1000L)
    else ValueNone
