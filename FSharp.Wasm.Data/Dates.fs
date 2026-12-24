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

/// "2026-11-22 18:20" (UTC); "" when the time is not known (0 or before).
let stamp (ms: int64) : string =
    if ms <= 0L then ""
    else
        let days = int (ms / 86400000L)
        let minute = int ((ms % 86400000L) / 60000L)
        let year, month, day = civil days
        string year + "-" + two month + "-" + two day + " " + two (minute / 60) + ":" + two (minute % 60)
