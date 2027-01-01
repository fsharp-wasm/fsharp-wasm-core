namespace FSharp.Wasm.Forecast

open FSharp.Wasm.Data

/// A model as JSON and back: what a forecast is kept as.  A text that is not one is refused with the reason; nothing of it is guessed or left out.
module ModelJson =
    let private kinds = [ Kind.Driver, "driver"; Kind.Calc, "calc"; Kind.Total, "total"; Kind.Header, "header" ]
    let private folds = [ Fold.Flow, "flow"; Fold.Balance, "balance"; Fold.Rate, "rate"; Fold.Result, "result" ]
    let private displays = [ Display.Money, "money"; Display.Count, "count"; Display.Percent, "percent"; Display.Days, "days"; Display.Ratio, "ratio" ]

    let private named (names: ('a * string) list) (value: 'a) : Json = JStr(names |> List.pick (fun (v, n) -> if v = value then Some n else None))

    let private series (s: Series) : Json =
        JObj [ "value", JNum s.Value
               "changes", JArr [ for (month, v) in s.Changes -> JArr [ JNum(float month); JNum v ] ] ]

    let private row (r: Row) : Json =
        JObj [ "code", JStr r.Code; "label", JStr r.Label; "level", JNum(float r.Level); "kind", named kinds r.Kind; "fold", named folds r.Fold
               "display", named displays r.Display; "formula", JStr r.Formula; "series", series r.Series; "opening", JStr r.Opening; "note", JStr r.Note ]

    let private scenario (s: Scenario) : Json =
        JObj [ "name", JStr s.Name; "overrides", JArr [ for (code, v) in s.Overrides -> JArr [ JStr code; series v ] ] ]

    let private actual (a: Actual) : Json = JArr [ JStr a.Code; JNum(float a.Year); JNum(float a.Month); JNum a.Value ]

    let toJson (m: Model) : Json =
        JObj [ "forecast", JNum 1.0
               "name", JStr m.Name; "startYear", JNum(float m.StartYear); "startMonth", JNum(float m.StartMonth); "months", JNum(float m.Months)
               "rows", JArr [ for r in m.Rows -> row r ]
               "scenarios", JArr [ for s in m.Scenarios -> scenario s ]
               "actuals", JArr [ for a in m.Actuals -> actual a ] ]

    let encode (m: Model) : string = Json.stringify (toJson m)

    // ---- reading ------------------------------------------------------------------------------------------------------------------------------------------------------------------

    let private need (name: string) (read: Json -> 'a option) (j: Json) : Result<'a, string> =
        match Json.field name j |> Option.bind read with
        | Some v -> Ok v
        | None -> Error("The saved forecast has no valid \"" + name + "\".")

    let private str (j: Json) = match j with JStr s -> Some s | _ -> None
    let private num (j: Json) = match j with JNum n -> Some n | _ -> None
    let private whole (j: Json) = match j with JNum n when n = floor n && abs n < 1e9 -> Some(int n) | _ -> None
    let private oneOf (names: ('a * string) list) (j: Json) : 'a option = str j |> Option.bind (fun s -> names |> List.tryPick (fun (v, n) -> if n = s then Some v else None))

    /// Every item read, or none of them.
    let private every (read: Json -> 'b option) (j: Json) : 'b[] option =
        match j with
        | JArr items ->
            let out = ResizeArray<'b>()
            let mutable ok = true
            for item in items do
                match read item with
                | Some v -> out.Add v
                | None -> ok <- false
            if ok then Some(out.ToArray()) else None
        | _ -> None

    let private change (j: Json) : (int * float) option =
        match j with
        | JArr [ month; JNum v ] -> whole month |> Option.map (fun m -> m, v)
        | _ -> None

    let private readSeries (j: Json) : Series option =
        match Json.field "value" j |> Option.bind num, Json.field "changes" j |> Option.bind (every change) with
        | Some v, Some changes -> Some { Value = v; Changes = changes }
        | _ -> None

    let private readRow (j: Json) : Row option =
        let text (name: string) = Json.field name j |> Option.bind str
        match text "code", text "label", Json.field "level" j |> Option.bind whole, Json.field "kind" j |> Option.bind (oneOf kinds) with
        | Some code, Some label, Some level, Some kind ->
            match Json.field "fold" j |> Option.bind (oneOf folds), Json.field "display" j |> Option.bind (oneOf displays), Json.field "series" j |> Option.bind readSeries with
            | Some fold, Some display, Some series ->
                match text "formula", text "opening", text "note" with
                | Some formula, Some opening, Some note ->
                    Some { Code = code; Label = label; Level = level; Kind = kind; Fold = fold; Display = display; Formula = formula; Series = series; Opening = opening; Note = note }
                | _ -> None
            | _ -> None
        | _ -> None

    let private readOverride (j: Json) : (string * Series) option =
        match j with
        | JArr [ JStr code; series ] -> readSeries series |> Option.map (fun s -> code, s)
        | _ -> None

    let private readScenario (j: Json) : Scenario option =
        match Json.field "name" j |> Option.bind str, Json.field "overrides" j |> Option.bind (every readOverride) with
        | Some name, Some overrides -> Some { Name = name; Overrides = overrides }
        | _ -> None

    let private readActual (j: Json) : Actual option =
        match j with
        | JArr [ JStr code; year; month; JNum value ] ->
            match whole year, whole month with
            | Some y, Some m when m >= 1 && m <= 12 -> Some { Code = code; Year = y; Month = m; Value = value }
            | _ -> None
        | _ -> None

    /// None saved is none known; what is there and cannot be read is refused.
    let private actuals (j: Json) : Result<Actual[], string> =
        match Json.field "actuals" j with
        | None -> Ok [||]
        | Some _ -> need "actuals" (every readActual) j

    /// The model of a JSON value, if it is one and it is sound (`Validate.model`).
    let ofJson (j: Json) : Result<Model, string> =
        need "forecast" (whole >> Option.filter ((=) 1)) j
        |> Result.bind (fun _ -> need "name" str j)
        |> Result.bind (fun name ->
            need "startYear" whole j
            |> Result.bind (fun year ->
                need "startMonth" whole j
                |> Result.bind (fun month ->
                    need "months" whole j
                    |> Result.bind (fun months ->
                        need "rows" (every readRow) j
                        |> Result.bind (fun rows ->
                            need "scenarios" (every readScenario) j
                            |> Result.bind (fun scenarios ->
                                actuals j
                                |> Result.bind (fun known ->
                                    let m = { Name = name; StartYear = year; StartMonth = month; Months = months; Rows = rows; Scenarios = scenarios; Actuals = known }
                                    match Validate.model m with
                                    | [||] -> Ok m
                                    | problems -> Error problems.[0])))))))

    let decode (text: string) : Result<Model, string> = Json.parse text |> Result.bind ofJson
