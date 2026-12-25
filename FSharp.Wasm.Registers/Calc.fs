/// What is read off the records: the derived columns of a register, and pivots.  Both are declared as data.
namespace FSharp.Wasm.Registers

open FSharp.Wasm.Data
open FSharp.Wasm.Graph

/// What one side of a pivot goes by: a field (a choice in the order of its options, a link by the records it names, anything else by its values), the months of a date in a year,
/// or nothing (one line, "Total").
type Axis =
    | By of field: string
    | Monthly of date: string * year: int
    | Whole

/// A table of the records of `Source`: counted, or their field `Sum` added up, for every row and column.
type Pivot<'s> =
    { Source: 's
      Rows: Axis
      Columns: Axis
      Sum: string option
      When: Condition list }

/// The result of a pivot: the labels of its sides and `Cells.[row].[column]`.
type Cross =
    { Rows: string list
      Columns: string list
      Cells: float[][] }

module Cross =
    let rowTotals (c: Cross) : float list = [ for row in c.Cells -> Array.sum row ]
    let columnTotals (c: Cross) : float list = [ for k in 0 .. c.Columns.Length - 1 -> c.Cells |> Array.sumBy (fun row -> row.[k]) ]

module Calc =
    let private amountOf (sum: string option) (r: Rec<'s>) : float =
        match sum with
        | Some field -> Rec.num field r
        | None -> 1.0

    /// A derived column: the value of every record that others name, by its id.  One pass over the records it reads; a record that is not in the map has 0.
    let rollup (i: Index<'s, 'c>) (r: Rollup<'s>) : Map<int, float> =
        Index.ofSheet r.From i
        |> List.fold (fun totals source ->
            match Rec.link r.By source with
            | Some id when Rec.holds r.When source -> Map.add id (amountOf r.Sum source + (Map.tryFind id totals |> Option.defaultValue 0.0)) totals
            | _ -> totals) Map.empty

    /// Whether a derived column is money: it adds up a field that is an amount.
    let isAmount (schema: Schema<'s, 'c>) (r: Rollup<'s>) : bool =
        match r.Sum |> Option.bind (fun field -> Schema.field r.From field schema) with
        | Some { Kind = Amount } -> true
        | _ -> false

    /// The labels of an axis, and where a record stands on it (-1: nowhere).
    let private side (i: Index<'s, 'c>) (source: 's) (axis: Axis) : string list * (Rec<'s> -> int) =
        let among (keys: (Atom * string) list) (field: string) =
            let places = keys |> List.mapi (fun n (atom, _) -> Atom.toText atom, n) |> Map.ofList
            List.map snd keys, fun (r: Rec<'s>) -> Map.tryFind (Atom.toText (Rec.get field r)) places |> Option.defaultValue -1
        match axis with
        | Whole -> [ "Total" ], fun _ -> 0
        | Monthly(field, year) ->
            List.ofArray Dates.monthNames,
            fun r ->
                match Rec.day field r with
                | Some day ->
                    let y, m, _ = Dates.civil day
                    if y = year then m - 1 else -1
                | None -> -1
        | By field ->
            match Schema.field source field i.Schema with
            | Some { Kind = Choice options } -> among [ for o in options -> Atom.Text o, o ] field
            | Some { Kind = Link target } -> among [ for r in Index.ofSheet target i -> Ref r.Id, Index.name i r ] field
            | _ ->
                let values =
                    Index.ofSheet source i
                    |> List.map (fun r -> Rec.get field r)
                    |> List.filter (fun a -> a <> Nil)
                    |> List.distinctBy Atom.toText
                    |> List.sortBy Atom.toText
                among [ for a in values -> a, Atom.toText a ] field

    let pivot (i: Index<'s, 'c>) (p: Pivot<'s>) : Cross =
        let rows, row = side i p.Source p.Rows
        let columns, column = side i p.Source p.Columns
        let cells = Array.init rows.Length (fun _ -> Array.create columns.Length 0.0)
        for r in Index.ofSheet p.Source i do
            if Rec.holds p.When r then
                let y, x = row r, column r
                if y >= 0 && x >= 0 then cells.[y].[x] <- cells.[y].[x] + amountOf p.Sum r
        { Rows = rows; Columns = columns; Cells = cells }
