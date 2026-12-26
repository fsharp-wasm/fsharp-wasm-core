namespace FSharp.Wasm.Frame

open System
open System.Collections.Generic
open System.Globalization
open System.Text
open FSharp.Wasm.Data

/// A column of a table: one type, one value for each row.  A price is whole minor units (`Ints`, with the currency in the schema: `Money` of `FSharp.Wasm.Data` is what turns it into an amount),
/// a quantity is `Ints`, a measurement is `Floats`, a name or a status is `Texts`.
type Column =
    | Ints of int64[]
    | Floats of float[]
    | Texts of string[]
    | Bools of bool[]

type Order =
    | Asc
    | Desc

/// What a group is reduced to (written `Reduce.Sum "Price"`).  `Count` needs no column; the others read one (a number for `Sum` and `Mean`; `Min` and `Max` also take text).  The result of `Sum`, `Min` and `Max` is of the type of
/// the column, `Mean` is `Floats`, `Count` is `Ints`.
[<RequireQualifiedAccess>]
type Reduce =
    | Count
    | Sum of column: string
    | Min of column: string
    | Max of column: string
    | Mean of column: string

type JoinKind =
    /// only the rows of the left table that have a partner on the right
    | Inner
    /// every row of the left table; where there is no partner the columns of the right table hold the zero of their type (0, NaN, "", false)
    | Left

/// A table: named columns of the same length.  `Names.[i]` names `Columns.[i]`; `Count` is the number of rows.  A table is a value: every operation gives another one and shares the
/// columns it did not change.  It is the shape of what a cockpit shows (products, orders, customers, journal lines), what is exported as CSV and what a group-by reduces.
type Table = { Names: string[]; Columns: Column[]; Count: int }

module Column =

    let length (c: Column) : int =
        match c with
        | Ints a -> a.Length
        | Floats a -> a.Length
        | Texts a -> a.Length
        | Bools a -> a.Length

    /// The rows at `rows`, in that order (a row may be taken twice).
    let take (rows: int[]) (c: Column) : Column =
        match c with
        | Ints a -> Ints(rows |> Array.map (fun r -> a.[r]))
        | Floats a -> Floats(rows |> Array.map (fun r -> a.[r]))
        | Texts a -> Texts(rows |> Array.map (fun r -> a.[r]))
        | Bools a -> Bools(rows |> Array.map (fun r -> a.[r]))

    /// A column of `n` zeros of the type of `c`: what a left join puts where there is no partner.
    let zeros (n: int) (c: Column) : Column =
        match c with
        | Ints _ -> Ints(Array.zeroCreate n)
        | Floats _ -> Floats(Array.create n nan)
        | Texts _ -> Texts(Array.create n "")
        | Bools _ -> Bools(Array.zeroCreate n)

    let private compareFloat (a: float) (b: float) : int =
        if a < b then -1
        elif a > b then 1
        elif a = b then 0
        elif Double.IsNaN a then (if Double.IsNaN b then 0 else 1)      // a number that is not one comes last
        else -1

    /// The order of two rows of one column: numbers by value, text by its UTF-16 units (ordinal), false before true.
    let compareAt (c: Column) (i: int) (j: int) : int =
        match c with
        | Ints a -> compare a.[i] a.[j]
        | Floats a -> compareFloat a.[i] a.[j]
        | Texts a -> String.CompareOrdinal(a.[i], a.[j])
        | Bools a -> compare a.[i] a.[j]

    /// What the value of a row says, as text (the cell of a table, the field of a CSV record).
    let text (c: Column) (i: int) : string =
        match c with
        | Ints a -> string a.[i]
        | Floats a -> string a.[i]
        | Texts a -> a.[i]
        | Bools a -> if a.[i] then "true" else "false"

    /// A text that tells two values apart and nothing else: what a group or a join looks values up by.  The type is in it, and a text is as long as it says (so that two columns of
    /// "a|b" and "c" cannot be mistaken for "a" and "b|c").
    let private key (c: Column) (i: int) : string =
        match c with
        | Texts a -> string a.[i].Length + ":" + a.[i]
        | other -> text other i

    let keyAt (cols: Column[]) (i: int) : string =
        if cols.Length = 1 then key cols.[0] i
        else
            let sb = StringBuilder()
            for c in cols do sb.Append(key c i).Append('\u001F') |> ignore
            sb.ToString()

    let kind (c: Column) : string =
        match c with
        | Ints _ -> "Ints"
        | Floats _ -> "Floats"
        | Texts _ -> "Texts"
        | Bools _ -> "Bools"

    /// The number at a row, for a sum or a mean (`None` for text and bool).
    let number (c: Column) (i: int) : float option =
        match c with
        | Ints a -> Some(float a.[i])
        | Floats a -> Some a.[i]
        | _ -> None

module Table =

    let empty : Table = { Names = [||]; Columns = [||]; Count = 0 }

    let count (t: Table) : int = t.Count
    let names (t: Table) : string list = List.ofArray t.Names

    /// The place of a column.
    let index (name: string) (t: Table) : int option = t.Names |> Array.tryFindIndex (fun n -> n = name)

    let column (name: string) (t: Table) : Column option = index name t |> Option.map (fun i -> t.Columns.[i])

    /// The values of a column of that type, or an empty array where there is no such column: a table's schema is known to the code that reads it.
    let ints (name: string) (t: Table) : int64[] = (match column name t with Some(Ints a) -> a | _ -> [||])
    let floats (name: string) (t: Table) : float[] =
        match column name t with
        | Some(Floats a) -> a
        | Some(Ints a) -> a |> Array.map float
        | _ -> [||]
    let texts (name: string) (t: Table) : string[] = (match column name t with Some(Texts a) -> a | _ -> [||])
    let bools (name: string) (t: Table) : bool[] = (match column name t with Some(Bools a) -> a | _ -> [||])

    /// A table from named columns: every column the same length, every name there and once.
    let make (named: (string * Column) list) : Result<Table, string> =
        let names = named |> List.map fst |> Array.ofList
        let cols = named |> List.map snd |> Array.ofList
        let n = if cols.Length = 0 then 0 else Column.length cols.[0]
        match names |> Array.tryFind (fun x -> x = "") with
        | Some _ -> Error "a column has no name"
        | None ->
            match names |> Array.tryFind (fun x -> (names |> Array.filter (fun y -> y = x)).Length > 1) with
            | Some dup -> Error("the column " + dup + " is there twice")
            | None ->
                match named |> List.tryFind (fun (_, c) -> Column.length c <> n) with
                | Some(bad, c) -> Error("the column " + bad + " has " + string (Column.length c) + " rows, the first has " + string n)
                | None -> Ok { Names = names; Columns = cols; Count = n }

    /// The rows at `rows`, in that order.
    let take (rows: int[]) (t: Table) : Table = { t with Columns = t.Columns |> Array.map (Column.take rows); Count = rows.Length }

    /// `count` rows from `start` (fewer at the end of the table): a page.
    let slice (start: int) (count: int) (t: Table) : Table =
        let s = max 0 (min t.Count start)
        let n = max 0 (min (t.Count - s) count)
        take (Array.init n (fun i -> s + i)) t

    /// The rows for which `keep` says yes, in their order.  `keep` is given the place of the row; the columns are read with `ints`, `texts` ... once, outside it.
    let filter (keep: int -> bool) (t: Table) : Table = take [| for i in 0 .. t.Count - 1 do if keep i then yield i |] t

    let private find (name: string) (t: Table) : Result<int, string> =
        match index name t with
        | Some i -> Ok i
        | None -> Error("there is no column " + name)

    /// The columns of `wanted`, in that order.
    let select (wanted: string list) (t: Table) : Result<Table, string> =
        let rec go (rest: string list) (acc: (string * Column) list) : Result<(string * Column) list, string> =
            match rest with
            | [] -> Ok(List.rev acc)
            | n :: more ->
                match find n t with
                | Ok i -> go more ((n, t.Columns.[i]) :: acc)
                | Error e -> Error e
        match go wanted [] with
        | Ok named -> Ok { Names = named |> List.map fst |> Array.ofList; Columns = named |> List.map snd |> Array.ofList; Count = t.Count }
        | Error e -> Error e

    /// The table with one more column (or another one in the place of a column of that name).
    let add (name: string) (c: Column) (t: Table) : Result<Table, string> =
        if Column.length c <> t.Count && t.Columns.Length > 0 then Error("the column " + name + " has " + string (Column.length c) + " rows, the table " + string t.Count)
        else
            match index name t with
            | Some i ->
                let cols = Array.copy t.Columns
                cols.[i] <- c
                Ok { t with Columns = cols }
            | None -> Ok { Names = Array.append t.Names [| name |]; Columns = Array.append t.Columns [| c |]; Count = (if t.Columns.Length = 0 then Column.length c else t.Count) }

    /// The table in the order of `keys` (a column and its direction; the first decides, the next ones where it ties).  Stable: rows that tie on every key keep their order.
    let sortBy (keys: (string * Order) list) (t: Table) : Result<Table, string> =
        let rec resolve (rest: (string * Order) list) (acc: (Column * bool) list) : Result<(Column * bool) list, string> =
            match rest with
            | [] -> Ok(List.rev acc)
            | (n, o) :: more ->
                match find n t with
                | Ok i -> resolve more ((t.Columns.[i], (o = Desc)) :: acc)
                | Error e -> Error e
        match resolve keys [] with
        | Error e -> Error e
        | Ok cols ->
            let cols = Array.ofList cols
            let order = Array.init t.Count id
            let cmp (x: int) (y: int) : int =
                let mutable r = 0
                let mutable k = 0
                while r = 0 && k < cols.Length do
                    let (c, desc) = cols.[k]
                    let d = Column.compareAt c x y
                    r <- (if desc then -d else d)
                    k <- k + 1
                if r <> 0 then r else compare x y
            Ok(take (Array.sortWith cmp order) t)

    /// The rows of a data view, as their places in `t`: those that `keep` accepts, in the order of `sort` (a column and whether it goes up) and then of the `ties` columns, all of it turned round
    /// when the sort goes down; with no sort the `ties` columns decide, going up.  What an application's list does between its table and its screen: the same few lines for customers, orders,
    /// anything, so they are here.  A column that is not in the table is an `Error`.
    let view (keep: int -> bool) (sort: (string * bool) option) (ties: string list) (t: Table) : Result<int[], string> =
        let kept = [| for i in 0 .. t.Count - 1 do if keep i then yield i |]
        let direction (up: bool) : Order = if up then Asc else Desc
        let keys =
            match sort with
            | Some(column, up) -> (column :: ties) |> List.map (fun n -> n, direction up)
            | None -> ties |> List.map (fun n -> n, Asc)
        take kept t
        |> add "~row" (Ints(kept |> Array.map int64))
        |> Result.bind (sortBy keys)
        |> Result.map (fun sorted -> ints "~row" sorted |> Array.map int)

    /// One row for each distinct value of the `keys` columns, in the order the values first appear; the key columns, then one column for each aggregate, named as given.
    let groupBy (keys: string list) (aggs: (string * Reduce) list) (t: Table) : Result<Table, string> =
        let rec resolve (rest: string list) (acc: int list) : Result<int[], string> =
            match rest with
            | [] -> Ok(Array.ofList (List.rev acc))
            | n :: more -> (match find n t with Ok i -> resolve more (i :: acc) | Error e -> Error e)
        let aggColumn (a: Reduce) : Result<int, string> =
            match a with
            | Reduce.Count -> Ok -1
            | Reduce.Sum c | Reduce.Min c | Reduce.Max c | Reduce.Mean c -> find c t
        let rec resolveAggs (rest: (string * Reduce) list) (acc: int list) : Result<int[], string> =
            match rest with
            | [] -> Ok(Array.ofList (List.rev acc))
            | (_, a) :: more -> (match aggColumn a with Ok i -> resolveAggs more (i :: acc) | Error e -> Error e)
        match resolve keys [], resolveAggs aggs [] with
        | Error e, _ | _, Error e -> Error e
        | Ok keyIdx, Ok aggIdx ->
            // a sum or a mean needs a number
            let notNumeric =
                aggs |> List.mapi (fun k (name, a) -> k, name, a)
                |> List.tryFind (fun (k, _, a) -> (match a with Reduce.Sum _ | Reduce.Mean _ -> (match t.Columns.[aggIdx.[k]] with Ints _ | Floats _ -> false | _ -> true) | _ -> false))
            match notNumeric with
            | Some(_, name, _) -> Error("the aggregate " + name + " needs a column of numbers")
            | None ->
                let keyCols = keyIdx |> Array.map (fun i -> t.Columns.[i])
                let groupOf = Array.zeroCreate<int> t.Count
                let firstRow = ResizeArray<int>()
                let seen = Dictionary<string, int>()
                for r in 0 .. t.Count - 1 do
                    let k = Column.keyAt keyCols r
                    match seen.TryGetValue k with
                    | true, g -> groupOf.[r] <- g
                    | _ ->
                        let g = firstRow.Count
                        seen.[k] <- g
                        firstRow.Add r
                        groupOf.[r] <- g
                let groups = firstRow.Count
                let keyOut = keyIdx |> Array.mapi (fun j i -> t.Names.[i], Column.take (firstRow.ToArray()) t.Columns.[i])
                let reduce (name: string, a: Reduce) (k: int) : string * Column =
                    match a with
                    | Reduce.Count ->
                        let n = Array.zeroCreate<int64> groups
                        for r in 0 .. t.Count - 1 do n.[groupOf.[r]] <- n.[groupOf.[r]] + 1L
                        name, Ints n
                    | Reduce.Sum _ | Reduce.Mean _ ->
                        let col = t.Columns.[aggIdx.[k]]
                        let sums = Array.zeroCreate<float> groups
                        let isums = Array.zeroCreate<int64> groups
                        let sizes = Array.zeroCreate<int> groups
                        for r in 0 .. t.Count - 1 do
                            let g = groupOf.[r]
                            sizes.[g] <- sizes.[g] + 1
                            match col with
                            | Ints v -> isums.[g] <- isums.[g] + v.[r]; sums.[g] <- sums.[g] + float v.[r]
                            | Floats v -> sums.[g] <- sums.[g] + v.[r]
                            | _ -> ()
                        (match a, col with
                         | Reduce.Sum _, Ints _ -> name, Ints isums
                         | Reduce.Sum _, _ -> name, Floats sums
                         | _ -> name, Floats(Array.init groups (fun g -> sums.[g] / float sizes.[g])))
                    | Reduce.Min _ | Reduce.Max _ ->
                        let col = t.Columns.[aggIdx.[k]]
                        let best = Array.create groups -1
                        let wantLess = (match a with Reduce.Min _ -> true | _ -> false)
                        for r in 0 .. t.Count - 1 do
                            let g = groupOf.[r]
                            if best.[g] < 0 then best.[g] <- r
                            else
                                let d = Column.compareAt col r best.[g]
                                if (wantLess && d < 0) || (not wantLess && d > 0) then best.[g] <- r
                        name, Column.take best col
                let aggOut = aggs |> List.mapi (fun k na -> reduce na k)
                make (List.ofArray keyOut @ aggOut)

    /// The rows of `t` joined with the rows of `right` that have the same value in the key columns (`leftKey` of `t`, `rightKey` of `right`: of one type).  The result has the columns of `t`, then those
    /// of `right` but its key; a column of `right` whose name `t` already has is called `right.` and its name.  A left row with several partners is there once for each, in the order of `right`.
    let join (kind: JoinKind) (leftKey: string) (rightKey: string) (right: Table) (t: Table) : Result<Table, string> =
        match find leftKey t, find rightKey right with
        | Error e, _ | _, Error e -> Error e
        | Ok li, Ok ri ->
            if Column.kind t.Columns.[li] <> Column.kind right.Columns.[ri] then Error("the keys " + leftKey + " and " + rightKey + " are not of one type")
            else
                let lkey = [| t.Columns.[li] |]
                let rkey = [| right.Columns.[ri] |]
                let byKey = Dictionary<string, ResizeArray<int>>()
                for r in 0 .. right.Count - 1 do
                    let k = Column.keyAt rkey r
                    match byKey.TryGetValue k with
                    | true, rows -> rows.Add r
                    | _ ->
                        let rows = ResizeArray<int>()
                        rows.Add r
                        byKey.[k] <- rows
                let leftRows = ResizeArray<int>()
                let rightRows = ResizeArray<int>()           // -1: no partner
                for l in 0 .. t.Count - 1 do
                    match byKey.TryGetValue(Column.keyAt lkey l) with
                    | true, rows -> for r in rows do (leftRows.Add l; rightRows.Add r)
                    | _ -> if kind = Left then (leftRows.Add l; rightRows.Add -1)
                let lr = leftRows.ToArray()
                let rr = rightRows.ToArray()
                let leftOut = t.Names |> Array.mapi (fun i n -> n, Column.take lr t.Columns.[i]) |> List.ofArray
                let rightOut =
                    [ for i in 0 .. right.Names.Length - 1 do
                        if i <> ri then
                            let name = if Array.contains right.Names.[i] t.Names then "right." + right.Names.[i] else right.Names.[i]
                            let c = right.Columns.[i]
                            // the rows without a partner read the zero of the type
                            let taken = Column.take (rr |> Array.map (fun r -> max r 0)) c
                            let zero = Column.zeros rr.Length c
                            let merged =
                                match taken, zero with
                                | Ints a, Ints z -> Ints(Array.init rr.Length (fun k -> if rr.[k] < 0 then z.[k] else a.[k]))
                                | Floats a, Floats z -> Floats(Array.init rr.Length (fun k -> if rr.[k] < 0 then z.[k] else a.[k]))
                                | Texts a, Texts z -> Texts(Array.init rr.Length (fun k -> if rr.[k] < 0 then z.[k] else a.[k]))
                                | Bools a, Bools z -> Bools(Array.init rr.Length (fun k -> if rr.[k] < 0 then z.[k] else a.[k]))
                                | other, _ -> other
                            yield name, merged ]
                make (leftOut @ rightOut)

    /// The hierarchy of the `levels` columns (the outermost first) and the value of every leaf: the sum of `value` over its rows, the number of rows without one.  The leaves are in the
    /// order of the levels.
    let hierarchy (levels: string list) (value: string option) (t: Table) : Result<Hierarchy * float[], string> =
        if levels.IsEmpty then Error "a hierarchy needs a level"
        else
            let reduce = match value with Some v -> Reduce.Sum v | None -> Reduce.Count
            groupBy levels [ "~value", reduce ] t
            |> Result.bind (sortBy (levels |> List.map (fun l -> l, Asc)))
            |> Result.map (fun g ->
                let cols = levels |> List.map (fun l -> (column l g).Value) |> Array.ofList
                Hierarchy.ofPaths (Array.init g.Count (fun r -> cols |> Array.map (fun c -> Column.text c r))), floats "~value" g)

    /// The rows of the table as text, header first: `Csv.write` turns them into a file.
    let toRecords (t: Table) : string[][] =
        Array.append [| t.Names |] (Array.init t.Count (fun r -> t.Columns |> Array.map (fun c -> Column.text c r)))

    let toCsv (t: Table) : string = Csv.write (toRecords t)

    let private parseInt (s: string) : int64 option =
        let mutable v = 0L
        if s <> "" && Int64.TryParse(s, NumberStyles.AllowLeadingSign, CultureInfo.InvariantCulture, &v) then Some v else None

    let private parseFloat (s: string) : float option =
        let mutable v = 0.0
        if s <> "" && Double.TryParse(s, NumberStyles.Float, CultureInfo.InvariantCulture, &v) then Some v else None

    let private parseBool (s: string) : bool option =
        match s.ToLowerInvariant() with
        | "true" -> Some true
        | "false" -> Some false
        | _ -> None

    /// A table from records, the first one the names.  A column of whole numbers is `Ints`, of numbers `Floats`, of true and false `Bools`, anything else (and a column with no rows) `Texts`.
    let ofRecords (records: string[][]) : Result<Table, string> =
        if records.Length = 0 then Ok empty
        else
            let header = records.[0]
            match records |> Array.tryFindIndex (fun r -> r.Length <> header.Length) with
            | Some k -> Error("record " + string (k + 1) + " has " + string records.[k].Length + " fields, the header " + string header.Length)
            | None ->
                let rows = records.Length - 1
                let typed (j: int) : Column =
                    let cells = Array.init rows (fun r -> records.[r + 1].[j])
                    if rows = 0 then Texts cells
                    elif cells |> Array.forall (fun s -> (parseInt s).IsSome) then Ints(cells |> Array.map (fun s -> (parseInt s).Value))
                    elif cells |> Array.forall (fun s -> (parseFloat s).IsSome) then Floats(cells |> Array.map (fun s -> (parseFloat s).Value))
                    elif cells |> Array.forall (fun s -> (parseBool s).IsSome) then Bools(cells |> Array.map (fun s -> (parseBool s).Value))
                    else Texts cells
                make [ for j in 0 .. header.Length - 1 -> header.[j], typed j ]

    let ofCsv (text: string) : Result<Table, string> =
        match Csv.parse text with
        | Ok records -> ofRecords records
        | Error e -> Error e
