/// The records of one moment, what they are called and numbered, and their values as a person writes and reads them.
namespace FSharp.Wasm.Registers

open System
open FSharp.Wasm.Data
open FSharp.Wasm.Graph

/// A record: a node of a document, its register the node's kind, a column a field of the node.
type Rec<'s> = { Id: int; Sheet: 's; Values: Map<string, Atom> }

module Rec =
    let get (key: string) (r: Rec<'s>) : Atom =
        match Map.tryFind key r.Values with
        | Some a -> a
        | None -> Nil

    let text (key: string) (r: Rec<'s>) : string = match get key r with Atom.Text s -> s | _ -> ""
    let num (key: string) (r: Rec<'s>) : float = match get key r with Num n -> n | _ -> 0.0
    /// An amount in minor units.
    let money (key: string) (r: Rec<'s>) : int64 = int64 (num key r)
    let day (key: string) (r: Rec<'s>) : int option = match get key r with Num n -> Some(int n) | _ -> None
    let flag (key: string) (r: Rec<'s>) : bool = get key r = Bool true
    let link (key: string) (r: Rec<'s>) : int option = match get key r with Ref id -> Some id | _ -> None
    let code (r: Rec<'s>) : string = text "code" r

    let holds (conditions: Condition list) (r: Rec<'s>) : bool =
        conditions
        |> List.forall (fun c ->
            match c with
            | Is(field, values) -> List.contains (Atom.toText (get field r)) values
            | IsNot(field, values) -> not (List.contains (Atom.toText (get field r)) values))

/// Records by node and by register (in the order they were made), with the schema they are read by.
type Index<'s, 'c when 's: comparison> =
    { Schema: Schema<'s, 'c>
      ById: Map<int, Rec<'s>>
      BySheet: Map<'s, Rec<'s> list> }

module Index =
    let ofRecords (schema: Schema<'s, 'c>) (records: Rec<'s> list) : Index<'s, 'c> =
        { Schema = schema
          ById = records |> List.map (fun r -> r.Id, r) |> Map.ofList
          BySheet = records |> List.groupBy (fun r -> r.Sheet) |> Map.ofList }

    let empty (schema: Schema<'s, 'c>) : Index<'s, 'c> = ofRecords schema []

    let ofSheet (sheet: 's) (i: Index<'s, 'c>) : Rec<'s> list = Map.tryFind sheet i.BySheet |> Option.defaultValue []
    let tryFind (id: int) (i: Index<'s, 'c>) : Rec<'s> option = Map.tryFind id i.ById
    let follow (key: string) (r: Rec<'s>) (i: Index<'s, 'c>) : Rec<'s> option = Rec.link key r |> Option.bind (fun id -> tryFind id i)

    /// What a record is called: its naming fields, a link by the name of what it names; its code when they say nothing.
    let rec name (i: Index<'s, 'c>) (r: Rec<'s>) : string =
        let register = Schema.def r.Sheet i.Schema
        let part (key: string) =
            match Rec.get key r with
            | Atom.Text s -> s
            | Ref id -> (match tryFind id i with Some other when other.Id <> r.Id -> name i other | _ -> "(removed)")
            | Num n -> (match Schema.field r.Sheet key i.Schema with Some { Kind = Date } -> Dates.iso (int n) | _ -> Atom.toText (Num n))
            | _ -> ""
        match String.concat register.Separator (register.Name |> List.map part |> List.filter (fun s -> s <> "")) with
        | "" -> Rec.code r
        | s -> s

    /// The records that name `id` in a link field, with the field.
    let linking (id: int) (i: Index<'s, 'c>) : (Rec<'s> * Field<'s>) list =
        [ for d in Schema.lists i.Schema do
            let links = d.Fields |> List.filter (fun f -> match f.Kind with Link _ -> true | _ -> false)
            if not links.IsEmpty then
                for r in ofSheet d.Sheet i do
                    match links |> List.tryFind (fun f -> Rec.link f.Key r = Some id) with
                    | Some f -> yield r, f
                    | None -> () ]

    /// The next code of a register: "ADM-2027-004".
    let nextCode (i: Index<'s, 'c>) (sheet: 's) (year: int) : string =
        let d = Schema.def sheet i.Schema
        let stem = d.Prefix + "-" + (if d.Yearly then string year + "-" else "")
        let last =
            ofSheet sheet i
            |> List.fold (fun most r ->
                let code = Rec.code r
                if code.StartsWith stem then max most (Numbers.parseInt (code.Substring stem.Length) |> Option.defaultValue 0) else most) 0
        let n = string (last + 1)
        stem + (if n.Length < d.Digits then String('0', d.Digits - n.Length) + n else n)

/// Values as a person writes and reads them.
module Value =
    /// The longest text a field holds.
    [<Literal>]
    let Longest = 2000

    /// Minor units as the text of a field: "1250.50" for two digits.
    let private amountText (digits: int) (minor: int64) : string =
        let mutable unit = 1L
        for _ in 1 .. digits do unit <- unit * 10L
        let a = abs minor
        let fraction = if digits = 0 then "" else "." + (string (a % unit)).PadLeft(digits, '0')
        (if minor < 0L then "-" else "") + string (a / unit) + fraction

    /// The text a field is edited as.
    let edit (i: Index<'s, 'c>) (f: Field<'s>) (r: Rec<'s>) : string =
        match f.Kind, Rec.get f.Key r with
        | Flag, Nil -> "No"
        | _, Nil -> ""
        | Amount, Num n -> amountText i.Schema.Currency.Digits (int64 n)
        | Date, Num n -> Dates.iso (int n)
        | Flag, Bool b -> if b then "Yes" else "No"
        | Link _, Ref id -> (match Index.tryFind id i with Some other -> Index.name i other | None -> "(removed)")
        | _, a -> Atom.toText a

    /// What a typed text means for a field; "" empties it.  A link is picked, not typed.
    let parse (currency: Currency) (f: Field<'s>) (text: string) : Result<Atom, string> =
        let t = text.Trim()
        if t = "" then (if f.Required then Error(f.Label + " is needed") else Ok Nil)
        elif t.Length > Longest then Error "Too long"
        else
            match f.Kind with
            | Number ->
                match Numbers.parseFloat (t.Replace(",", "")) with
                | Some n when Numbers.isFinite n -> Ok(Num n)
                | _ -> Error "Not a number"
            | Amount ->
                match Money.parse currency t with
                | Some m -> Ok(Num(float m.Minor))
                | None -> Error "An amount like 1,250.50"
            | Date ->
                match Dates.tryParse t with
                | Some day -> Ok(Num(float day))
                | None -> Error "A date like 2027-01-11"
            | Flag -> Ok(Bool(t = "Yes"))
            | Choice options -> if List.contains t options then Ok(Atom.Text t) else Error "Not one of the choices"
            | Line | Code -> Ok(Atom.Text t)
            | Link _ -> Error "Pick a record"
