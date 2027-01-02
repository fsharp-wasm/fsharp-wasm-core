/// What an editor offers for each kind of element, as data: the fields of a kind, each with its label, what kind of control sets it and a line of help.  One table gives the inspector of an editor, the defaults of a new
/// element and the check of a file; the table is the application's (the newsletter's blocks, the widget editor's `ui.*` kinds), the shape is shared (fsharp-wasm-ide docs/editor-base.md).
module FSharp.Wasm.Info.Schema

open FSharp.Wasm.Graph

/// What sets a field.
type Input =
    /// one line of text
    | Line
    /// text of several lines
    | Area
    /// one of these: the value that is kept and the text that is shown
    | Choice of (string * string) list
    /// a whole number between two limits, with the unit that is shown after it
    | Range of lo: int * hi: int * suffix: string
    /// on or off
    | Flag

/// A field of a kind: its key in `Element.Props`, what it is called, what sets it, and a line that tells a person what to put there (may be empty).
type FieldSpec = { Key: string; Label: string; Input: Input; Help: string }

/// A kind of element: its name in `Element.Kind`, what it is called, its fields in the order an inspector shows them, and what a new one has (a property that the fields do not give a default for is left out).
type KindSpec = { Kind: string; Label: string; Fields: FieldSpec list; Defaults: (string * Atom) list }

let field (key: string) (label: string) (input: Input) (help: string) : FieldSpec = { Key = key; Label = label; Input = input; Help = help }

let kind (name: string) (label: string) (fields: FieldSpec list) (defaults: (string * Atom) list) : KindSpec =
    { Kind = name; Label = label; Fields = fields; Defaults = defaults }

/// The spec of a kind, or nothing when the table has no such kind.
let find (table: KindSpec list) (name: string) : KindSpec option = table |> List.tryFind (fun k -> k.Kind = name)

/// The fields that an inspector offers for a kind (none for a kind that is not in the table).
let fieldsOf (table: KindSpec list) (name: string) : FieldSpec list =
    match find table name with
    | Some k -> k.Fields
    | None -> []

/// A new element of a kind, with what the table says it has.
let blank (table: KindSpec list) (name: string) : Element =
    match find table name with
    | Some k -> Element.leaf k.Kind k.Defaults
    | None -> Element.leaf name []

/// The value a choice shows for a kept value, when it is one of its options.
let choiceLabel (options: (string * string) list) (value: string) : string option =
    options |> List.tryFind (fun (v, _) -> v = value) |> Option.map snd

/// What is wrong with a property for a field, in words, or nothing when it is fine: a choice holds one of its values, a range a whole number between its limits, a flag a boolean.  (A line and an area hold any text.)
let problem (spec: FieldSpec) (value: Atom) : string option =
    match spec.Input, value with
    | _, Nil -> None
    | (Line | Area), Atom.Text _ -> None
    | Choice options, Atom.Text v -> if options |> List.exists (fun (k, _) -> k = v) then None else Some(spec.Label + ": \"" + v + "\" is not one of the choices")
    | Range(lo, hi, _), Num n ->
        if n <> floor n then Some(spec.Label + ": not a whole number")
        elif n < float lo || n > float hi then Some(spec.Label + ": " + string (int n) + " is outside " + string lo + " to " + string hi)
        else None
    | Flag, Bool _ -> None
    | _ -> Some(spec.Label + ": the wrong kind of value")
