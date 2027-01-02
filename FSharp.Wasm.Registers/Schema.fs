/// The registers of an application as data.  's is the application's union of registers, 'c what a register is sealed with (a compartment of `FSharp.Wasm.Accounts`; unit
/// where nothing is sealed).  A new column is a line of the application, not code here.
namespace FSharp.Wasm.Registers

open FSharp.Wasm.Data
open FSharp.Wasm.Icons

type Kind<'s> =
    | Line
    | Number
    | Amount
    | Date
    | Flag
    | Choice of options: string list
    | Link of 's
    /// the running code of a record ("STU-2027-0001"): given once, never typed
    | Code

type Field<'s> =
    { Key: string
      Label: string
      Kind: Kind<'s>
      /// a column of the table (the form has every field)
      InTable: bool
      Required: bool
      /// a section of the form begins at this field, under this heading; "" none
      Heading: string }

/// Which records a derived column or a pivot reads: the value of a field, as text, is one of these (or none of them).
type Condition =
    | Is of field: string * values: string list
    | IsNot of field: string * values: string list

/// A derived column: what the records of `From` that name a record in their field `By` count, or add up in their field `Sum`.
type Rollup<'s> =
    { Key: string
      Label: string
      From: 's
      By: string
      Sum: string option
      When: Condition list }

/// How the records of a register stand on a board: the choice field that is the column, and what a card shows.
type Board =
    { Column: string
      Caption: string list
      /// a field shown as a pill, "" none
      Tag: string
      /// a link to a person, shown as their initials, "" none
      Person: string
      /// a number field of estimated points, "" none
      Points: string }

/// How many records a register has: a list, one (the settings), or none (a page of the application that stands among the registers).
type Holds =
    | Many
    | One
    | Nothing

type Register<'s, 'c> =
    { Sheet: 's
      Key: string
      Title: string
      Group: string
      Icon: Icon
      /// of the running code; "" for records without one
      Prefix: string
      /// the code carries the year
      Yearly: bool
      Digits: int
      Fields: Field<'s> list
      /// the fields that name a record, in order, and what stands between them
      Name: string list
      Separator: string
      Rollups: Rollup<'s> list
      Board: Board option
      /// the date fields of a bar on a timeline: from, to
      Span: (string * string) option
      Compartment: 'c
      Holds: Holds }

/// The columns of a register.  Open it where the registers are declared.
module Columns =
    let private field (kind: Kind<'s>) (key: string) (label: string) : Field<'s> = { Key = key; Label = label; Kind = kind; InTable = true; Required = false; Heading = "" }
    let line key label : Field<'s> = field Line key label
    let number key label : Field<'s> = field Number key label
    let amount key label : Field<'s> = field Amount key label
    let date key label : Field<'s> = field Date key label
    let flag key label : Field<'s> = field Flag key label
    let choice key label (options: string list) : Field<'s> = field (Choice options) key label
    let link key label (sheet: 's) : Field<'s> = field (Link sheet) key label
    /// in the form only
    let more (f: Field<'s>) = { f with InTable = false }
    let need (f: Field<'s>) = { f with Required = true }
    /// the first field of a section of the form
    let head (heading: string) (f: Field<'s>) = { f with Heading = heading }

module Register =
    /// A register with its code column first (none for a `prefix` of "").
    let make (compartment: 'c) (sheet: 's) (key: string) (title: string) (group: string) (icon: Icon) (prefix: string) (digits: int) (name: string list) (fields: Field<'s> list) : Register<'s, 'c> =
        { Sheet = sheet
          Key = key
          Title = title
          Group = group
          Icon = icon
          Prefix = prefix
          Yearly = false
          Digits = digits
          Fields = if prefix = "" then fields else { Key = "code"; Label = "ID"; Kind = Code; InTable = true; Required = false; Heading = "" } :: fields
          Name = name
          Separator = " · "
          Rollups = []
          Board = None
          Span = None
          Compartment = compartment
          Holds = Many }

    let board (column: string) (caption: string list) (tag: string) (person: string) (points: string) (r: Register<'s, 'c>) =
        { r with Board = Some { Column = column; Caption = caption; Tag = tag; Person = person; Points = points } }

    let span (first: string) (last: string) (r: Register<'s, 'c>) = { r with Span = Some(first, last) }
    let yearly (r: Register<'s, 'c>) = { r with Yearly = true }
    let separatedBy (text: string) (r: Register<'s, 'c>) = { r with Separator = text }
    let sealedAs (compartment: 'c) (r: Register<'s, 'c>) = { r with Compartment = compartment }
    let one (r: Register<'s, 'c>) = { r with Holds = One }
    let page (r: Register<'s, 'c>) = { r with Holds = Nothing }

    let counting (key: string) (label: string) (from: 's) (by: string) (conditions: Condition list) (r: Register<'s, 'c>) =
        { r with Rollups = r.Rollups @ [ { Key = key; Label = label; From = from; By = by; Sum = None; When = conditions } ] }

    let summing (key: string) (label: string) (from: 's) (by: string) (field: string) (conditions: Condition list) (r: Register<'s, 'c>) =
        { r with Rollups = r.Rollups @ [ { Key = key; Label = label; From = from; By = by; Sum = Some field; When = conditions } ] }

/// Every register of an application, in the order of its navigation, and the currency its amounts are kept in (as whole minor units).
type Schema<'s, 'c when 's: comparison> =
    { All: Register<'s, 'c> list
      Currency: Currency
      BySheet: Map<'s, Register<'s, 'c>> }

module Schema =
    let make (currency: Currency) (registers: Register<'s, 'c> list) : Schema<'s, 'c> =
        { All = registers; Currency = currency; BySheet = registers |> List.map (fun r -> r.Sheet, r) |> Map.ofList }

    let def (sheet: 's) (s: Schema<'s, 'c>) : Register<'s, 'c> = Map.find sheet s.BySheet
    let ofKey (key: string) (s: Schema<'s, 'c>) : Register<'s, 'c> option = s.All |> List.tryFind (fun r -> r.Key = key)
    let field (sheet: 's) (key: string) (s: Schema<'s, 'c>) : Field<'s> option = (def sheet s).Fields |> List.tryFind (fun f -> f.Key = key)
    /// The registers that hold a list of records.
    let lists (s: Schema<'s, 'c>) : Register<'s, 'c> list = s.All |> List.filter (fun r -> r.Holds = Many)
