/// An element as JSON and back: `{ "kind": …, "props": { name: value … }, "kids": [ … ] }`.  It is the text form of the element tree that an editor saves (the widget editor's page, the newsletter's issue): a
/// second format had the same need, so it lives here and not in either (fsharp-wasm-ide docs/editor-base.md).  `Origin` is where an element was read from and no part of its content: it is not written.
/// A property is a number, a text, a boolean or a reference (`{ "ref": n }`); anything else reads as no property.
module FSharp.Wasm.Info.ElementJson

open FSharp.Wasm.Data
open FSharp.Wasm.Graph

let private atomToJson (a: Atom) : Json =
    match a with
    | Nil -> JNull
    | Bool b -> JBool b
    | Num n -> JNum n
    | Atom.Text t -> JStr t
    | Ref k -> JObj [ "ref", JNum(float k) ]

let private atomOfJson (j: Json) : Atom =
    match j with
    | JBool b -> Bool b
    | JNum n -> Num n
    | JStr t -> Atom.Text t
    | JObj [ "ref", JNum k ] -> Ref(int k)
    | _ -> Nil

/// The element as JSON: its kind, its properties (in the order the element holds them) and its children.
let rec toJson (e: Element) : Json =
    JObj [ "kind", JStr e.Kind
           "props", JObj(e.Props |> List.map (fun (name, v) -> name, atomToJson v))
           "kids", JArr(e.Kids |> List.map toJson) ]

/// The element that JSON says (a missing kind is the empty kind, missing properties and children are none).
let rec ofJson (j: Json) : Element =
    let props =
        match Json.field "props" j with
        | Some(JObj members) -> members |> List.map (fun (name, v) -> name, atomOfJson v)
        | _ -> []
    Element.node (Json.stringOr "kind" "" j) props (Json.listOf "kids" j |> List.map ofJson)
