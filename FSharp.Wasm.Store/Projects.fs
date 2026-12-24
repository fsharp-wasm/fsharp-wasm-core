namespace FSharp.Wasm.Store

open FSharp.Wasm.Data

/// What the list of projects knows of one without opening it.  `Info` is a line about it (a file name, a subject) and `Size` a count in the application's own unit; `Created` and `Modified` are
/// milliseconds since 1970, 0 when not known.
type ProjectMeta =
    { Id: string
      Name: string
      Info: string
      Size: int
      Created: int64
      Modified: int64 }

/// The projects of an application, and the one that is open ("" when none is).
type Projects = { Items: ProjectMeta list; Current: string }

/// The library of projects in a store: a small index under one key and every project under its own, so that a list of a hundred is one read and opening one is one more.  Applications that share
/// a store take a `Store.prefixed` of their own.
module Projects =

    [<Literal>]
    let private Kind = "projects"

    let empty : Projects = { Items = []; Current = "" }
    let indexKey : string = "projects"
    let key (id: string) : string = "project/" + id

    /// "p<n>", n one above the largest in use: no clock, and an id is not given twice.
    let nextId (items: ProjectMeta list) : string =
        let number (m: ProjectMeta) = if m.Id.StartsWith "p" then defaultArg (Numbers.parseInt (m.Id.Substring 1)) 0 else 0
        "p" + string (1 + (items |> List.fold (fun biggest m -> max biggest (number m)) 0))

    let private taken (items: ProjectMeta list) (name: string) = items |> List.exists (fun m -> m.Name = name)

    /// `name`, or when there is a project of that name, "name 2", "name 3", …
    let numbered (name: string) (items: ProjectMeta list) : string =
        let rec pick (i: int) = if taken items (name + " " + string i) then pick (i + 1) else name + " " + string i
        if taken items name then pick 2 else name

    let find (id: string) (p: Projects) : ProjectMeta option = p.Items |> List.tryFind (fun m -> m.Id = id)

    /// Replace the project of that id, or add it in front.
    let upsert (meta: ProjectMeta) (p: Projects) : Projects =
        if p.Items |> List.exists (fun m -> m.Id = meta.Id) then { p with Items = p.Items |> List.map (fun m -> if m.Id = meta.Id then meta else m) }
        else { p with Items = meta :: p.Items }

    let remove (id: string) (p: Projects) : Projects =
        { Items = p.Items |> List.filter (fun m -> m.Id <> id); Current = if p.Current = id then "" else p.Current }

    /// Those whose name or info holds what was typed, whatever the case, the newest first.
    let visible (search: string) (p: Projects) : ProjectMeta list =
        let wanted = search.Trim().ToLower()
        p.Items
        |> List.filter (fun m -> wanted = "" || m.Name.ToLower().Contains wanted || m.Info.ToLower().Contains wanted)
        |> List.sortByDescending (fun m -> m.Modified)

    let private metaJson (m: ProjectMeta) : Json =
        JObj [ "id", JStr m.Id; "name", JStr m.Name; "info", JStr m.Info; "size", JNum(float m.Size); "created", JNum(float m.Created); "modified", JNum(float m.Modified) ]

    let private metaOf (j: Json) : ProjectMeta option =
        match Json.stringOr "id" "" j with
        | "" -> None
        | id ->
            Some
                { Id = id
                  Name = Json.stringOr "name" "" j
                  Info = Json.stringOr "info" "" j
                  Size = Json.intOr "size" 0 j
                  Created = int64 (Json.numberOr "created" 0.0 j)
                  Modified = int64 (Json.numberOr "modified" 0.0 j) }

    let encode (p: Projects) : string =
        Envelope.wrap Kind 1 (JObj [ "current", JStr p.Current; "items", JArr(List.map metaJson p.Items) ])

    /// An entry that is not a project is skipped, the rest stands.
    let decode (text: string) : Result<Projects, string> =
        Envelope.unwrap Kind 1 text
        |> Result.map (fun (_, body) -> { Items = Json.listOf "items" body |> List.choose metaOf; Current = Json.stringOr "current" "" body })

    /// The index of a store; none yet is the empty one.
    let load (store: Store) (answer: Result<Projects, string> -> unit) : unit =
        store.Load indexKey (fun r ->
            answer (
                match r with
                | Ok None -> Ok empty
                | Ok(Some text) -> decode text
                | Error e -> Error e))

    let save (store: Store) (p: Projects) (answer: Result<unit, string> -> unit) : unit = store.Save indexKey (encode p) answer
