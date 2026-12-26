namespace FSharp.Wasm.Persist

open FSharp.Wasm.Data

/// A JSON value that is held and changed: arrays are a `Vec`, objects a `StrMap`.  A write gives a new value and shares all it did not touch, so keeping the older one costs the path that
/// was written, and `diff` of the two looks only along that path.  `Data.Json` is the value that is parsed and written (a message); this is the same value kept (a state, a document of an
/// API, its history).  The document of an application, with stamps, patches and undo per person, is `Graph.Doc` (docs/data-layer.md), not this.
[<RequireQualifiedAccess; NoComparison>]
type JsonTree =
    | Null
    | Bool of bool
    | Num of float
    | Str of string
    | Arr of Vec<JsonTree>
    | Obj of StrMap<JsonTree>

/// Places are JSON Pointers (RFC 6901): "" is the whole value, "/items/0/price" a member of an element of a member; "~1" stands for "/" and "~0" for "~" in a key.
module JsonTree =

    let rec ofJson (j: Json) : JsonTree =
        match j with
        | JNull -> JsonTree.Null
        | JBool b -> JsonTree.Bool b
        | JNum n -> JsonTree.Num n
        | JStr s -> JsonTree.Str s
        | JArr items -> JsonTree.Arr(items |> List.map ofJson |> Array.ofList |> Vec.ofArray)
        // the last of two equal keys wins, as for every reader of JSON
        | JObj fields -> JsonTree.Obj(fields |> List.fold (fun m (k, v) -> StrMap.add k (ofJson v) m) StrMap.empty)

    /// The members of an object come by key, so equal trees are written as equal text (what a signature or a hash needs).
    let rec toJson (t: JsonTree) : Json =
        match t with
        | JsonTree.Null -> JNull
        | JsonTree.Bool b -> JBool b
        | JsonTree.Num n -> JNum n
        | JsonTree.Str s -> JStr s
        | JsonTree.Arr items -> JArr(Vec.toList items |> List.map toJson)
        | JsonTree.Obj members -> JObj(StrMap.toList members |> List.map (fun (k, v) -> k, toJson v))

    let parse (text: string) : Result<JsonTree, string> = Json.parse text |> Result.map ofJson

    let stringify (t: JsonTree) : string = Json.stringify (toJson t)

    // ───────────────────────────── places ─────────────────────────────
    /// The keys of a pointer; an error for a text that is none.
    let keys (pointer: string) : Result<string list, string> =
        if pointer = "" then Ok []
        elif pointer.[0] <> '/' then Error("a pointer starts with '/': " + pointer)
        else Ok(pointer.Substring(1).Split('/') |> Array.map (fun k -> k.Replace("~1", "/").Replace("~0", "~")) |> List.ofArray)

    /// The pointer of a key below a pointer.
    let below (pointer: string) (key: string) : string = pointer + "/" + key.Replace("~", "~0").Replace("/", "~1")

    /// An index of an array as a pointer writes it: digits, no sign, no leading zero.
    let private index (key: string) : int option =
        if key = "" || (key.Length > 1 && key.[0] = '0') || key.[0] = '-' then None else Numbers.parseInt key

    let private child (key: string) (t: JsonTree) : JsonTree option =
        match t with
        | JsonTree.Obj members -> StrMap.tryFind key members
        | JsonTree.Arr items -> index key |> Option.bind (fun i -> Vec.tryGet i items)
        | _ -> None

    let tryFind (pointer: string) (t: JsonTree) : JsonTree option =
        match keys pointer with
        | Ok path -> path |> List.fold (fun node key -> node |> Option.bind (child key)) (Some t)
        | Error _ -> None

    // ───────────────────────────── writing ─────────────────────────────
    /// `edit` on what holds the last key of the path; every container on the way is made anew, all else is shared.
    let rec private at (path: string list) (edit: string -> JsonTree -> Result<JsonTree, string>) (t: JsonTree) : Result<JsonTree, string> =
        match path with
        | [] -> Error "the pointer names no member"
        | [ key ] -> edit key t
        | key :: rest ->
            match child key t with
            | None -> Error("there is nothing at " + key)
            | Some inner ->
                at rest edit inner
                |> Result.map (fun written ->
                    match t with
                    | JsonTree.Obj members -> JsonTree.Obj(StrMap.add key written members)
                    | JsonTree.Arr items -> JsonTree.Arr(Vec.set (Option.get (index key)) written items)
                    | other -> other)

    /// The value with `v` at the pointer: a member of an object is added or replaced, an element of an array is replaced; "-" or the length appends.  What holds it has to be there.
    let set (pointer: string) (v: JsonTree) (t: JsonTree) : Result<JsonTree, string> =
        let write (key: string) (holder: JsonTree) =
            match holder with
            | JsonTree.Obj members -> Ok(JsonTree.Obj(StrMap.add key v members))
            | JsonTree.Arr items ->
                match (if key = "-" then Some(Vec.length items) else index key) with
                | Some i when i < Vec.length items -> Ok(JsonTree.Arr(Vec.set i v items))
                | Some i when i = Vec.length items -> Ok(JsonTree.Arr(Vec.push v items))
                | _ -> Error("no place " + key + " in this array")
            | _ -> Error("nothing can be put into a value that is no object or array: " + key)
        match keys pointer with
        | Error e -> Error e
        | Ok [] -> Ok v
        | Ok path -> at path write t

    /// The value without what is at the pointer.  An element taken out of the middle of an array moves those after it (the array is built anew).
    let remove (pointer: string) (t: JsonTree) : Result<JsonTree, string> =
        let drop (key: string) (holder: JsonTree) =
            match holder with
            | JsonTree.Obj members when StrMap.containsKey key members -> Ok(JsonTree.Obj(StrMap.remove key members))
            | JsonTree.Arr items ->
                match index key with
                | Some i when i = Vec.length items - 1 -> Ok(JsonTree.Arr(Vec.pop items))
                | Some i when i < Vec.length items ->
                    let all = Vec.toArray items
                    Ok(JsonTree.Arr(Vec.ofArray (Array.append (Array.sub all 0 i) (Array.sub all (i + 1) (all.Length - i - 1)))))
                | _ -> Error("there is nothing at " + key)
            | _ -> Error("there is nothing at " + key)
        keys pointer |> Result.bind (fun path -> at path drop t)

    /// JSON Merge Patch (RFC 7386), the body of an HTTP PATCH: the members of an object are merged, `null` takes one out, any other value replaces.
    let rec merge (patch: JsonTree) (target: JsonTree) : JsonTree =
        match patch with
        | JsonTree.Obj changes ->
            let start = match target with JsonTree.Obj members -> members | _ -> StrMap.empty
            JsonTree.Obj(
                StrMap.fold
                    (fun members key change ->
                        match change with
                        | JsonTree.Null -> StrMap.remove key members
                        | _ -> StrMap.add key (merge change (StrMap.tryFind key members |> Option.defaultValue JsonTree.Null)) members)
                    start
                    changes)
        | other -> other

    // ───────────────────────────── comparing two versions ─────────────────────────────
    let private same (a: JsonTree) (b: JsonTree) : bool = obj.ReferenceEquals(a, b)

    /// The places at which two versions differ, each with what was there and what is there, as deep as both are containers of the same kind.  What both share is not looked into.
    let diff (older: JsonTree) (newer: JsonTree) : (string * Diff<JsonTree>) list =
        let rec walk (pointer: string) (a: JsonTree) (b: JsonTree) : (string * Diff<JsonTree>) list =
            if same a b then []
            else
                match a, b with
                | JsonTree.Obj x, JsonTree.Obj y ->
                    StrMap.diff same x y
                    |> List.collect (fun (key, change) ->
                        match change with
                        | Changed(v, w) -> walk (below pointer key) v w
                        | only -> [ below pointer key, only ])
                | JsonTree.Arr x, JsonTree.Arr y ->
                    Vec.changed same x y
                    |> List.collect (fun i ->
                        let place = below pointer (string i)
                        match Vec.tryGet i x, Vec.tryGet i y with
                        | Some v, Some w -> walk place v w
                        | Some v, None -> [ place, Removed v ]
                        | None, Some w -> [ place, Added w ]
                        | None, None -> [])
                | _ -> if a = b then [] else [ pointer, Changed(a, b) ]
        walk "" older newer
