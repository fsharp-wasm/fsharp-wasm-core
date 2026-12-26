namespace FSharp.Wasm.Api

open FSharp.Wasm.Data
open FSharp.Wasm.Persist

/// What is wrong with a value that was read, and where (a JSON Pointer; "" is the value itself).
type Issue = { At: string; Expected: string }

/// How a type of F# is a JSON value: written, read (every problem at once, each with its place) and described as a JSON Schema (2020-12, the one OpenAPI 3.1 and the tools of a model take).
/// One definition is all three, so they cannot come apart.  Nothing is found by reflection: a codec is a value, the same under .NET and as WebAssembly GC.
[<NoEquality; NoComparison>]
type Codec<'T> =
    { Write: 'T -> Json
      Read: Json -> Result<'T, Issue list>
      Schema: Json }

/// Some members of an object that stands for an 'R, read as a 'T.
[<NoEquality; NoComparison>]
type Member<'R, 'T> =
    { Put: 'R -> (string * Json) list
      Take: (string * Json) list -> Result<'T, Issue list>
      /// The name, the schema, and whether it has to be there.
      Described: (string * Json * bool) list }

/// One case of a union.
[<NoEquality; NoComparison>]
type Case<'T> =
    { Tag: string
      Schema: Json
      /// What the case writes, or None for a value of another case.
      Pick: 'T -> Json option
      Make: Json -> Result<'T, Issue list> }

module private Shape =
    let fail (expected: string) : Result<'T, Issue list> = Error [ { At = ""; Expected = expected } ]

    let typed (name: string) : Json = JObj [ "type", JStr name ]

    let inside (key: string) (issues: Issue list) : Issue list = issues |> List.map (fun i -> { i with At = JsonTree.below "" key + i.At })

    /// The required members are those that are not optional.
    let object (members: (string * Json * bool) list) : Json =
        JObj [ "type", JStr "object"
               "properties", JObj(members |> List.map (fun (name, schema, _) -> name, schema))
               "required", JArr(members |> List.choose (fun (name, _, required) -> if required then Some(JStr name) else None)) ]

    /// Every element read; the issues of all of them.
    let each (read: string -> Json -> Result<'T, Issue list>) (items: (string * Json) list) : Result<'T list, Issue list> =
        let mutable values = []
        let mutable issues = []
        for (key, item) in items do
            match read key item with
            | Ok v -> values <- v :: values
            | Error e -> issues <- issues @ inside key e
        if List.isEmpty issues then Ok(List.rev values) else Error issues

module Codec =

    let private simple (schema: Json) (expected: string) (write: 'T -> Json) (read: Json -> 'T option) : Codec<'T> =
        { Write = write
          Read = fun j -> match read j with Some v -> Ok v | None -> Shape.fail expected
          Schema = schema }

    let string : Codec<string> = simple (Shape.typed "string") "a text" JStr (function JStr s -> Some s | _ -> None)
    let bool : Codec<bool> = simple (Shape.typed "boolean") "true or false" JBool (function JBool b -> Some b | _ -> None)
    let float : Codec<float> = simple (Shape.typed "number") "a number" JNum (function JNum n -> Some n | _ -> None)

    /// A JSON number holds whole numbers exactly up to 2^53.
    let private whole (bound: float) (j: Json) : float option =
        match j with
        | JNum n when abs n <= bound && n = floor n -> Some n
        | _ -> None

    let int : Codec<int> =
        simple (JObj [ "type", JStr "integer"; "format", JStr "int32" ]) "a whole number (32 bits)" (fun n -> JNum(Operators.float n))
            (fun j -> match j with
                      | JNum n when n >= -2147483648.0 && n <= 2147483647.0 && n = floor n -> Some(Operators.int n)
                      | _ -> None)

    let int64 : Codec<int64> =
        simple (JObj [ "type", JStr "integer"; "format", JStr "int64" ]) "a whole number" (fun n -> JNum(Operators.float n))
            (fun j -> whole 9007199254740991.0 j |> Option.map Operators.int64)

    /// Any value, as it comes.
    let json : Codec<Json> = { Write = id; Read = Ok; Schema = JObj [] }

    /// Nothing: the input of a GET, the output of an answer without a body.
    let unit : Codec<unit> = { Write = (fun () -> JNull); Read = (fun _ -> Ok()); Schema = Shape.typed "null" }

    let list (item: Codec<'T>) : Codec<'T list> =
        { Write = fun xs -> JArr(List.map item.Write xs)
          Read = fun j ->
            match j with
            | JArr xs -> xs |> List.mapi (fun i x -> Operators.string i, x) |> Shape.each (fun _ x -> item.Read x)
            | _ -> Shape.fail "an array"
          Schema = JObj [ "type", JStr "array"; "items", item.Schema ] }

    let array (item: Codec<'T>) : Codec<'T[]> =
        let listed = list item
        { Write = fun xs -> listed.Write(List.ofArray xs)
          Read = fun j -> listed.Read j |> Result.map Array.ofList
          Schema = listed.Schema }

    /// An object whose keys are data: name and value, in the order they were read.
    let map (item: Codec<'T>) : Codec<(string * 'T) list> =
        { Write = fun xs -> JObj(xs |> List.map (fun (k, v) -> k, item.Write v))
          Read = fun j ->
            match j with
            | JObj fields -> fields |> Shape.each (fun key x -> item.Read x |> Result.map (fun v -> key, v))
            | _ -> Shape.fail "an object"
          Schema = JObj [ "type", JStr "object"; "additionalProperties", item.Schema ] }

    /// `null` is None.
    let nullable (item: Codec<'T>) : Codec<'T option> =
        { Write = fun v -> match v with Some x -> item.Write x | None -> JNull
          Read = fun j ->
            match j with
            | JNull -> Ok None
            | _ -> item.Read j |> Result.map Some
          Schema = JObj [ "anyOf", JArr [ item.Schema; Shape.typed "null" ] ] }

    /// A type of its own over another: `read` may refuse (the text says what was expected).
    let convert (read: 'A -> Result<'B, string>) (write: 'B -> 'A) (inner: Codec<'A>) : Codec<'B> =
        { Write = fun v -> inner.Write(write v)
          Read = fun j -> inner.Read j |> Result.bind (fun a -> match read a with Ok b -> Ok b | Error expected -> Shape.fail expected)
          Schema = inner.Schema }

    /// The same values, only those that are `valid`.
    let refine (expected: string) (valid: 'T -> bool) (inner: Codec<'T>) : Codec<'T> =
        convert (fun v -> if valid v then Ok v else Error expected) id inner

    /// A union without data as the texts that name its cases.
    let choice (names: (string * 'T) list) : Codec<'T> when 'T: equality =
        let expected = "one of " + (names |> List.map fst |> String.concat ", ")
        { Write = fun v ->
            match names |> List.tryFind (fun (_, x) -> x = v) with
            | Some(name, _) -> JStr name
            | None -> failwith ("this value has no name: it is not " + expected)
          Read = fun j ->
            match j with
            | JStr s ->
                match names |> List.tryFind (fun (name, _) -> name = s) with
                | Some(_, v) -> Ok v
                | None -> Shape.fail expected
            | _ -> Shape.fail expected
          Schema = JObj [ "type", JStr "string"; "enum", JArr(names |> List.map (fst >> JStr)) ] }

    // ───────────────────────────── objects ─────────────────────────────
    /// `record<T> { let! id = field "id" int _.Id  and! title = field "title" string _.Title  return { Id = id; Title = title } }`: the object of a record, every member read before
    /// the answer is given, so that all that is wrong is said at once.  Members that are not named are ignored (a newer sender may know more).
    type RecordBuilder<'R>() =
        member _.MergeSources(a: Member<'R, 'A>, b: Member<'R, 'B>) : Member<'R, 'A * 'B> =
            { Put = fun r -> a.Put r @ b.Put r
              Take = fun fields ->
                match a.Take fields, b.Take fields with
                | Ok x, Ok y -> Ok(x, y)
                | Error x, Error y -> Error(x @ y)
                | Error x, _ -> Error x
                | _, Error y -> Error y
              Described = a.Described @ b.Described }

        member _.BindReturn(m: Member<'R, 'A>, make: 'A -> 'R) : Codec<'R> =
            { Write = fun r -> JObj(m.Put r)
              Read = fun j ->
                match j with
                | JObj fields -> m.Take fields |> Result.map make
                | _ -> Shape.fail "an object"
              Schema = Shape.object m.Described }

    [<GeneralizableValue>]
    let record<'R> : RecordBuilder<'R> = RecordBuilder<'R>()

    let private lookup (name: string) (fields: (string * Json) list) : Json option =
        fields |> List.tryFind (fun (k, _) -> k = name) |> Option.map snd

    let private present (name: string) (codec: Codec<'T>) (value: Json) : Result<'T, Issue list> =
        codec.Read value |> Result.mapError (Shape.inside name)

    /// A member that has to be there.
    let field (name: string) (codec: Codec<'T>) (get: 'R -> 'T) : Member<'R, 'T> =
        { Put = fun r -> [ name, codec.Write(get r) ]
          Take = fun fields ->
            match lookup name fields with
            | Some v -> present name codec v
            | None -> Error(Shape.inside name [ { At = ""; Expected = "a value" } ])
          Described = [ name, codec.Schema, true ] }

    /// A member that may be left out or be `null`; None is not written.
    let optional (name: string) (codec: Codec<'T>) (get: 'R -> 'T option) : Member<'R, 'T option> =
        { Put = fun r -> match get r with Some v -> [ name, codec.Write v ] | None -> []
          Take = fun fields ->
            match lookup name fields with
            | None | Some JNull -> Ok None
            | Some v -> present name codec v |> Result.map Some
          Described = [ name, codec.Schema, false ] }

    /// A member that may be left out: then it is `fallback` (what an older sender does not know yet).
    let withDefault (name: string) (codec: Codec<'T>) (fallback: 'T) (get: 'R -> 'T) : Member<'R, 'T> =
        { Put = fun r -> [ name, codec.Write(get r) ]
          Take = fun fields ->
            match lookup name fields with
            | None | Some JNull -> Ok fallback
            | Some v -> present name codec v
          Described = [ name, codec.Schema, false ] }

    // ───────────────────────────── unions ─────────────────────────────
    let case (tag: string) (payload: Codec<'P>) (make: 'P -> 'T) (pick: 'T -> 'P option) : Case<'T> =
        { Tag = tag
          Schema = payload.Schema
          Pick = fun v -> pick v |> Option.map payload.Write
          Make = fun j -> payload.Read j |> Result.map make }

    /// A union with data as an object that names its case in `discriminator`: the members of the payload stand beside it; a payload that is no object stands in "value".
    let union (discriminator: string) (cases: Case<'T> list) : Codec<'T> =
        let expected = "one of " + (cases |> List.map (fun c -> c.Tag) |> String.concat ", ")
        let bare (schema: Json) = Json.field "type" schema |> Json.asString = Some "object"
        let described (c: Case<'T>) : Json =
            let tag = discriminator, JObj [ "const", JStr c.Tag ], true
            if bare c.Schema then
                let properties = match Json.field "properties" c.Schema with Some(JObj p) -> p | _ -> []
                let required = Json.listOf "required" c.Schema
                Shape.object (tag :: (properties |> List.map (fun (name, s) -> name, s, List.contains (JStr name) required)))
            elif Json.field "type" c.Schema |> Json.asString = Some "null" then Shape.object [ tag ]
            else Shape.object [ tag; "value", c.Schema, true ]
        { Write = fun v ->
            let rec find (rest: Case<'T> list) =
                match rest with
                | [] -> failwith ("this value is no case of " + expected)
                | c :: more ->
                    match c.Pick v with
                    | Some written ->
                        let members =
                            match written with
                            | JObj fields when bare c.Schema -> fields
                            | JNull -> []
                            | other -> [ "value", other ]
                        JObj((discriminator, JStr c.Tag) :: members)
                    | None -> find more
            find cases
          Read = fun j ->
            let tag = Json.field discriminator j |> Json.asString
            match cases |> List.tryFind (fun c -> Some c.Tag = tag) with
            | None -> Error [ { At = JsonTree.below "" discriminator; Expected = expected } ]
            | Some c ->
                if bare c.Schema then c.Make j
                else
                    match Json.field "value" j with
                    | Some v -> c.Make v |> Result.mapError (Shape.inside "value")
                    | None -> c.Make JNull
          Schema = JObj [ "oneOf", JArr(List.map described cases) ] }

    // ───────────────────────────── text ─────────────────────────────
    let print (codec: Codec<'T>) (value: 'T) : string = Json.stringify (codec.Write value)

    let parse (codec: Codec<'T>) (text: string) : Result<'T, Issue list> =
        match Json.parse text with
        | Ok j -> codec.Read j
        | Error message -> Shape.fail message

    /// The issues as one line for a person or a log.
    let describe (issues: Issue list) : string =
        issues
        |> List.map (fun i -> (if i.At = "" then "" else i.At + ": ") + "expected " + i.Expected)
        |> String.concat "; "

    /// `current` changed by a JSON Merge Patch (RFC 7386), read again by the codec: what an HTTP PATCH does, and an invalid result is refused like any other.
    let patch (codec: Codec<'T>) (changes: Json) (current: 'T) : Result<'T, Issue list> =
        JsonTree.merge (JsonTree.ofJson changes) (JsonTree.ofJson (codec.Write current)) |> JsonTree.toJson |> codec.Read
