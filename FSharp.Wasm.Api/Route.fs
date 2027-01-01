namespace FSharp.Wasm.Api

open System.Text
open FSharp.Wasm.Data

/// Percent-encoding (RFC 3986): a text in a path or a query, as its UTF-8 bytes.
module Url =
    let private hex = "0123456789ABCDEF"

    let private unreserved (b: int) =
        (b >= int 'A' && b <= int 'Z') || (b >= int 'a' && b <= int 'z') || (b >= int '0' && b <= int '9') || b = int '-' || b = int '.' || b = int '_' || b = int '~'

    let encode (text: string) : string =
        let sb = StringBuilder()
        for x in Encoding.UTF8.GetBytes text do
            let b = int x
            if unreserved b then sb.Append(char b) |> ignore
            else sb.Append('%').Append(hex.[b >>> 4]).Append(hex.[b &&& 15]) |> ignore
        sb.ToString()

    let private digit (c: char) : int =
        if c >= '0' && c <= '9' then int c - int '0'
        elif c >= 'a' && c <= 'f' then int c - int 'a' + 10
        elif c >= 'A' && c <= 'F' then int c - int 'A' + 10
        else -1

    /// The text that was encoded; a '%' that no two hex digits follow stands for itself.
    let decode (text: string) : string =
        if text.IndexOf '%' < 0 then text
        else
            let bytes = Encoding.UTF8.GetBytes text
            let out = ResizeArray<byte>()
            let mutable i = 0
            while i < bytes.Length do
                let escaped =
                    if bytes.[i] = byte '%' && i + 2 < bytes.Length then
                        let high = digit (char bytes.[i + 1])
                        let low = digit (char bytes.[i + 2])
                        if high >= 0 && low >= 0 then high * 16 + low else -1
                    else -1
                if escaped >= 0 then
                    out.Add(byte escaped)
                    i <- i + 3
                else
                    out.Add bytes.[i]
                    i <- i + 1
            Encoding.UTF8.GetString(out.ToArray())

/// `application/x-www-form-urlencoded`: a query, the body of a form, what a redirect brings back.
module Form =
    let encode (fields: (string * string) list) : string =
        fields |> List.map (fun (name, value) -> Url.encode name + "=" + Url.encode value) |> String.concat "&"

    /// The fields of a query (with or without its `?`) or of a form body, decoded: '+' is a space, a name without '=' has no text, a field may come twice.
    let decode (text: string) : (string * string) list =
        let part (s: string) = Url.decode (s.Replace("+", " "))
        let body = if text.StartsWith "?" then text.Substring 1 else text
        body.Split('&')
        |> Array.filter (fun pair -> pair <> "")
        |> Array.map (fun pair ->
            let at = pair.IndexOf '='
            if at < 0 then part pair, "" else part (pair.Substring(0, at)), part (pair.Substring(at + 1)))
        |> List.ofArray

    /// The address with the fields added to its query; without fields, the address as it is.
    let query (url: string) (fields: (string * string) list) : string =
        if List.isEmpty fields then url
        else url + (if url.IndexOf '?' < 0 then "?" else "&") + encode fields

/// How a value stands in a path or a query.
[<NoEquality; NoComparison>]
type Param<'T> =
    { /// None: the query does not name it.
      Parse: string option -> 'T option
      /// None: it is left out.
      Print: 'T -> string option
      Schema: Json
      Required: bool }

module Param =
    let private required (schema: Json) (parse: string -> 'T option) (print: 'T -> string) : Param<'T> =
        { Parse = Option.bind parse; Print = print >> Some; Schema = schema; Required = true }

    let text : Param<string> = required Codec.string.Schema Some id
    let int : Param<int> = required Codec.int.Schema Numbers.parseInt Operators.string
    let choice (names: (string * 'T) list) : Param<'T> when 'T: equality =
        let codec = Codec.choice names
        required codec.Schema
            (fun s -> names |> List.tryFind (fun (name, _) -> name = s) |> Option.map snd)
            (fun v -> match codec.Write v with JStr s -> s | _ -> "")

    /// A query parameter that may be left out.
    let optional (inner: Param<'T>) : Param<'T option> =
        { Parse = fun s ->
            match s with
            | None -> Some None
            | Some _ -> inner.Parse s |> Option.map Some
          Print = Option.bind inner.Print
          Schema = inner.Schema
          Required = false }

type Segment =
    | Fixed of string
    | Hole of string

/// One parameter of a route, by name.
type ParamInfo =
    { Name: string
      InPath: bool
      Required: bool
      Schema: Json }

/// Where an endpoint is, with its parameters as the value 'A: `"/api/todos/{id}?since={since}"`.
[<NoEquality; NoComparison>]
type Route<'A> =
    { Template: string
      Path: Segment list
      Params: ParamInfo list
      /// The parameters as texts (decoded), in the order of the template; Error: the name of the first that does not fit.
      Parse: string option list -> Result<'A, string>
      Print: 'A -> string option list }

module Route =
    let private segments (path: string) : string list = path.Split('/') |> Array.filter (fun s -> s <> "") |> List.ofArray

    let private hole (text: string) : string option =
        if text.Length > 2 && text.[0] = '{' && text.[text.Length - 1] = '}' then Some(text.Substring(1, text.Length - 2)) else None

    /// The path of a template and the names of its parameters: those of the path, then those of the query.
    let private read (template: string) : Segment list * (string * bool) list =
        let at = template.IndexOf '?'
        let path = if at < 0 then template else template.Substring(0, at)
        let query = if at < 0 then "" else template.Substring(at + 1)
        let parts = segments path |> List.map (fun s -> match hole s with Some name -> Hole name | None -> Fixed s)
        let inPath = parts |> List.choose (function Hole name -> Some(name, true) | Fixed _ -> None)
        let inQuery =
            query.Split('&')
            |> Array.filter (fun s -> s <> "")
            |> Array.map (fun pair ->
                let name = pair.Substring(0, max 0 (pair.IndexOf '='))
                if pair <> name + "={" + name + "}" then failwith ("a query of a route is name={name}: " + template)
                name, false)
            |> List.ofArray
        parts, inPath @ inQuery

    let private make (template: string) (described: (Json * bool) list) (parse: string option list -> Result<'A, string>) (print: 'A -> string option list) : Route<'A> =
        let path, names = read template
        if names.Length <> described.Length then
            failwith ("the route " + template + " has " + string names.Length + " parameters, " + string described.Length + " are declared")
        let parameters =
            List.map2
                (fun (name, inPath) (schema, required) ->
                    if inPath && not required then failwith ("a parameter of a path cannot be left out: " + template)
                    { Name = name; InPath = inPath; Required = required; Schema = schema })
                names described
        { Template = template; Path = path; Params = parameters; Parse = parse; Print = print }

    let private one' (names: string) (p: Param<'T>) (text: string option) : Result<'T, string> =
        match p.Parse text with
        | Some v -> Ok v
        | None -> Error names

    let private nameAt (template: string) (i: int) = fst (List.item i (snd (read template)))

    /// A route without parameters.
    let at (template: string) : Route<unit> = make template [] (fun _ -> Ok()) (fun () -> [])

    let one (template: string) (a: Param<'A>) : Route<'A> =
        let na = nameAt template 0
        make template [ a.Schema, a.Required ]
            (fun texts -> match texts with [ x ] -> one' na a x | _ -> Error na)
            (fun v -> [ a.Print v ])

    let two (template: string) (a: Param<'A>) (b: Param<'B>) : Route<'A * 'B> =
        let na, nb = nameAt template 0, nameAt template 1
        make template [ a.Schema, a.Required; b.Schema, b.Required ]
            (fun texts ->
                match texts with
                | [ x; y ] -> one' na a x |> Result.bind (fun va -> one' nb b y |> Result.map (fun vb -> va, vb))
                | _ -> Error na)
            (fun (va, vb) -> [ a.Print va; b.Print vb ])

    let three (template: string) (a: Param<'A>) (b: Param<'B>) (c: Param<'C>) : Route<'A * 'B * 'C> =
        let na, nb, nc = nameAt template 0, nameAt template 1, nameAt template 2
        make template [ a.Schema, a.Required; b.Schema, b.Required; c.Schema, c.Required ]
            (fun texts ->
                match texts with
                | [ x; y; z ] ->
                    one' na a x
                    |> Result.bind (fun va -> one' nb b y |> Result.bind (fun vb -> one' nc c z |> Result.map (fun vc -> va, vb, vc)))
                | _ -> Error na)
            (fun (va, vb, vc) -> [ a.Print va; b.Print vb; c.Print vc ])

    /// The texts of the holes (decoded) when the path is one of this route.
    let matching (path: string) (route: Route<'A>) : string list option =
        let rec walk (parts: Segment list) (given: string list) (holes: string list) =
            match parts, given with
            | [], [] -> Some(List.rev holes)
            | Fixed name :: more, x :: rest when Url.decode x = name -> walk more rest holes
            | Hole _ :: more, x :: rest -> walk more rest (Url.decode x :: holes)
            | _ -> None
        walk route.Path (segments path) []

    /// The path and the query of a call, encoded.
    let url (route: Route<'A>) (args: 'A) : string =
        let texts = List.zip route.Params (route.Print args)
        let rec path (parts: Segment list) (values: string list) (out: string) =
            match parts, values with
            | [], _ -> out
            | Fixed name :: more, _ -> path more values (out + "/" + name)
            | Hole _ :: more, v :: rest -> path more rest (out + "/" + Url.encode v)
            | Hole _ :: _, [] -> out
        let holes = texts |> List.choose (fun (p, v) -> if p.InPath then v else None)
        let query =
            texts
            |> List.choose (fun (p, v) -> if p.InPath then None else v |> Option.map (fun v -> p.Name + "=" + Url.encode v))
            |> String.concat "&"
        let built = match path route.Path holes "" with "" -> "/" | s -> s
        if query = "" then built else built + "?" + query
