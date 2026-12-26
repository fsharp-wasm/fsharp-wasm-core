namespace FSharp.Wasm.Api

open FSharp.Wasm.Data

/// A request as HTTP brings it: the path and the values of the query still percent-encoded.
type Incoming =
    { Method: string
      Path: string
      Query: (string * string) list
      Body: string }

/// The answer: JSON text, or "" for none.
type Reply = { Status: int; Body: string }

/// An endpoint with what answers it.  'C is what the server knows of the request beside the contract (who asks, the store).
[<NoEquality; NoComparison>]
type Handler<'C> =
    { Info: Info
      /// The texts of the path's holes when the path is this endpoint's and they fit their types.
      Matches: string -> string list option
      Run: 'C -> string list -> (string * string) list -> string -> Reply }

module Api =
    let private refuse (fault: Fault) : Reply = { Status = fault.Status; Body = Codec.print (Fault.body fault.Status) fault }

    /// The handler of an endpoint: parameters and body are read before it is called, its answer is written after.
    let on (endpoint: Endpoint<'A, 'I, 'O>) (handle: 'C -> 'A -> 'I -> Result<'O, Fault>) : Handler<'C> =
        let info = Endpoint.info endpoint
        let route = endpoint.Route
        let queried (query: (string * string) list) (name: string) =
            query |> List.tryFind (fun (k, _) -> Url.decode k = name) |> Option.map (snd >> Url.decode)
        let parameters (holes: string list) (query: (string * string) list) : string option list =
            (holes |> List.map Some) @ (route.Params |> List.choose (fun p -> if p.InPath then None else Some(queried query p.Name)))
        // a path whose holes do not fit their types is another path: the next handler may take it
        let matches (path: string) =
            Route.matching path route
            |> Option.filter (fun holes ->
                match route.Parse(parameters holes []) with
                | Ok _ -> true
                | Error name -> route.Params |> List.exists (fun p -> p.Name = name && not p.InPath))
        let run (context: 'C) (holes: string list) (query: (string * string) list) (body: string) : Reply =
            match route.Parse(parameters holes query) with
            | Error name -> refuse (Fault.invalid ("the parameter " + name + " is missing or does not fit") [])
            | Ok args ->
                let input =
                    match info.Input with
                    | None -> endpoint.Input.Read JNull
                    | Some _ -> Codec.parse endpoint.Input body
                match input with
                | Error issues -> refuse (Fault.invalid "the body does not fit" issues)
                | Ok input ->
                    match handle context args input with
                    | Error fault -> refuse fault
                    | Ok output ->
                        match info.Output with
                        | None -> { Status = (if endpoint.Status = 200 then 204 else endpoint.Status); Body = "" }
                        | Some _ -> { Status = endpoint.Status; Body = Codec.print endpoint.Output output }
        { Info = info; Matches = matches; Run = run }

    /// The answer of the first handler whose path and method are the request's; 405 when only the path is one of theirs; None when neither is (the caller has more to serve, or says 404).
    let serve (handlers: Handler<'C> list) (context: 'C) (request: Incoming) : Reply option =
        let rec find (rest: Handler<'C> list) (pathKnown: bool) =
            match rest with
            | [] -> if pathKnown then Some(refuse (Fault.create 405 "method not allowed")) else None
            | h :: more ->
                match h.Matches request.Path with
                | None -> find more pathKnown
                | Some holes ->
                    if h.Info.Method = request.Method then Some(h.Run context holes request.Query request.Body)
                    else find more true
        find handlers false

    /// The call of an operation by its name with its arguments as one object, the parameters by name and the body as "body": what a model's tool call is.
    let invoke (handlers: Handler<'C> list) (context: 'C) (name: string) (arguments: Json) : Reply =
        match handlers |> List.tryFind (fun h -> h.Info.Name = name) with
        | None -> refuse (Fault.create 404 ("there is no operation " + name))
        | Some h ->
            let text (p: ParamInfo) =
                match Json.field p.Name arguments with
                | Some(JStr s) -> Some s
                | Some JNull | None -> None
                | Some other -> Some(Json.stringify other)
            let holes = h.Info.Params |> List.choose (fun p -> if p.InPath then Some(text p |> Option.defaultValue "") else None)
            let query = h.Info.Params |> List.choose (fun p -> if p.InPath then None else text p |> Option.map (fun v -> p.Name, Url.encode v))
            let body = match Json.field "body" arguments with Some b -> Json.stringify b | None -> ""
            h.Run context holes query body
