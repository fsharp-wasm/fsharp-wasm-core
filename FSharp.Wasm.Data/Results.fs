namespace FSharp.Wasm.Data

/// `result { }`: steps of which any can refuse, written in order; the first `Error` ends it.
type ResultBuilder() =
    member _.Bind(r: Result<'a, 'e>, f: 'a -> Result<'b, 'e>) : Result<'b, 'e> = Result.bind f r
    member _.Return(x: 'a) : Result<'a, 'e> = Ok x
    member _.ReturnFrom(r: Result<'a, 'e>) : Result<'a, 'e> = r
    member _.Zero() : Result<unit, 'e> = Ok()
    member _.Delay(f: unit -> Result<'a, 'e>) : unit -> Result<'a, 'e> = f
    member _.Run(f: unit -> Result<'a, 'e>) : Result<'a, 'e> = f ()
    member _.Combine(r: Result<unit, 'e>, f: unit -> Result<'a, 'e>) : Result<'a, 'e> = Result.bind f r

[<AutoOpen>]
module ResultSyntax =
    let result = ResultBuilder()

module Results =

    /// `Ok` when the condition holds.
    let require (condition: bool) (error: 'e) : Result<unit, 'e> = if condition then Ok() else Error error

    /// The value of an option, or the error.
    let ofOption (error: 'e) (value: 'a option) : Result<'a, 'e> =
        match value with
        | Some v -> Ok v
        | None -> Error error

    /// A fold whose step can refuse: it stops at the first refusal.
    let fold (step: 's -> 'a -> Result<'s, 'e>) (start: 's) (items: 'a list) : Result<'s, 'e> =
        let rec go state rest =
            match rest with
            | [] -> Ok state
            | x :: more ->
                match step state x with
                | Ok next -> go next more
                | Error e -> Error e
        go start items

    /// Every item mapped, or the first refusal.
    let traverse (f: 'a -> Result<'b, 'e>) (items: 'a list) : Result<'b list, 'e> =
        items |> fold (fun acc x -> f x |> Result.map (fun y -> y :: acc)) [] |> Result.map List.rev
