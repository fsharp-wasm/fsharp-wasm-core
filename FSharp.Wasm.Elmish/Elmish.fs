namespace FSharp.Wasm.Elmish

/// What a program asks of its host.  Data, so that a test reads it: the host performs it and answers with a message.
/// The names of `Tea` (`CmdNone`, `Batch`, `Emit`) are kept so that the old loop forwards to this one.
type Cmd<'Msg> =
    | CmdNone
    | Batch of Cmd<'Msg> list
    /// a message now
    | Emit of 'Msg
    /// a message after `ms` milliseconds
    | After of ms: int * 'Msg
    /// a named service of the host (`"http"`, `"image"`, `"font"`, `"storage"` ...) with its request as text; the reply, as text, is the message.  Where the request or the reply has a type (an image id), the layer that knows it wraps this
    | Call of service: string * request: string * reply: (string -> 'Msg)
    /// the escape of `Browser.Elmish`: any effect that answers later.  The one case a test cannot read
    | Run of (('Msg -> unit) -> unit)

/// What a command asks, without the functions that carry its answer: comparable when the message is, so that a test says what an update asked of its host (`Cmd.asked`).
type Asked<'Msg> =
    | AskedEmit of 'Msg
    | AskedAfter of ms: int * 'Msg
    | AskedCall of service: string * request: string
    | AskedRun

module Cmd =
    let none<'Msg> : Cmd<'Msg> = CmdNone
    let batch (cmds: Cmd<'Msg> list) : Cmd<'Msg> = Batch cmds
    let emit msg : Cmd<'Msg> = Emit msg
    let after ms msg : Cmd<'Msg> = After(ms, msg)
    let call service request reply : Cmd<'Msg> = Call(service, request, reply)
    let ofFunction f : Cmd<'Msg> = Run f

    /// The commands of a child as commands of its parent: the seam of an embedded program.
    let rec map (f: 'a -> 'b) (cmd: Cmd<'a>) : Cmd<'b> =
        match cmd with
        | CmdNone -> CmdNone
        | Batch cs -> Batch(List.map (map f) cs)
        | Emit m -> Emit(f m)
        | After(ms, m) -> After(ms, f m)
        | Call(s, r, k) -> Call(s, r, k >> f)
        | Run g -> Run(fun dispatch -> g (f >> dispatch))

    /// Nested batches as one flat list, in order; `CmdNone` is gone.
    let rec flatten (cmd: Cmd<'Msg>) : Cmd<'Msg> list =
        match cmd with
        | CmdNone -> []
        | Batch cs -> List.collect flatten cs
        | other -> [ other ]

    /// What a command asks, flat and in order: the equality of a test (`Cmd` itself holds functions and has none).
    let asked (cmd: Cmd<'Msg>) : Asked<'Msg> list =
        flatten cmd
        |> List.map (function
            | Emit m -> AskedEmit m
            | After(ms, m) -> AskedAfter(ms, m)
            | Call(s, r, _) -> AskedCall(s, r)
            | Run _ -> AskedRun
            | _ -> AskedRun)

/// What lives while the model says so: keyed, so that a host starts the new keys and stops the missing ones (`Sub.diff`), and the subscriptions of a child stop when its area goes away.
type Sub<'Msg> =
    /// a message every `ms` milliseconds
    | Every of key: string * ms: int * 'Msg
    /// a message for each event of that name of the host (a resize, a key, a storage change), with its payload as text
    | On of key: string * event: string * (string -> 'Msg)

module Sub =
    let key (sub: Sub<'Msg>) : string =
        match sub with
        | Every(k, _, _) -> k
        | On(k, _, _) -> k

    let map (f: 'a -> 'b) (sub: Sub<'a>) : Sub<'b> =
        match sub with
        | Every(k, ms, m) -> Every(k, ms, f m)
        | On(k, e, h) -> On(k, e, h >> f)

    /// The keys to start and the keys to stop to get from one set to the next: a key that is in both is left running (its message may have changed; the host reads the new one when it fires).
    let diff (before: Sub<'Msg> list) (after: Sub<'Msg> list) : string list * string list =
        let kb = List.map key before
        let ka = List.map key after
        (ka |> List.filter (fun k -> not (List.contains k kb))), (kb |> List.filter (fun k -> not (List.contains k ka)))

/// A program, without what renders it.  `Update` is pure: what has to happen outside is the command it returns.
type Program<'Model, 'Msg> =
    { Init: unit -> 'Model * Cmd<'Msg>
      Update: 'Model -> 'Msg -> 'Model * Cmd<'Msg>
      Subscribe: 'Model -> Sub<'Msg> list }

module Program =
    /// A program for which nothing happens outside (the common case: the `Update` of `FSharp.Gui.Program`).
    let ofUpdate (init: 'Model) (update: 'Model -> 'Msg -> 'Model) : Program<'Model, 'Msg> =
        { Init = fun () -> init, CmdNone
          Update = fun m msg -> update m msg, CmdNone
          Subscribe = fun _ -> [] }

    /// Runs messages through `Update` under no host: every `Emit` is taken at once, in order, before the next message; what is left (`After`, `Call`, `Run`) is returned, in the order it was asked.  The test of an update is this.
    /// An `Emit` loop that never ends is cut after `limit` messages (the model so far and what was asked are returned).
    let stepLimit (limit: int) (program: Program<'Model, 'Msg>) (model: 'Model) (msgs: 'Msg list) : 'Model * Cmd<'Msg> list =
        let mutable m = model
        let mutable left = []
        let mutable queue = msgs
        let mutable n = 0
        while not (List.isEmpty queue) && n < limit do
            let msg = List.head queue
            queue <- List.tail queue
            n <- n + 1
            let m', cmd = program.Update m msg
            m <- m'
            let cs = Cmd.flatten cmd
            let emitted = cs |> List.choose (function Emit x -> Some x | _ -> None)
            left <- left @ (cs |> List.filter (function Emit _ -> false | _ -> true))
            queue <- emitted @ queue
        m, left

    let step (program: Program<'Model, 'Msg>) (model: 'Model) (msgs: 'Msg list) = stepLimit 10000 program model msgs

    /// The model after `Init`, with what `Init` asked: its `Emit`s are applied, as `Tea.Runtime.start` does.
    let init (program: Program<'Model, 'Msg>) : 'Model * Cmd<'Msg> list =
        let m, cmd = program.Init()
        let cs = Cmd.flatten cmd
        let emitted = cs |> List.choose (function Emit x -> Some x | _ -> None)
        let m', left = step program m emitted
        m', (cs |> List.filter (function Emit _ -> false | _ -> true)) @ left
