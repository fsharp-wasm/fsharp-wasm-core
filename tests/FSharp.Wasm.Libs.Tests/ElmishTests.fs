/// The tests of FSharp.Wasm.Elmish: the laws of `Cmd.map` and `flatten`, `step` under no host (the same cases as the six of `FSharp.Graphics.Tea`'s `teaTests`, so that the old loop can forward here),
/// subscriptions by key.  Written with Wasmecto, run under .NET and as WebAssembly GC.
module FSharp.Wasm.Libs.ElmishTests

open Wasmecto
open FSharp.Wasm.Elmish

let private counter : Program<int, int> =
    { Init = fun () -> 0, CmdNone
      Update = fun m msg -> m + msg, CmdNone
      Subscribe = fun _ -> [] }

let cmds =
    testList "Elmish.Cmd" [
        testCase "flatten takes nested batches apart in order and drops none" <| fun () ->
            let c = Batch [ Emit 1; CmdNone; Batch [ Emit 2; After(5, 3) ]; Emit 4 ]
            Expect.equal (Cmd.asked c) [ AskedEmit 1; AskedEmit 2; AskedAfter(5, 3); AskedEmit 4 ] "flat"
            Expect.equal (Cmd.asked (Cmd.none: Cmd<int>)) [] "none is empty"
        testCase "flatten of a batch is the flatten of its parts" <| fun () ->
            let a = Batch [ Emit 1; Emit 2 ]
            let b = After(1, 3)
            Expect.equal (Cmd.asked (Batch [ a; b ])) (Cmd.asked a @ Cmd.asked b) "law"
        testCase "map id changes nothing and map composes" <| fun () ->
            let c = Batch [ Emit 1; After(2, 3); CmdNone ]
            Expect.equal (Cmd.asked (Cmd.map id c)) (Cmd.asked c) "map id = id"
            Expect.equal (Cmd.asked (Cmd.map (fun x -> x * 2) (Cmd.map ((+) 1) c))) (Cmd.asked (Cmd.map (fun x -> (x + 1) * 2) c)) "map f >> map g"
        testCase "map reaches the reply of a call and the dispatch of a function" <| fun () ->
            match Cmd.map (fun (s: string) -> s.Length) (Call("http", "/a", fun r -> r)) with
            | Call(service, request, reply) ->
                Expect.equal (service, request, reply "abc") ("http", "/a", 3) "the reply is lifted"
            | _ -> failwith "a call stays a call"
            let seen = ResizeArray<int>()
            match Cmd.map (fun (s: string) -> s.Length) (Cmd.ofFunction (fun dispatch -> dispatch "hello")) with
            | Run f -> f seen.Add; Expect.equal (List.ofSeq seen) [ 5 ] "the dispatch is lifted"
            | _ -> failwith "a run stays a run"
    ]

let programs =
    testList "Elmish.Program" [
        testCase "init model" <| fun () ->
            let m, cs = Program.init { counter with Init = fun () -> 42, CmdNone }
            Expect.equal (m, cs.Length) (42, 0) "model = 42, nothing asked"
        testCase "emit on init is applied" <| fun () ->
            let m, _ = Program.init { counter with Init = fun () -> 0, Cmd.emit 10 }
            Expect.equal m 10 "emit applied"
        testCase "init keeps what only a host can do" <| fun () ->
            let _, cs = Program.init { counter with Init = fun () -> 0, Batch [ Emit 1; After(5, 2) ] }
            Expect.equal (cs |> List.collect Cmd.asked) [ AskedAfter(5, 2) ] "the timer is asked, the emit is not"
        testCase "step applies messages in order" <| fun () ->
            let m, cs = Program.step counter 0 [ 5; 3 ]
            Expect.equal (m, cs.Length) (8, 0) "model = 8"
        testCase "an emit is taken before the next message" <| fun () ->
            let p = { counter with Update = fun m msg -> (m * 10 + msg), (if msg = 1 then Emit 2 else CmdNone) }
            let m, _ = Program.step p 0 [ 1; 3 ]
            Expect.equal m 123 "1, then the emitted 2, then 3"
        testCase "what a host performs comes back in the order it was asked" <| fun () ->
            let p = { counter with Update = fun m msg -> m, Batch [ After(msg, msg); Call("http", string msg, fun _ -> msg) ] }
            let _, cs = Program.step p 0 [ 1; 2 ]
            Expect.equal (cs |> List.collect Cmd.asked) [ AskedAfter(1, 1); AskedCall("http", "1"); AskedAfter(2, 2); AskedCall("http", "2") ] "order"
        testCase "an emit loop that never ends is cut" <| fun () ->
            let p = { counter with Update = fun m _ -> m + 1, Emit 0 }
            let m, _ = Program.stepLimit 50 p 0 [ 0 ]
            Expect.equal m 50 "cut after the limit"
        testCase "the same program twice gives the same model" <| fun () ->
            let run () = Program.step counter 0 [ 1; 2; 3 ] |> fst
            Expect.equal (run ()) (run ()) "deterministic"
        testCase "ofUpdate asks nothing" <| fun () ->
            let p = Program.ofUpdate 1 (fun m d -> m + d)
            let m, cs = Program.step p 1 [ 2 ]
            Expect.equal (m, cs.Length, p.Subscribe m |> List.map Sub.key) (3, 0, []) "pure"
    ]

let subs =
    testList "Elmish.Sub" [
        testCase "diff starts the new keys and stops the missing ones" <| fun () ->
            let a = [ Every("tick", 100, 1); On("resize", "resize", fun _ -> 2) ]
            let b = [ Every("tick", 100, 1); Every("blink", 500, 3) ]
            Expect.equal (Sub.diff a b) ([ "blink" ], [ "resize" ]) "start blink, stop resize"
            Expect.equal (Sub.diff [] []) ([], []) "nothing to do"
        testCase "map lifts the message of an interval and the payload of an event" <| fun () ->
            match Sub.map (fun (s: string) -> s.Length) (On("k", "key", fun p -> p)) with
            | On(key, event, h) -> Expect.equal (key, event, h "abcd") ("k", "key", 4) "lifted"
            | _ -> failwith "an event stays an event"
            match Sub.map ((+) 1) (Every("t", 10, 1)) with
            | Every(_, _, m) -> Expect.equal m 2 "interval lifted"
            | _ -> failwith "an interval stays an interval"
    ]

let suites = [ cmds; programs; subs ]
