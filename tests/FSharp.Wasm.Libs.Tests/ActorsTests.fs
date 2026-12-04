/// The tests of FSharp.Wasm.Actors: the supervisor's strategies and its restart intensity, the pool under a simulated world that crashes workers at random and delivers answers late
/// and out of order, the actor engine (behaviours, mailboxes, supervision trees, monitors, timers, checkpoints, hot upgrade) and the kernel of isolated processes.  The properties are the
/// ones that matter: every job has its result exactly once, nothing stays in a queue or a mailbox, a pool that cannot be kept alive gives up, and every message that was sent is handled,
/// dropped as the suspect of a crash, pushed out of a full mailbox, or still waiting: none is lost without a count.
/// Written with Wasmecto, run under .NET and as WebAssembly GC.
module FSharp.Wasm.Libs.ActorsTests

open Wasmecto
open FSharp.Wasm.Actors
open FSharp.Wasm.Data

// ── the supervisor ──
let supervisor =
    testList "Actors.Supervisor" [
        testCase "one_for_one starts only the child that died" <| fun () ->
            let sup, start = Supervisor.create OneForOne 3 1000L [ 1; 2; 3 ]
            Expect.equal start [ Start 1; Start 2; Start 3 ] "all children are started"
            let _, cs = Supervisor.exited 10L 2 sup
            Expect.equal cs [ Start 2 ] "only the second"
        testCase "one_for_all stops the others and starts all of them" <| fun () ->
            let sup, _ = Supervisor.create OneForAll 3 1000L [ 1; 2; 3 ]
            let _, cs = Supervisor.exited 10L 2 sup
            Expect.equal cs [ Stop 1; Stop 3; Start 1; Start 2; Start 3 ] "the others are stopped, then all are started"
        testCase "the restart that is one too many for the window makes the supervisor give up" <| fun () ->
            let sup, _ = Supervisor.create OneForOne 2 1000L [ 1 ]
            let sup1, c1 = Supervisor.exited 0L 1 sup
            let sup2, c2 = Supervisor.exited 100L 1 sup1
            let sup3, c3 = Supervisor.exited 200L 1 sup2
            Expect.equal (c1, c2) ([ Start 1 ], [ Start 1 ]) "two restarts are allowed"
            Expect.equal c3 [ GiveUp ] "the third within the window is not"
            Expect.isTrue sup3.GaveUp "and it has given up"
            Expect.equal (snd (Supervisor.exited 300L 1 sup3)) [] "after that it does nothing"
        testCase "restarts that are outside the window do not count" <| fun () ->
            let sup, _ = Supervisor.create OneForOne 1 1000L [ 1 ]
            let sup1, _ = Supervisor.exited 0L 1 sup
            let _, c = Supervisor.exited 5000L 1 sup1
            Expect.equal c [ Start 1 ] "the first restart is long ago"
        testCase "a child it does not have changes nothing" <| fun () ->
            let sup, _ = Supervisor.create OneForOne 1 1000L [ 1 ]
            Expect.equal (snd (Supervisor.exited 0L 9 sup)) [] "no such child"
    ]

// ── a simulated world: time, the answers of workers that take their time, workers that crash ──
type private Sim =
    { Pool: Pool<int, int>
      Now: int64
      /// (time, order, incarnation of the worker it is from, the event): what is on its way
      Events: (int64 * int * int * PoolEvent<int, int>) list
      /// (worker, incarnation): a list, because a Map in a record is not compiled yet (fsharp-wasm#33)
      Epochs: (int * int) list
      Order: int
      Seed: uint32
      Delivered: int
      Stopped: int list
      CrashPerMille: int }

let private nextSeed (s: uint32) : uint32 = s * 1664525u + 1013904223u
let private draw (m: int) (s: Sim) : int * Sim =
    let seed = nextSeed s.Seed
    int (seed >>> 8) % m, { s with Seed = seed }

let private epochOf (worker: int) (s: Sim) : int = match List.tryFind (fun (w, _) -> w = worker) s.Epochs with Some(_, e) -> e | None -> 0
let private bump (worker: int) (s: Sim) : Sim = { s with Epochs = (worker, 1 + epochOf worker s) :: (s.Epochs |> List.filter (fun (w, _) -> w <> worker)) }

let private schedule (delay: int64) (worker: int) (e: PoolEvent<int, int>) (s: Sim) : Sim =
    let epoch = epochOf worker s
    { s with Events = (s.Now + delay, s.Order, epoch, e) :: s.Events; Order = s.Order + 1 }

let private carryOut (cmds: PoolCommand<int> list) (s0: Sim) : Sim =
    cmds
    |> List.fold (fun (s: Sim) c ->
        match c with
        | StartWorker w ->
            let s = bump w s
            let d, s = draw 3 s
            schedule (int64 (1 + d)) w (Started w) s
        | StopWorker w -> { bump w s with Stopped = w :: s.Stopped }
        | Dispatch(w, j, job) ->
            let r, s = draw 1000 s
            let d, s = draw 5 s
            if r < s.CrashPerMille then schedule (int64 (1 + d)) w (Exited(w, s.Now + int64 (1 + d))) s
            else schedule (int64 (1 + d)) w (Replied(w, j, job * 2)) s
        | GaveUp -> s) s0

/// Deliver events in time order until none is left; an event from a worker's earlier life (it died since) never arrives, as the message of a dead process does not.
let rec private run (budget: int) (s: Sim) : Sim =
    match s.Events with
    | [] -> s
    | _ when budget = 0 -> s
    | events ->
        // the earliest by time, then by order
        let ((t, o, epoch, e) as first) = events |> List.minBy (fun (t, o, _, _) -> t, o)
        let rest = events |> List.filter (fun x -> x <> first)
        let worker = match e with Started w | Replied(w, _, _) | Exited(w, _) -> w | Submit _ -> 0
        let current = epochOf worker s
        if epoch <> current then run (budget - 1) { s with Events = rest }
        else
            let s = { s with Events = rest; Now = t; Delivered = s.Delivered + 1 }
            // a worker that crashes is a new incarnation from this moment: what it had on its way is lost
            let s = match e with Exited(w, _) -> bump w s | _ -> s
            let pool, cmds = Pool.update e s.Pool
            run (budget - 1) (carryOut cmds { s with Pool = pool })

let private simulate (strategy: Strategy) (workers: int) (prefetch: int) (jobs: int) (crashPerMille: int) (maxRestarts: int) (seed: int) : Sim =
    let pool, start = Pool.create strategy maxRestarts 100000L prefetch workers
    let s0 = { Pool = pool; Now = 0L; Events = []; Epochs = []; Order = 0; Seed = uint32 seed * 2654435761u + 12345u; Delivered = 0; Stopped = []; CrashPerMille = crashPerMille }
    let s1 = carryOut start s0
    let pool', cmds = Pool.update (Submit [ for j in 1 .. jobs -> j, j ]) s1.Pool
    run 200000 (carryOut cmds { s1 with Pool = pool' })

let private seeds = [ 1 .. 120 ]

let pool =
    testList "Actors.Pool" [
        testCase "a pool without trouble does every job once and ends with every worker up" <| fun () ->
            for seed in seeds do
                let s = simulate OneForOne 4 2 30 0 5 seed
                let p = s.Pool
                Expect.isTrue (Pool.isDone p) "done"
                Expect.equal (p.Results |> List.sortBy fst) [ for j in 1 .. 30 -> j, j * 2 ] "each job has its result, from the one job"
                Expect.isTrue (p.Workers |> List.forall (fun w -> w.Status = Ready && w.InFlight.IsEmpty)) "all up, nothing in a mailbox"
                Expect.equal (p.Workers |> List.sumBy (fun w -> w.Done)) 30 "the workers did thirty between them"
        testCase "with workers that crash, every job still has its result exactly once, one_for_one" <| fun () ->
            for seed in seeds do
                let s = simulate OneForOne 4 2 40 150 100000 seed
                let p = s.Pool
                Expect.isFalse p.Failed "not given up"
                Expect.isTrue (Pool.isDone p) (sprintf "seed %d: done" seed)
                Expect.equal (p.Results |> List.sortBy fst) [ for j in 1 .. 40 -> j, j * 2 ] (sprintf "seed %d: the results" seed)
                Expect.isTrue (p.Queue.IsEmpty && p.Workers |> List.forall (fun w -> w.InFlight.IsEmpty)) "no job is left anywhere"
                Expect.isTrue (p.Workers |> List.forall (fun w -> w.Status = Ready)) "every worker is up again"
        testCase "the same under one_for_all" <| fun () ->
            for seed in seeds do
                let s = simulate OneForAll 3 2 25 100 100000 seed
                Expect.isTrue (Pool.isDone s.Pool) (sprintf "seed %d: done" seed)
                Expect.equal (s.Pool.Results |> List.sortBy fst) [ for j in 1 .. 25 -> j, j * 2 ] (sprintf "seed %d: the results" seed)
        testCase "the restarts the supervisor made are the crashes that were delivered" <| fun () ->
            for seed in seeds do
                let s = simulate OneForOne 4 2 40 200 100000 seed
                Expect.equal (s.Pool.Workers |> List.sumBy (fun w -> w.Restarts)) s.Pool.Supervisor.Restarts.Length "one restart per crash"
        testCase "a pool whose workers all crash gives up, and does not run for ever" <| fun () ->
            for seed in seeds do
                let s = simulate OneForOne 3 2 20 1000 4 seed
                Expect.isTrue s.Pool.Failed (sprintf "seed %d: given up" seed)
                Expect.isFalse (Pool.isDone s.Pool) "and not done"
                Expect.isTrue s.Events.IsEmpty "nothing is left on its way: the simulation ended by itself"
        testCase "a second answer to a job is ignored, and a job submitted twice is one job" <| fun () ->
            let p, _ = Pool.create OneForOne 3 1000L 2 2
            let p, _ = Pool.update (Started 1) p
            let p, _ = Pool.update (Started 2) p
            let p, cs = Pool.update (Submit [ 1, 10; 1, 10; 2, 20 ]) p
            Expect.equal p.Total 2 "two jobs"
            Expect.equal (cs |> List.length) 2 "two dispatches"
            let p, _ = Pool.update (Replied(1, 1, 7)) p
            let p', cs' = Pool.update (Replied(2, 1, 99)) p
            Expect.equal (Pool.result 1 p') (Some 7) "the first answer counts"
            Expect.equal cs' [] "and nothing is sent again"
            Expect.equal p'.Results p.Results "the second changed nothing"
        testCase "the jobs of a worker that dies go to the front of the queue and to the others" <| fun () ->
            let p, _ = Pool.create OneForOne 3 1000L 3 2
            let p, _ = Pool.update (Started 1) p
            let p, cs = Pool.update (Submit [ 1, 10; 2, 20; 3, 30 ]) p
            Expect.equal (cs |> List.length) 3 "all three go to the only worker that is up"
            let p, _ = Pool.update (Started 2) p
            let p, cs = Pool.update (Exited(1, 5L)) p
            Expect.equal (cs |> List.filter (function StartWorker 1 -> true | _ -> false)) [ StartWorker 1 ] "the supervisor starts it again"
            Expect.equal (cs |> List.choose (function Dispatch(w, j, _) -> Some(w, j) | _ -> None)) [ (2, 1); (2, 2); (2, 3) ] "in the order they were sent, to the worker that is up"
        testCase "a late answer of a worker thought dead counts, and the job is not sent again" <| fun () ->
            let p, _ = Pool.create OneForOne 3 1000L 2 1
            let p, _ = Pool.update (Started 1) p
            let p, _ = Pool.update (Submit [ 1, 10 ]) p
            let p, _ = Pool.update (Exited(1, 5L)) p
            let p, _ = Pool.update (Replied(1, 1, 20)) p
            Expect.isTrue (Pool.isDone p) "done by the late answer"
            let _, cs = Pool.update (Started 1) p
            Expect.equal cs [] "and nothing is sent when the worker is up again"
    ]

// ── the engine: actors with behaviours ──

/// What the test actors say to each other and to the world.
type private M =
    | Inc of int
    | Get
    | Count of int
    | Boom
    | Ping of int
    | Note of string
    | Pulse
    | Arm of int64
    | Disarm
    | Born of Pid
    | Gone of ExitReason
    | Kill of Pid
    | Hush

let private world : Pid = Engine.world
let private intState = Actor.persist 1 (fun (n: int) -> string n) (fun _ text -> Numbers.parseInt text)

/// A counter: `Inc` adds, `Get` answers the one who asked, `Boom` raises.  It keeps a checkpoint after every `checkpointEvery` messages.
let private counterProps (name: string) (checkpointEvery: int) : Props<M> =
    let p =
        Actor.props name intState 0 (fun _ msg n ->
            match msg with
            | Inc k -> n + k, []
            | Get -> n, [ Effect.Reply(Count n) ]
            | Boom -> failwith "boom"
            | _ -> n, [])
    { p with CheckpointEvery = checkpointEvery }

/// An actor that has children and watches them: it starts them, tells what it hears of their end to the world, and ends the actors it is told to.
let private boss (kids: Props<M> list) (supervise: Supervision) : Props<M> =
    let p =
        Actor.propsWith "boss" None ()
            (fun boot () -> match boot with Boot.Upgraded _ -> [] | _ -> kids |> List.map (fun k -> Effect.Spawn(k, Some Born)))
            (fun _ msg () ->
                (), (match msg with
                     | Born pid -> [ Effect.Monitor(pid, Gone) ]
                     | Gone why -> [ Effect.Send(world, Gone why) ]
                     | Kill pid -> [ Effect.Stop pid ]
                     | _ -> []))
    { p with Supervise = supervise }

/// Says what it is told, with its name in front.
let private relay (name: string) : Props<M> =
    Actor.props name None () (fun _ msg () -> (), (match msg with Note s -> [ Effect.Send(world, Note(name + ":" + s)) ] | _ -> []))

/// Answers a `Ping n` to whoever sent it with `Ping (n + 1)`, and says "done" to the world at `limit`.
let private bouncer (name: string) (limit: int) : Props<M> =
    Actor.props name None () (fun cx msg () ->
        (), (match msg with
             | Ping n when n >= limit -> [ Effect.Send(world, Note "done") ]
             | Ping n -> [ Effect.Send(cx.Sender, Ping(n + 1)) ]
             | _ -> []))

let private fresh () : Engine<M> = Engine.create { Supervision.oneForOne with MaxRestarts = 1000 }

/// Run to rest: the actors are done when nobody has mail.
let private quiet (e: Engine<M>) : Engine<M> =
    let e', rest = Engine.run 100000 e
    Expect.isTrue rest "the engine came to rest"
    e'

let private sayings (e: Engine<M>) : Engine<M> * M list =
    let e', out = Engine.drain e
    e', out |> List.map snd

let private tell (pid: Pid) (msgs: M list) (e: Engine<M>) : Engine<M> = msgs |> List.fold (fun s m -> Engine.send world pid m s) e

let private liveOf (pid: Pid) (e: Engine<M>) : Live<M> =
    match Engine.find pid e with
    | Some l -> l
    | None -> failwith (sprintf "actor %d is gone" pid)

/// What a counter says it holds, asked from the world.
let private count (pid: Pid) (e: Engine<M>) : Engine<M> * int option =
    let e', said = tell pid [ Get ] e |> quiet |> sayings
    e', said |> List.tryPick (fun m -> match m with Count n -> Some n | _ -> None)

let private counts (pid: Pid) (e: Engine<M>) : int option = snd (count pid e)

let private engine =
    testList "Actors.Engine" [
        testCase "an actor counts and answers the one who asked" <| fun () ->
            let e, a = Engine.spawn (counterProps "c" 0) (fresh ())
            Expect.equal (counts a (tell a [ Inc 2; Inc 3 ] e |> quiet)) (Some 5) "two and three"
        testCase "a round gives every actor with mail one message, in the order of the pids" <| fun () ->
            let e, a = Engine.spawn (relay "a") (fresh ())
            let e, b = Engine.spawn (relay "b") e
            let _, said = e |> tell a [ Note "1"; Note "2"; Note "3" ] |> tell b [ Note "1"; Note "2"; Note "3" ] |> quiet |> sayings
            Expect.equal said (List.map Note [ "a:1"; "b:1"; "a:2"; "b:2"; "a:3"; "b:3" ]) "taking turns, not a first then b"
        testCase "two actors that answer each other do not make the engine hang: the fuel ends the run, and the next run goes on" <| fun () ->
            let e, a = Engine.spawn (bouncer "a" 40) (fresh ())
            let e, b = Engine.spawn (bouncer "b" 40) e
            let e = Engine.send b a (Ping 0) e
            let e, rest = Engine.run 10 e
            Expect.isFalse rest "not at rest: there is more to do"
            Expect.isTrue (Engine.run 10 e |> snd |> not) "and still more"
            let e, rest = Engine.run 1000 e
            Expect.isTrue rest "at rest when the chain ends"
            Expect.equal (snd (sayings e)) [ Note "done" ] "the end of the chain was said once"
        testCase "an actor is found by its name, and a name is not taken twice" <| fun () ->
            let e, a = Engine.spawn (counterProps "ctr" 0) (fresh ())
            let e, b = Engine.spawn (counterProps "ctr" 0) e
            Expect.equal (Engine.whereis "ctr" e) (Some a) "the first has it"
            Expect.isTrue (Engine.isAlive b e) "the second runs without it"
            let e = Engine.stop a e
            Expect.equal (Engine.whereis "ctr" e) None "free again when its holder ends"
        testCase "a message to a name nobody has, or to an actor that is gone, is a dead letter" <| fun () ->
            let caller : Props<M> =
                Actor.props "caller" None () (fun _ msg () -> (), (match msg with Pulse -> [ Effect.SendNamed("ctr", Inc 1); Effect.SendNamed("nobody", Inc 1) ] | _ -> []))
            let e, c = Engine.spawn (counterProps "ctr" 0) (fresh ())
            let e, k = Engine.spawn caller e
            let e = e |> tell k [ Pulse ] |> quiet
            Expect.equal (counts c e) (Some 1) "the named one got its message"
            Expect.equal e.DeadLetters 1 "the other is a dead letter"
            let e = Engine.stop c e |> tell c [ Inc 1 ]
            Expect.equal e.DeadLetters 2 "and so is mail to a pid that has ended"
        testCase "a spawned child is below its parent, which is told its number" <| fun () ->
            let e, b = Engine.spawn (boss [ counterProps "c" 0 ] Supervision.oneForOne) (fresh ())
            let e = quiet e
            let kids = Engine.childrenOf b e
            Expect.equal kids.Length 1 "one child"
            Expect.equal (Engine.find kids.Head e |> Option.map (fun l -> l.Parent)) (Some b) "its parent is the boss"
            Expect.equal (Engine.childrenOf world e) [ b ] "the boss is the only one started from outside"
        testCase "a crash drops the message that did it, keeps the mail, and starts again from the last checkpoint" <| fun () ->
            let e, a = Engine.spawn (counterProps "c" 2) (fresh ())
            let e = e |> tell a [ Inc 1; Inc 1; Inc 1; Boom; Inc 10 ] |> quiet
            Expect.equal (counts a e) (Some 12) "2 from the checkpoint after two messages, the third 1 died with the crash, then 10"
            let l = liveOf a e
            Expect.equal (l.Restarts, l.Dropped) (1, 1) "restarted once, the one message dropped"
        testCase "without a checkpoint a restart begins again at the start" <| fun () ->
            let e, a = Engine.spawn (counterProps "c" 0) (fresh ())
            Expect.equal (counts a (e |> tell a [ Inc 4; Boom; Inc 1 ] |> quiet)) (Some 1) "4 is lost, the 1 behind the poison is not"
        testCase "a checkpoint that has failed it twice in a row is not used a third time" <| fun () ->
            let e, a = Engine.spawn (counterProps "c" 2) (fresh ())
            let e = e |> tell a [ Inc 1; Inc 1; Boom; Boom; Inc 5 ] |> quiet
            Expect.equal (counts a e) (Some 5) "the first crash goes back to 2, the second starts from the start: 0 and 5"
            Expect.equal (liveOf a e).Restarts 2 "two restarts"
        testCase "a start that raises is a failure like any other, and the supervisor gives up after its intensity" <| fun () ->
            let broken : Props<M> = Actor.defaults "broken" (fun _ -> failwith "cannot start")
            let e, p = Engine.spawn broken (Engine.create { Supervision.oneForOne with MaxRestarts = 3 })
            Expect.isTrue e.Failed "the root supervisor gave up"
            Expect.isFalse (Engine.isAlive p e) "and the actor is not there"
            Expect.isTrue e.Actors.IsEmpty "nothing is left running"
            let e', rest = Engine.run 10 e
            Expect.isTrue rest "a failed engine does nothing more"
            Expect.isTrue e'.Failed "and stays failed"
        testCase "one_for_one restarts the child that failed, one_for_all its brothers too, and the brother's state survives by its checkpoint" <| fun () ->
            let crash (supervise: Supervision) =
                let e, b = Engine.spawn (boss [ counterProps "a" 1; counterProps "b" 1 ] supervise) (fresh ())
                let e = quiet e
                match Engine.childrenOf b e with
                | [ ca; cb ] ->
                    let e = e |> tell cb [ Inc 7 ] |> tell ca [ Inc 1; Boom ] |> quiet
                    (liveOf ca e).Restarts, (liveOf cb e).Restarts, counts cb e
                | other -> failwith (sprintf "expected two children, there are %d" other.Length)
            Expect.equal (crash Supervision.oneForOne) (1, 0, Some 7) "only a"
            Expect.equal (crash Supervision.oneForAll) (1, 1, Some 7) "a and b, and b has its 7"
        testCase "more restarts than the window allows: the brothers end, the failure goes to the parent, which starts again and spawns its children anew" <| fun () ->
            let e, b = Engine.spawn (boss [ counterProps "c" 0 ] { Supervision.oneForOne with MaxRestarts = 2 }) (fresh ())
            let e = quiet e
            let c0 = (Engine.childrenOf b e).Head
            let e = e |> tell c0 [ Boom; Boom; Boom ] |> quiet
            Expect.isFalse (Engine.isAlive c0 e) "the old child is gone"
            match Engine.childrenOf b e with
            | [ c1 ] ->
                Expect.isTrue (c1 <> c0) "a new child, spawned by the boss that started again"
                Expect.equal (liveOf b e).Restarts 1 "the boss was restarted once, by its own supervisor"
                Expect.equal (counts c1 e) (Some 0) "and the new child starts from the start"
            | other -> failwith (sprintf "expected one child, there are %d" other.Length)
            Expect.isFalse e.Failed "the root did not give up"
        testCase "a parent that starts again is not told about the end of the children it lost" <| fun () ->
            let e, b = Engine.spawn (boss [ counterProps "c" 0 ] { Supervision.oneForOne with MaxRestarts = 0 }) (fresh ())
            let e = quiet e
            let c0 = (Engine.childrenOf b e).Head
            let e, said = e |> tell c0 [ Boom ] |> quiet |> sayings
            Expect.isTrue (Engine.isAlive b e) "the boss lives"
            Expect.equal said [] "nothing came of the old child: the boss starts from scratch"
        testCase "a temporary child is not started again, and the one who watches hears why" <| fun () ->
            let temp = { counterProps "t" 0 with Restart = Restart.Temporary }
            let e, b = Engine.spawn (boss [ temp ] Supervision.oneForOne) (fresh ())
            let e = quiet e
            let t = (Engine.childrenOf b e).Head
            let e, said = e |> tell t [ Boom ] |> quiet |> sayings
            Expect.isFalse (Engine.isAlive t e) "gone"
            Expect.equal said [ Gone(ExitReason.Crashed "boom") ] "and the boss was told what happened"
            Expect.equal (Engine.childrenOf b e) [] "it is no child any more"
        testCase "a normal end is told with Normal, and to watch an actor that is not there is told at once" <| fun () ->
            let e, b = Engine.spawn (boss [ counterProps "c" 0 ] Supervision.oneForOne) (fresh ())
            let e = quiet e
            let c = (Engine.childrenOf b e).Head
            let e, said = e |> tell b [ Kill c; Born 999 ] |> quiet |> sayings
            Expect.equal said [ Gone ExitReason.Normal; Gone ExitReason.NoSuchActor ] "ended by its parent, and no actor 999"
        testCase "an actor ends itself and its own children, and no other actor" <| fun () ->
            let e, b1 = Engine.spawn (boss [ counterProps "c" 0 ] Supervision.oneForOne) (fresh ())
            let e, b2 = Engine.spawn (boss [] Supervision.oneForOne) e
            let e = quiet e
            let c = (Engine.childrenOf b1 e).Head
            let e = e |> tell b2 [ Kill c ] |> quiet
            Expect.isTrue (Engine.isAlive c e) "a stranger cannot end it"
            let e = e |> tell b1 [ Kill c ] |> quiet
            Expect.isFalse (Engine.isAlive c e) "its parent can"
            Expect.equal (Engine.childrenOf b1 e) [] "and its place is free"
        testCase "stopping an actor ends its children, its timers and its name, and tells those who watch it" <| fun () ->
            let ticker : Props<M> =
                Actor.props "ticker" None () (fun _ msg () -> (), (match msg with Arm ms -> [ Effect.SetTimer("beat", ms, Pulse) ] | _ -> []))
            let e, b = Engine.spawn (boss [ counterProps "c" 0; ticker ] Supervision.oneForOne) (fresh ())
            let e, w = Engine.spawn (boss [] Supervision.oneForOne) e
            let e = quiet e
            let t = (Engine.childrenOf b e).[1]
            let e = e |> tell t [ Arm 100L ] |> tell w [ Born b ] |> quiet
            Expect.equal e.Timers.Length 1 "a timer is set"
            let e, said = Engine.stop b e |> quiet |> sayings
            Expect.equal (e.Actors |> List.map (fun l -> l.Pid)) [ w ] "only the watcher is left"
            Expect.equal (Engine.whereis "boss" e) None "the name of the boss is free (the watcher never had it)"
            Expect.isTrue e.Timers.IsEmpty "no timers"
            Expect.equal said [ Gone ExitReason.Normal ] "the watcher was told"
        testCase "timers deliver in time, are replaced by the same key, can be cancelled, and go with the actor" <| fun () ->
            let ticker : Props<M> =
                Actor.props "ticker" None 0 (fun _ msg n ->
                    match msg with
                    | Arm ms -> n, [ Effect.SetTimer("beat", ms, Pulse) ]
                    | Disarm -> n, [ Effect.CancelTimer "beat" ]
                    | Pulse -> n + 1, [ Effect.Send(world, Count(n + 1)); Effect.SetTimer("beat", 100L, Pulse) ]
                    | _ -> n, [])
            let at (t: int64) (e: Engine<M>) : Engine<M> * M list = Engine.advance t e |> quiet |> sayings
            let e, a = Engine.spawn ticker (fresh ())
            let e = e |> tell a [ Arm 100L; Arm 500L ] |> quiet
            Expect.equal e.Timers.Length 1 "the second Arm replaced the first"
            let e, said = at 100L e
            Expect.equal said [] "nothing at 100: it was set for 500"
            let e, said = at 500L e
            Expect.equal said [ Count 1 ] "once at 500"
            let e, said = at 600L e
            Expect.equal said [ Count 2 ] "and it re-armed itself for a hundred more"
            let e = e |> tell a [ Disarm ] |> quiet
            let e, said = at 5000L e
            Expect.equal said [] "cancelled: nothing"
            let e = e |> tell a [ Arm 10L ] |> quiet
            let e = Engine.stop a e
            let _, said = at 9000L e
            Expect.equal said [] "an actor that ended takes its timers with it"
        testCase "a full mailbox pushes out the oldest message, and counts it" <| fun () ->
            let e, a = Engine.spawn { counterProps "c" 0 with MailboxLimit = 2 } (fresh ())
            let e = tell a [ Inc 1; Inc 10; Inc 100 ] e
            Expect.equal (liveOf a e).Mailbox [ (world, Inc 10); (world, Inc 100) ] "the oldest is gone"
            Expect.equal (liveOf a e).Overflowed 1 "counted"
            Expect.equal (counts a (quiet e)) (Some 110) "the others were handled"
        testCase "what an actor asks for after it has ended itself is not done" <| fun () ->
            let leaves : Props<M> =
                Actor.props "leaves" None () (fun _ msg () ->
                    (), (match msg with Hush -> [ Effect.StopSelf; Effect.Spawn(counterProps "orphan" 0, None); Effect.SetTimer("t", 10L, Pulse) ] | _ -> []))
            let e, a = Engine.spawn leaves (fresh ())
            let e = e |> tell a [ Hush ] |> quiet
            Expect.isTrue e.Actors.IsEmpty "no orphan was spawned, nobody is left"
            Expect.isTrue e.Timers.IsEmpty "and no timer was set for the dead"
        testCase "hot upgrade: the new program reads the old state (and migrates it), the pid, the mail and the children stay" <| fun () ->
            let v2Text (s: string) (n: int) = string n + "|" + s
            let v2 : Persist<(int * string)> option =
                Actor.persist 2 (fun (n, tag) -> v2Text tag n) (fun version text ->
                    if version = 1 then Numbers.parseInt text |> Option.map (fun n -> n, "migrated")
                    else
                        let i = text.IndexOf '|'
                        if i < 0 then None else Numbers.parseInt (text.Substring(0, i)) |> Option.map (fun n -> n, text.Substring(i + 1)))
            let counterV2 : Props<M> =
                Actor.props "c" v2 (0, "fresh") (fun _ msg (n, tag) ->
                    match msg with
                    | Inc k -> (n + k, tag), []
                    | Get -> (n, tag), [ Effect.Reply(Count n) ]
                    | Note _ -> (n, tag), [ Effect.Reply(Note tag) ]
                    | _ -> (n, tag), [])
            let e, a = Engine.spawn (counterProps "c" 0) (fresh ())
            let e = e |> tell a [ Inc 5 ] |> quiet |> tell a [ Inc 1; Get ]
            let e = Engine.upgrade a counterV2 e
            Expect.equal (liveOf a e).Mailbox.Length 2 "the mail waits through the upgrade"
            let e, said = quiet e |> sayings
            Expect.equal said [ Count 6 ] "the 5 of the old version, read by the new one, and the 1 that waited"
            let e, said = e |> tell a [ Note "" ] |> quiet |> sayings
            Expect.equal said [ Note "migrated" ] "it knows it was read from version 1"
            // a version that cannot read the old state starts from its own start
            let unreadable : Props<M> = Actor.props "c" (Actor.persist 3 (fun (n: int) -> string n) (fun _ _ -> None)) 42 (fun _ msg n -> n, (match msg with Get -> [ Effect.Reply(Count n) ] | _ -> []))
            Expect.equal (counts a (Engine.upgrade a unreadable e)) (Some 42) "a snapshot it cannot read is not used"
        testCase "an upgrade of a parent keeps its children: it is not a restart" <| fun () ->
            let kids = [ counterProps "a" 0; counterProps "b" 0 ]
            let e, b = Engine.spawn (boss kids Supervision.oneForOne) (fresh ())
            let e = quiet e
            let before = Engine.childrenOf b e
            let e = Engine.upgrade b (boss kids Supervision.oneForOne) e |> quiet
            Expect.equal (Engine.childrenOf b e) before "the same children, not spawned again"
            Expect.equal (liveOf b e).Restarts 0 "and the boss counts no restart"
        testCase "a state that cannot be written does not stop the engine: the checkpoint stays the one before" <| fun () ->
            let fragile : Props<M> =
                let p =
                    Actor.props "f" (Actor.persist 1 (fun (n: int) -> if n = 3 then failwith "cannot write 3" else string n) (fun _ text -> Numbers.parseInt text)) 0 (fun _ msg n ->
                        match msg with
                        | Inc k -> n + k, []
                        | Get -> n, [ Effect.Reply(Count n) ]
                        | _ -> failwith "boom")
                { p with CheckpointEvery = 1 }
            let e, a = Engine.spawn fragile (fresh ())
            let e = e |> tell a [ Inc 1; Inc 1; Inc 1; Boom ] |> quiet
            Expect.equal (counts a e) (Some 2) "the state of the third message could not be kept: the engine went back to the second"
        testCase "a seeded world of actors that crash, queue up and overflow: every message is counted, and the same seed gives the same run" <| fun () ->
            let storm (seed: int) =
                let mutable rng = uint32 seed * 2654435761u + 7u
                let mutable e = fresh ()
                let pids = ResizeArray<Pid>()
                for i in 1 .. 4 do
                    let p = { counterProps ("c" + string i) 3 with MailboxLimit = 5 }
                    let e1, pid = Engine.spawn p e
                    e <- e1
                    pids.Add pid
                let sent = Array.zeroCreate<int> 4
                let bad = ResizeArray<string>()
                for step in 1 .. 90 do
                    rng <- nextSeed rng
                    let who = int (rng >>> 8) % 4
                    rng <- nextSeed rng
                    let r = int (rng >>> 8) % 100
                    e <- Engine.send world pids.[who] (if r < 15 then Boom elif r < 30 then Get else Inc(1 + r % 5)) e
                    sent.[who] <- sent.[who] + 1
                    rng <- nextSeed rng
                    // sometimes the engine works a little, so that mail piles up and the limit is reached
                    if int (rng >>> 8) % 3 = 0 then e <- fst (Engine.run (1 + int (rng >>> 12) % 4) e)
                    for i in 0 .. 3 do
                        let l = liveOf pids.[i] e
                        if sent.[i] <> l.Handled + l.Dropped + l.Overflowed + l.Mailbox.Length then bad.Add(sprintf "seed %d step %d actor %d: %d sent, %d accounted" seed step i sent.[i] (l.Handled + l.Dropped + l.Overflowed + l.Mailbox.Length))
                e <- fst (Engine.run 100000 e)
                for i in 0 .. 3 do
                    let l = liveOf pids.[i] e
                    if not l.Mailbox.IsEmpty || sent.[i] <> l.Handled + l.Dropped + l.Overflowed then bad.Add(sprintf "seed %d end, actor %d" seed i)
                if e.Failed then bad.Add(sprintf "seed %d: the engine gave up" seed)
                List.ofSeq bad, snd (Engine.drain e)
            for seed in seeds do
                let bad, out = storm seed
                Expect.equal bad [] (sprintf "seed %d: nothing is lost without a count" seed)
                Expect.equal (snd (storm seed)) out (sprintf "seed %d: the run replays" seed)
    ]

// ── the kernel: processes that are modules with an instance of their own ──

let private modA : ModuleRef = { Name = "app"; Version = 1 }
let private modB : ModuleRef = { Name = "app"; Version = 2 }

let private boot (spec: Spec) : Kernel<string> * Pid =
    let k, pid, _ = Kernel.spawn 0L spec (Kernel.create 100L)
    k, pid

let private procOf (pid: Pid) (k: Kernel<string>) : Proc<string> =
    match Kernel.tryFind pid k with
    | Some p -> p
    | None -> failwith "no such process"

let private feed (now: int64) (ev: KernelEvent<string>) (k: Kernel<string>) : Kernel<string> = fst (Kernel.update now ev k)

let private upAt (now: int64) (pid: Pid) (k: Kernel<string>) : Kernel<string> = feed now (Up pid) k

let private snap (text: string) : Snapshot = { Schema = 1; State = text }

let private kernel =
    testList "Actors.Kernel" [
        testCase "a process starts, takes its messages one at a time and in order, and is handed the next when the one before is handled" <| fun () ->
            let k, pid, cmds = Kernel.spawn 0L (Spec.make "app" modA) (Kernel.create 100L)
            Expect.equal cmds [ StartProc(pid, modA, None) ] "started from its init"
            let k, c = Kernel.update 1L (Send(pid, "a")) k
            Expect.equal c [] "not up yet: the message waits"
            let k, c = Kernel.update 2L (Up pid) k
            Expect.equal c [ Deliver(pid, 1, "a") ] "up: the first goes out"
            let k, c = Kernel.update 3L (Send(pid, "b")) k
            Expect.equal c [] "the second waits: one at a time"
            let k, c = Kernel.update 4L (Handled(pid, 1)) k
            Expect.equal c [ Deliver(pid, 2, "b") ] "the next is handed out when the one before is handled"
            Expect.equal (procOf pid k).LastMs 2L "how long the handler took"
        testCase "an answer to a message of an earlier life, or a second answer, changes nothing" <| fun () ->
            let k, pid = boot (Spec.make "app" modA)
            let k = k |> upAt 1L pid |> feed 2L (Send(pid, "a")) |> feed 2L (Send(pid, "b"))
            let k, c = Kernel.update 3L (Handled(pid, 7)) k
            Expect.equal c [] "no such message"
            let k, c = Kernel.update 4L (Handled(pid, 1)) k
            Expect.equal c [ Deliver(pid, 2, "b") ] "the right one"
            let k', c = Kernel.update 5L (Handled(pid, 1)) k
            Expect.equal c [] "a second answer"
            Expect.equal (procOf pid k').Handled 1 "is not counted"
        testCase "the watchdog kills a process that holds a message too long: the message is dropped, the mail waits for the new instance" <| fun () ->
            let k, pid = boot { Spec.make "app" modA with BudgetMs = 1000L }
            let k = upAt 1L pid k
            let k, _ = Kernel.update 10L (Send(pid, "a")) k
            let k, _ = Kernel.update 11L (Send(pid, "b")) k
            let k, c = Kernel.update 500L Tick k
            Expect.equal c [] "within the budget"
            let k, c = Kernel.update 1011L Tick k
            Expect.equal c [ StopProc pid; Notify(pid, Notice.TimedOut); StartProc(pid, modA, None); Notify(pid, Notice.Restarted) ] "killed, started again"
            let p = procOf pid k
            Expect.equal (p.Dropped, p.Mailbox, p.Status) (1, [ "b" ], ProcStatus.Starting) "the suspect is dropped, the next waits"
            let _, c = Kernel.update 1020L (Up pid) k
            Expect.equal c [ Deliver(pid, 2, "b") ] "and goes to the new instance"
        testCase "a module that does not come up within the start budget is killed too" <| fun () ->
            let k, pid = boot (Spec.make "app" modA)
            let _, c = Kernel.update 101L Tick k
            Expect.equal c [ StopProc pid; Notify(pid, Notice.TimedOut); StartProc(pid, modA, None); Notify(pid, Notice.Restarted) ] "after 100 ms"
        testCase "a restart goes on from the last state the process handed over, unless that has failed it twice in a row" <| fun () ->
            let k, pid = boot (Spec.make "app" modA)
            let k = upAt 1L pid k
            let k, _ = Kernel.update 2L (Checkpointed(pid, snap "s1")) k
            let k, c = Kernel.update 3L (Crashed pid) k
            Expect.equal c [ StopProc pid; Notify(pid, Notice.Trapped); StartProc(pid, modA, Some(snap "s1")); Notify(pid, Notice.Restarted) ] "from its state"
            let k, c = Kernel.update 4L (Crashed pid) k
            Expect.equal c [ StopProc pid; Notify(pid, Notice.Trapped); StartProc(pid, modA, None); Notify(pid, Notice.Restarted) ] "twice in a row: from the start"
            Expect.equal (procOf pid k).Checkpoint None "and the state that killed it is gone"
        testCase "the shell can end a process from outside: it is a failure like any other, and the supervisor starts it again from its state" <| fun () ->
            let k, pid = boot (Spec.make "app" modA)
            let k = upAt 1L pid k
            let k, _ = Kernel.update 2L (Checkpointed(pid, snap "s1")) k
            let k, _ = Kernel.update 3L (Send(pid, "a")) k
            let k, _ = Kernel.update 3L (Send(pid, "b")) k
            let k, c = Kernel.update 4L (KernelEvent.Kill pid) k
            Expect.equal c [ StopProc pid; Notify(pid, Notice.Killed); StartProc(pid, modA, Some(snap "s1")); Notify(pid, Notice.Restarted) ] "ended, and started again from what it handed over"
            let p = procOf pid k
            Expect.equal (p.Status, p.Dropped, p.Mailbox, p.Restarts) (ProcStatus.Starting, 1, [ "b" ], 1) "the message it was handling is the suspect, the next waits"
            let _, c = Kernel.update 5L (Up pid) k
            Expect.equal c [ Deliver(pid, 2, "b") ] "and goes to the new instance"
        testCase "a process that is ended more often than its supervisor allows is given up, and a process that is given up or not there is not ended again" <| fun () ->
            let k, pid = boot { Spec.make "app" modA with MaxRestarts = 1 }
            let k = upAt 1L pid k
            let k, c = Kernel.update 2L (KernelEvent.Kill pid) k
            Expect.equal c [ StopProc pid; Notify(pid, Notice.Killed); StartProc(pid, modA, None); Notify(pid, Notice.Restarted) ] "the first end is a restart"
            let k, c = Kernel.update 3L (KernelEvent.Kill pid) k
            Expect.equal c [ StopProc pid; Notify(pid, Notice.Killed); Notify(pid, Notice.GivenUp) ] "the second within the window is more than one restart allows, also for an instance that was still starting"
            Expect.equal (procOf pid k).Status ProcStatus.Stopped "given up"
            Expect.equal (snd (Kernel.update 4L (KernelEvent.Kill pid) k)) [] "a process that is given up is not ended again"
            Expect.equal (snd (Kernel.update 5L (KernelEvent.Kill 99) k)) [] "and one that is not there neither"
        testCase "a message handled in between ends the run of failures" <| fun () ->
            let k, pid = boot (Spec.make "app" modA)
            let k = upAt 1L pid k
            let k, _ = Kernel.update 2L (Checkpointed(pid, snap "s1")) k
            let k, _ = Kernel.update 3L (Crashed pid) k
            let k = upAt 4L pid k
            let k, _ = Kernel.update 5L (Send(pid, "a")) k
            let k, _ = Kernel.update 6L (Handled(pid, 1)) k
            let _, c = Kernel.update 7L (Crashed pid) k
            Expect.equal c [ StopProc pid; Notify(pid, Notice.Trapped); StartProc(pid, modA, Some(snap "s1")); Notify(pid, Notice.Restarted) ] "the state is used again"
        testCase "more restarts than the window allows: the process is not started again, and what waited is counted as discarded" <| fun () ->
            let k, pid = boot { Spec.make "app" modA with MaxRestarts = 1 }
            let k = upAt 1L pid k
            let k, _ = Kernel.update 2L (Send(pid, "a")) k
            let k, _ = Kernel.update 3L (Send(pid, "b")) k
            let k, _ = Kernel.update 4L (Crashed pid) k
            let k = upAt 5L pid k
            let k, _ = Kernel.update 6L (Send(pid, "c")) k
            let k, c = Kernel.update 7L (Crashed pid) k
            Expect.equal c [ StopProc pid; Notify(pid, Notice.Trapped); Notify(pid, Notice.GivenUp) ] "given up"
            let p = procOf pid k
            Expect.equal (p.Status, p.Dropped, p.Discarded, p.Mailbox) (ProcStatus.Stopped, 2, 1, []) "a and b were the suspects, c was waiting"
            let k, c = Kernel.update 8L (Send(pid, "d")) k
            Expect.equal (c, (procOf pid k).Mailbox) ([], []) "a stopped process takes nothing"
        testCase "a full mailbox pushes out the oldest message, and counts it" <| fun () ->
            let k, pid = boot { Spec.make "app" modA with MailboxLimit = 2 }
            let k = upAt 1L pid k
            let k = [ "a"; "b"; "c"; "d" ] |> List.fold (fun s m -> fst (Kernel.update 2L (Send(pid, m)) s)) k
            let p = procOf pid k
            Expect.equal (p.Mailbox, p.Overflowed) ([ "c"; "d" ], 1) "a is in flight, b was pushed out"
        testCase "an upgrade of an idle process: ask for its state, swap, the mail waits for the new instance" <| fun () ->
            let k, pid = boot (Spec.make "app" modA)
            let k = upAt 1L pid k
            let k, c = Kernel.update 2L (Upgrade(pid, modB)) k
            Expect.equal c [ AskSnapshot pid ] "asked"
            let k, c = Kernel.update 3L (Send(pid, "x")) k
            Expect.equal c [] "nothing is handed out meanwhile"
            let k, c = Kernel.update 4L (Checkpointed(pid, snap "s")) k
            Expect.equal c [ StopProc pid; StartProc(pid, modB, Some(snap "s")); Notify(pid, Notice.Upgraded) ] "swapped, from its own state"
            Expect.equal (procOf pid k).Module modB "it runs the new one now"
            let _, c = Kernel.update 5L (Up pid) k
            Expect.equal c [ Deliver(pid, 1, "x") ] "the mail goes to the new instance"
        testCase "an upgrade of a busy process waits for the message that is being handled" <| fun () ->
            let k, pid = boot (Spec.make "app" modA)
            let k = upAt 1L pid k
            let k, _ = Kernel.update 2L (Send(pid, "a")) k
            let k, c = Kernel.update 3L (Upgrade(pid, modB)) k
            Expect.equal c [] "not yet"
            Expect.equal (Kernel.statusText (procOf pid k).Status) "upgrading (finishing a message)" "it says so"
            let k, c = Kernel.update 4L (Handled(pid, 1)) k
            Expect.equal c [ AskSnapshot pid ] "now its state"
            let _, c = Kernel.update 5L (Checkpointed(pid, snap "s")) k
            Expect.equal c [ StopProc pid; StartProc(pid, modB, Some(snap "s")); Notify(pid, Notice.Upgraded) ] "and the swap"
        testCase "an upgrade that takes too long ends the process, and the new program is the one that starts" <| fun () ->
            let k, pid = boot { Spec.make "app" modA with BudgetMs = 1000L }
            let k = upAt 1L pid k
            let k, _ = Kernel.update 2L (Checkpointed(pid, snap "s0")) k
            let k, _ = Kernel.update 10L (Upgrade(pid, modB)) k
            let k, c = Kernel.update 1500L Tick k
            Expect.equal c [ StopProc pid; Notify(pid, Notice.TimedOut); StartProc(pid, modB, Some(snap "s0")); Notify(pid, Notice.Restarted) ] "from the state it handed over before"
            Expect.equal (procOf pid k).Module modB "the new one"
        testCase "an upgrade is refused for the version it runs already, and for a process that is not in a state to take one" <| fun () ->
            let k, pid = boot (Spec.make "app" modA)
            let _, c = Kernel.update 1L (Upgrade(pid, modB)) k
            Expect.equal c [ Notify(pid, Notice.UpgradeRefused) ] "it is still starting"
            let k = upAt 2L pid k
            let _, c = Kernel.update 3L (Upgrade(pid, modA)) k
            Expect.equal c [ Notify(pid, Notice.UpgradeRefused) ] "the same version"
            let k, _ = Kernel.update 4L (Upgrade(pid, modB)) k
            let _, c = Kernel.update 5L (Upgrade(pid, { modB with Version = 3 })) k
            Expect.equal c [ Notify(pid, Notice.UpgradeRefused) ] "one upgrade is under way"
        testCase "a process that is closed is gone, and the events that are still on their way to it do nothing" <| fun () ->
            let k, pid = boot (Spec.make "app" modA)
            let k = upAt 1L pid k
            let k, c = Kernel.update 2L (Close pid) k
            Expect.equal c [ StopProc pid ] "its instance ends"
            Expect.isTrue k.Procs.IsEmpty "and it is not listed"
            let events : KernelEvent<string> list = [ Send(pid, "late"); Handled(pid, 1); Crashed pid; Up pid; Tick ]
            Expect.isTrue (events |> List.forall (fun ev -> snd (Kernel.update 3L ev k) = [])) "nothing"
        testCase "a seeded world of processes that crash, answer late, are upgraded, ended from outside and killed by the watchdog: every message is counted, and the rules of the states hold" <| fun () ->
            let drive (seed: int) : string list =
                let mutable rng = uint32 seed * 2654435761u + 11u
                let mutable now = 0L
                let mutable sent = 0
                let spec = { Spec.make "app" modA with BudgetMs = 50L; MaxRestarts = 100000; MailboxLimit = 4 }
                let k0, pid = boot spec
                let mutable k = k0
                let bad = ResizeArray<string>()
                for step in 1 .. 300 do
                    rng <- nextSeed rng
                    let r = int (rng >>> 8) % 100
                    now <- now + int64 (1 + r % 7)
                    let p = procOf pid k
                    let ev : KernelEvent<string> =
                        if r < 35 then Send(pid, string step)
                        elif r < 60 then (if p.Status = ProcStatus.Starting then Up pid else Handled(pid, p.InFlight))
                        elif r < 66 then Crashed pid
                        elif r < 72 then Upgrade(pid, (if p.Module = modA then modB else modA))
                        elif r < 78 then Checkpointed(pid, snap (string step))
                        elif r < 85 then Handled(pid, p.Seq + 5)
                        elif r < 93 then Tick
                        else KernelEvent.Kill pid
                    (match ev with Send _ -> sent <- sent + 1 | _ -> ())
                    k <- fst (Kernel.update now ev k)
                    let q = procOf pid k
                    let accounted = q.Handled + q.Dropped + q.Overflowed + q.Discarded + q.Mailbox.Length + (if q.InFlight <> 0 then 1 else 0)
                    if sent <> accounted then bad.Add(sprintf "seed %d step %d: %d sent, %d accounted" seed step sent accounted)
                    (match q.Status with
                     | ProcStatus.Idle when not q.Mailbox.IsEmpty -> bad.Add(sprintf "seed %d step %d: idle with mail" seed step)
                     | ProcStatus.Busy when q.InFlight = 0 -> bad.Add(sprintf "seed %d step %d: busy with nothing in flight" seed step)
                     | ProcStatus.Starting | ProcStatus.Down when q.InFlight <> 0 -> bad.Add(sprintf "seed %d step %d: a message in flight to a process that is not up" seed step)
                     | _ -> ())
                List.ofSeq bad
            for seed in seeds do
                Expect.equal (drive seed) [] (sprintf "seed %d" seed)
    ]

let suites : Test list = [ supervisor; pool; engine; kernel ]
