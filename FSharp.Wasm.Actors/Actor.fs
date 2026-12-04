namespace FSharp.Wasm.Actors

// Actors the way Erlang has them, as a state machine.  An actor is a behaviour: a function of the message it is given that says what it does next (the effects, as data: send, spawn, set a timer,
// watch another actor, reply) and how it behaves from then on.  The `Engine` holds the actors, their mailboxes, their supervisors and the timers, and runs them one message at a time, fairly,
// without a thread; it does not touch the world: what an actor sends to the world (`Engine.world`) is the engine's output, and what the world has to say is a message sent in.  So it runs under
// .NET and as WebAssembly GC, and a whole run can be replayed from its inputs.
//
// The rules that make an actor easy to reason about:
//   - nothing is shared: an actor has its state in its behaviour, and the only way to reach another actor is a message;
//   - nothing blocks: `Send` puts a message in a mailbox and goes on; an answer is a message too (`Reply`);
//   - one message at a time, in the order of arrival, and a round of the engine gives each actor with mail one message, in the order of the pids;
//   - an actor that fails (its handler raises) is the business of its parent: the supervisor of its parent restarts it from its last checkpoint, or from the beginning, and goes on with the mail that
//     waits (the message that was being handled is dropped: it is the suspect).
// A handler that takes long cannot be interrupted here, because it is the engine's own thread; what takes long is a task for another instance (see `Kernel`, which watches those).

/// The number of an actor.  The engine hands them out and never uses one twice.  0 is the world: what is sent there leaves the engine.
type Pid = int

/// What an actor handed over of its own state: the version of the layout it is written in (so that a newer version of the program can read an older one), and the state as text.
type Snapshot = { Schema: int; State: string }

/// Why an actor is gone.
[<RequireQualifiedAccess>]
type ExitReason =
    /// it stopped itself, or its parent stopped it
    | Normal
    /// its handler or its start raised, and it is not started again (it is `Temporary`, or its supervisor gave up)
    | Crashed of string
    /// its supervisor made more restarts than it may: the failure went up to the parent
    | GivenUp
    /// the actor that was to be watched is not there
    | NoSuchActor

/// What a handler may know: who it is, who sent the message it is handling, and the time of the engine (ms).
type Cx = { Self: Pid; Sender: Pid; Now: int64 }

/// How the children of an actor are supervised: what happens to the others when one dies, and how many restarts within a window the supervisor allows before it gives up and the failure goes up.
type Supervision = { Strategy: Strategy; MaxRestarts: int; WindowMs: int64 }

module Supervision =
    let oneForOne : Supervision = { Strategy = OneForOne; MaxRestarts = 3; WindowMs = 10000L }
    let oneForAll : Supervision = { Strategy = OneForAll; MaxRestarts = 3; WindowMs = 10000L }

/// What a supervisor does when a child ends.
[<RequireQualifiedAccess>]
type Restart =
    /// started again by its supervisor after a failure (an actor that ends itself, or is ended, is gone)
    | Permanent
    /// never started again: a one-off task
    | Temporary

/// Why an actor is started: the first time; again after it failed (its children are gone, it spawns them again; the state is the last checkpoint, if it had one); or replaced by a newer
/// version of its program (its children stay, the state is the one of the old version).
[<RequireQualifiedAccess>]
type Boot =
    | Fresh
    | Restarted of Snapshot option
    | Upgraded of Snapshot option

/// What an actor asks the engine to do.
[<RequireQualifiedAccess>]
type Effect<'Msg> =
    | Send of Pid * 'Msg
    /// to the actor that has this name (a message to a name nobody has is a dead letter)
    | SendNamed of string * 'Msg
    /// to the sender of the message that is being handled
    | Reply of 'Msg
    /// a new actor below this one; the function makes the message that tells this actor the child's number
    | Spawn of Props<'Msg> * (Pid -> 'Msg) option
    /// end an actor: itself or one of its children (any other is left alone)
    | Stop of Pid
    | StopSelf
    /// deliver the message to this actor after the time; a timer with the same key is replaced
    | SetTimer of key: string * afterMs: int64 * 'Msg
    | CancelTimer of key: string
    /// tell this actor with a message when that one ends
    | Monitor of Pid * (ExitReason -> 'Msg)

/// How an actor is made and run.
and Props<'Msg> =
    { /// "" for none; an actor with a name is found by it
      Name: string
      Restart: Restart
      /// how its own children are supervised
      Supervise: Supervision
      /// the messages that may wait: when one more comes the oldest is dropped
      MailboxLimit: int
      /// after every n messages the engine keeps the actor's snapshot, for a restart to start from (0: never)
      CheckpointEvery: int
      Start: Boot -> Step<'Msg> }

and Behaviour<'Msg> =
    { Receive: Cx -> 'Msg -> Step<'Msg>
      /// the state as it is now, for a checkpoint or an upgrade; `None` for an actor that has nothing to keep
      Save: unit -> Snapshot option }

/// What an actor does with a message: how it behaves from now on, and what it asks for.
and Step<'Msg> = { Next: Behaviour<'Msg>; Effects: Effect<'Msg> list }

/// How a state is written down and read again: a version of the layout, the text, and a reader that can take an older version (a migration is a reader that knows it).
type Persist<'S> =
    { Version: int
      Encode: 'S -> string
      Decode: int -> string -> 'S option }

module Actor =
    let step (next: Behaviour<'Msg>) (effects: Effect<'Msg> list) : Step<'Msg> = { Next = next; Effects = effects }

    /// An actor with a state: `handle` gets the state and the message and returns the new state and the effects.
    let rec behave (persist: Persist<'S> option) (handle: Cx -> 'Msg -> 'S -> 'S * Effect<'Msg> list) (state: 'S) : Behaviour<'Msg> =
        { Receive = (fun cx msg -> let state', effects = handle cx msg state in { Next = behave persist handle state'; Effects = effects })
          Save = (fun () -> persist |> Option.map (fun p -> ({ Schema = p.Version; State = p.Encode state }: Snapshot))) }

    let defaults (name: string) (start: Boot -> Step<'Msg>) : Props<'Msg> =
        { Name = name; Restart = Restart.Permanent; Supervise = Supervision.oneForOne; MailboxLimit = 1024; CheckpointEvery = 0; Start = start }

    /// The state an actor starts with: its own initial state, or the one it was handed over (read by `persist`, which may migrate an older version); a snapshot it cannot read is not used.
    let private resume (persist: Persist<'S> option) (init: 'S) (snap: Snapshot option) : 'S =
        match persist, snap with
        | Some p, Some s -> (match p.Decode s.Schema s.State with Some st -> st | None -> init)
        | _ -> init

    /// Props of an actor with a state and no children: it starts from `init`, or from the snapshot of a restart or an upgrade.
    let props (name: string) (persist: Persist<'S> option) (init: 'S) (handle: Cx -> 'Msg -> 'S -> 'S * Effect<'Msg> list) : Props<'Msg> =
        defaults name (fun boot ->
            let snap = match boot with Boot.Fresh -> None | Boot.Restarted s -> s | Boot.Upgraded s -> s
            step (behave persist handle (resume persist init snap)) [])

    /// Props of an actor with a state that also does something when it starts (spawns children, sets a timer); `onStart` gets the boot and the state it starts with and returns the effects.
    let propsWith (name: string) (persist: Persist<'S> option) (init: 'S) (onStart: Boot -> 'S -> Effect<'Msg> list) (handle: Cx -> 'Msg -> 'S -> 'S * Effect<'Msg> list) : Props<'Msg> =
        defaults name (fun boot ->
            let snap = match boot with Boot.Fresh -> None | Boot.Restarted s -> s | Boot.Upgraded s -> s
            let state = resume persist init snap
            step (behave persist handle state) (onStart boot state))

    /// The state as text: `encode` writes it in the layout of `version`, `decode` reads a layout of any version (which is the migration, when an older one has to be read).
    let persist (version: int) (encode: 'S -> string) (decode: int -> string -> 'S option) : Persist<'S> option =
        Some { Version = version; Encode = encode; Decode = decode }

/// An actor as the engine has it.
type Live<'Msg> =
    { Pid: Pid
      /// 0 for an actor that was started from outside
      Parent: Pid
      Props: Props<'Msg>
      Behaviour: Behaviour<'Msg>
      /// the messages waiting, oldest first: who sent each, and what
      Mailbox: (Pid * 'Msg) list
      /// its children, and the restarts they have made lately
      Kids: Supervisor<Pid>
      /// who is told with a message when it ends
      Watchers: (Pid * (ExitReason -> 'Msg)) list
      Checkpoint: Snapshot option
      Handled: int
      Restarts: int
      /// failures in a row without a message handled in between: after two the checkpoint is not used again
      Streak: int
      /// messages that were being handled when the actor failed
      Dropped: int
      /// messages pushed out of a full mailbox
      Overflowed: int }

type Timer<'Msg> = { Owner: Pid; Key: string; Due: int64; Fire: 'Msg }

type Engine<'Msg> =
    { Actors: Live<'Msg> list
      NextPid: int
      Now: int64
      /// the supervisor of the actors that are started from outside
      Root: Supervisor<Pid>
      Timers: Timer<'Msg> list
      Names: (string * Pid) list
      /// what the actors sent to the world: who sent it, and what, oldest first
      Outbox: (Pid * 'Msg) list
      /// messages to an actor that is not there
      DeadLetters: int
      /// the root supervisor gave up: nothing more runs
      Failed: bool }

module Engine =
    /// The world: what is sent to this number leaves the engine.
    let world : Pid = 0

    let create (root: Supervision) : Engine<'Msg> =
        let sup, _ = Supervisor.create root.Strategy root.MaxRestarts root.WindowMs []
        { Actors = []; NextPid = 1; Now = 0L; Root = sup; Timers = []; Names = []; Outbox = []; DeadLetters = 0; Failed = false }

    let find (pid: Pid) (e: Engine<'Msg>) : Live<'Msg> option = e.Actors |> List.tryFind (fun a -> a.Pid = pid)
    let isAlive (pid: Pid) (e: Engine<'Msg>) : bool = e.Actors |> List.exists (fun a -> a.Pid = pid)
    let whereis (name: string) (e: Engine<'Msg>) : Pid option = e.Names |> List.tryFind (fun (n, _) -> n = name) |> Option.map snd

    /// The children of an actor, by pid (of the root: the actors started from outside).
    let childrenOf (pid: Pid) (e: Engine<'Msg>) : Pid list =
        if pid = world then e.Root.Children else (match find pid e with Some a -> a.Kids.Children | None -> [])

    let private attempt (f: unit -> 'a) : Result<'a, string> =
        try Ok(f ()) with ex -> Error ex.Message

    /// The state of a behaviour as a snapshot, or what the actor had before when it cannot be written (an encoder that raises must not stop the engine).
    let private save (b: Behaviour<'Msg>) (before: Snapshot option) : Snapshot option =
        match attempt b.Save with
        | Ok(Some s) -> Some s
        | _ -> before

    let private put (a: Live<'Msg>) (e: Engine<'Msg>) : Engine<'Msg> =
        { e with Actors = e.Actors |> List.map (fun x -> if x.Pid = a.Pid then a else x) }

    /// The supervisor of the children of `parent`, and the way to put it back.
    let private supOf (parent: Pid) (e: Engine<'Msg>) : Supervisor<Pid> =
        if parent = world then e.Root else (match find parent e with Some a -> a.Kids | None -> e.Root)

    let private setSup (parent: Pid) (sup: Supervisor<Pid>) (e: Engine<'Msg>) : Engine<'Msg> =
        if parent = world then { e with Root = sup }
        else (match find parent e with Some a -> put { a with Kids = sup } e | None -> e)

    /// A message into a mailbox (or out to the world, or into the dead letters).
    let private enqueue (from: Pid) (target: Pid) (msg: 'Msg) (e: Engine<'Msg>) : Engine<'Msg> =
        if target = world then { e with Outbox = e.Outbox @ [ from, msg ] }
        else
            match find target e with
            | None -> { e with DeadLetters = e.DeadLetters + 1 }
            | Some a ->
                let full = a.Mailbox.Length >= max 1 a.Props.MailboxLimit
                let waiting = if full then List.tail a.Mailbox else a.Mailbox
                put { a with Mailbox = waiting @ [ from, msg ]; Overflowed = a.Overflowed + (if full then 1 else 0) } e

    /// A behaviour that is there until the first start has run (a message to the actor waits in its mailbox).
    let private notStarted () : Behaviour<'Msg> = { Receive = (fun _ _ -> failwith "the actor has not started"); Save = (fun () -> None) }

    /// No actor is spared: `remove` tells every watcher.
    let private everyone : Pid = -1

    /// The actor is gone for good: its children first, then its timers, its name, its place in its parent's supervisor, and the actors that watch it are told, all but `silent` (a parent that
    /// is itself being stopped or started again has no use for the news of its children, which it would find in its mailbox afterwards).
    let rec private remove (silent: Pid) (pid: Pid) (reason: ExitReason) (e: Engine<'Msg>) : Engine<'Msg> =
        match find pid e with
        | None -> e
        | Some a ->
            let e1 = childrenOf pid e |> List.fold (fun s c -> remove pid c ExitReason.Normal s) e
            let e2 =
                { e1 with
                    Actors = e1.Actors |> List.filter (fun x -> x.Pid <> pid)
                    Timers = e1.Timers |> List.filter (fun t -> t.Owner <> pid)
                    Names = e1.Names |> List.filter (fun (_, p) -> p <> pid) }
            let sup = supOf a.Parent e2
            let e3 = setSup a.Parent { sup with Children = sup.Children |> List.filter (fun c -> c <> pid) } e2
            a.Watchers |> List.fold (fun s (watcher, toMsg) -> if watcher = silent then s else enqueue pid watcher (toMsg reason) s) e3

    /// The children of an actor are gone (it is being started again, and its init spawns them anew), the actor stays.
    let private removeKids (pid: Pid) (e: Engine<'Msg>) : Engine<'Msg> =
        childrenOf pid e |> List.fold (fun s c -> remove pid c ExitReason.Normal s) e

    let rec private applyAll (pid: Pid) (sender: Pid) (effects: Effect<'Msg> list) (e: Engine<'Msg>) : Engine<'Msg> =
        effects |> List.fold (fun s fx -> apply pid sender fx s) e

    and private apply (pid: Pid) (sender: Pid) (fx: Effect<'Msg>) (e: Engine<'Msg>) : Engine<'Msg> =
        match fx with
        | Effect.Send(target, msg) -> enqueue pid target msg e
        | Effect.SendNamed(name, msg) -> (match whereis name e with Some t -> enqueue pid t msg e | None -> { e with DeadLetters = e.DeadLetters + 1 })
        | Effect.Reply msg -> enqueue pid sender msg e
        // an actor that has ended itself earlier in the same list has no children to give
        | Effect.Spawn _ when not (isAlive pid e) -> e
        | Effect.Spawn(props, onSpawned) ->
            let e1, child = spawnUnder pid props e
            (match onSpawned with Some f when isAlive child e1 -> enqueue child pid (f child) e1 | _ -> e1)
        | Effect.Stop target ->
            // an actor ends itself and its own children; it does not end other actors
            if target = pid || List.contains target (childrenOf pid e) then remove everyone target ExitReason.Normal e else e
        | Effect.StopSelf -> remove everyone pid ExitReason.Normal e
        | Effect.SetTimer(key, after, msg) ->
            if isAlive pid e then { e with Timers = (e.Timers |> List.filter (fun t -> not (t.Owner = pid && t.Key = key))) @ [ { Owner = pid; Key = key; Due = e.Now + after; Fire = msg } ] } else e
        | Effect.CancelTimer key -> { e with Timers = e.Timers |> List.filter (fun t -> not (t.Owner = pid && t.Key = key)) }
        | Effect.Monitor(target, toMsg) ->
            match find target e with
            | Some t -> put { t with Watchers = t.Watchers @ [ pid, toMsg ] } e
            | None -> if isAlive pid e then enqueue target pid (toMsg ExitReason.NoSuchActor) e else e

    /// Run the start of an actor (its first, or after a failure, or after an upgrade) and apply what it asks for.  A start that raises is a failure like any other.
    and private launch (pid: Pid) (boot: Boot) (e: Engine<'Msg>) : Engine<'Msg> =
        match find pid e with
        | None -> e
        | Some a ->
            match attempt (fun () -> a.Props.Start boot) with
            | Ok st -> applyAll pid world st.Effects (put { a with Behaviour = st.Next } e)
            | Error why -> failed pid why e

    /// An actor below `parent`: registered with the supervisor of its parent, started, and found by its name if the name was free.
    and private spawnUnder (parent: Pid) (props: Props<'Msg>) (e: Engine<'Msg>) : Engine<'Msg> * Pid =
        let pid = e.NextPid
        let kids, _ = Supervisor.create props.Supervise.Strategy props.Supervise.MaxRestarts props.Supervise.WindowMs []
        let a =
            { Pid = pid; Parent = parent; Props = props; Behaviour = notStarted (); Mailbox = []; Kids = kids; Watchers = []; Checkpoint = None
              Handled = 0; Restarts = 0; Streak = 0; Dropped = 0; Overflowed = 0 }
        let sup = supOf parent e
        let free = props.Name <> "" && (whereis props.Name e).IsNone
        let e1 =
            { e with Actors = e.Actors @ [ a ]; NextPid = pid + 1; Names = (if free then e.Names @ [ props.Name, pid ] else e.Names) }
            |> setSup parent { sup with Children = sup.Children @ [ pid ] }
        launch pid Boot.Fresh e1, pid

    /// An actor failed.  Its parent's supervisor decides: the actor is started again (the others too, with one_for_all), or the supervisor gives up and the failure goes up to the parent.
    and private failed (pid: Pid) (why: string) (e: Engine<'Msg>) : Engine<'Msg> =
        match find pid e with
        | None -> e
        | Some a ->
            let reason = ExitReason.Crashed why
            match a.Props.Restart with
            | Restart.Temporary -> remove everyone pid reason e
            | _ ->
                let a' = { a with Streak = a.Streak + 1 }
                let e1 = put a' e
                let sup, commands = Supervisor.exited e.Now pid (supOf a.Parent e1)
                let e2 = setSup a.Parent sup e1
                if List.contains SupervisorCommand.GiveUp commands then
                    // more restarts than allowed: its brothers end, and the failure is the parent's
                    let e3 = childrenOf a.Parent e2 |> List.fold (fun s c -> remove a.Parent c (if c = pid then reason else ExitReason.GivenUp) s) e2
                    if a.Parent = world then { e3 with Failed = true } else failed a.Parent "its supervisor gave up" e3
                else
                    commands
                    |> List.fold
                        (fun s c ->
                            match c with
                            | Start id -> restart id s
                            | Stop id -> removeKids id s
                            | _ -> s)
                        e2

    /// Start an actor again in its place: it keeps its number, its name and its mailbox, loses its children and its timers, and starts from its last checkpoint, unless that has failed it twice already.
    and private restart (pid: Pid) (e: Engine<'Msg>) : Engine<'Msg> =
        match find pid e with
        | None -> e
        | Some a ->
            let from = if a.Streak >= 2 then None else a.Checkpoint
            let e1 = removeKids pid e
            let e2 = { e1 with Timers = e1.Timers |> List.filter (fun t -> t.Owner <> pid) }
            launch pid (Boot.Restarted from) (put { a with Restarts = a.Restarts + 1; Checkpoint = from; Behaviour = notStarted () } e2)

    /// One message to one actor.
    let private deliver (pid: Pid) (e: Engine<'Msg>) : Engine<'Msg> =
        match find pid e with
        | Some a when not a.Mailbox.IsEmpty ->
            let sender, msg = List.head a.Mailbox
            let a1 = { a with Mailbox = List.tail a.Mailbox }
            let e1 = put a1 e
            let cx : Cx = { Self = pid; Sender = sender; Now = e.Now }
            match attempt (fun () -> a1.Behaviour.Receive cx msg) with
            | Ok st ->
                let handled = a1.Handled + 1
                let keep = a1.Props.CheckpointEvery > 0 && handled % a1.Props.CheckpointEvery = 0
                let checkpoint = if keep then save st.Next a1.Checkpoint else a1.Checkpoint
                applyAll pid sender st.Effects (put { a1 with Behaviour = st.Next; Handled = handled; Streak = 0; Checkpoint = checkpoint } e1)
            | Error why -> failed pid why (put { a1 with Dropped = a1.Dropped + 1 } e1)
        | _ -> e

    // ── what the world does ──

    /// A new actor from outside, under the root supervisor.
    let spawn (props: Props<'Msg>) (e: Engine<'Msg>) : Engine<'Msg> * Pid = spawnUnder world props e

    /// A message from outside (the sender is the world, or any number the caller names).
    let send (from: Pid) (target: Pid) (msg: 'Msg) (e: Engine<'Msg>) : Engine<'Msg> = enqueue from target msg e

    /// End an actor from outside.
    let stop (pid: Pid) (e: Engine<'Msg>) : Engine<'Msg> = remove everyone pid ExitReason.Normal e

    /// What the actors sent to the world since the last time, and the engine without it.
    let drain (e: Engine<'Msg>) : Engine<'Msg> * (Pid * 'Msg) list = { e with Outbox = [] }, e.Outbox

    /// Time has passed: the timers that are due deliver their messages, in the order of their time.
    let advance (now: int64) (e: Engine<'Msg>) : Engine<'Msg> =
        let due = e.Timers |> List.filter (fun t -> t.Due <= now) |> List.sortBy (fun t -> t.Due)
        let e1 = { e with Now = max e.Now now; Timers = e.Timers |> List.filter (fun t -> t.Due > now) }
        due |> List.fold (fun s t -> enqueue t.Owner t.Owner t.Fire s) e1

    /// Replace the program of an actor by a newer one, without losing its place, its mail or its children: the new version starts from the state the old one hands over (its snapshot, or the
    /// last checkpoint when it has none), and reads it with its own `Persist`, which is where an older layout is migrated.  No message is handled while this happens: the engine is between two.
    let upgrade (pid: Pid) (props: Props<'Msg>) (e: Engine<'Msg>) : Engine<'Msg> =
        match find pid e with
        | None -> e
        | Some a ->
            let snap = save a.Behaviour a.Checkpoint
            launch pid (Boot.Upgraded snap) (put { a with Props = { props with Name = a.Props.Name }; Behaviour = notStarted (); Checkpoint = snap } e)

    /// Run the actors: rounds in which every actor with mail handles one message, in the order of the pids, until nobody has mail or `fuel` messages have been handled.  True when it ended because
    /// there was nothing left to do (false: the fuel ran out; two actors that answer each other never stop).
    let run (fuel: int) (e: Engine<'Msg>) : Engine<'Msg> * bool =
        let rec go (fuel: int) (e: Engine<'Msg>) =
            if e.Failed then e, true
            else
                let ready = e.Actors |> List.filter (fun a -> not a.Mailbox.IsEmpty) |> List.map (fun a -> a.Pid)
                if ready.IsEmpty then e, true
                elif fuel <= 0 then e, false
                else go (fuel - ready.Length) (ready |> List.fold (fun s pid -> deliver pid s) e)
        go fuel e
