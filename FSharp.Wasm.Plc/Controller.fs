namespace FSharp.Wasm.Plc

open System
open FSharp.Wasm.Actors

/// What a controller is doing: waiting (STOP), running its tasks (RUN), or given up after faults that restarts did not cure.
type Mode =
    | Stopped
    | Running
    | Failed

/// How the supervisor treats the tasks: which strategy, and how many restarts in how long before it gives up (OTP's restart intensity).
type Config = { Strategy: Strategy; MaxRestarts: int; WindowMs: int64 }

/// A controller as data: its mode, and the supervisor whose children are the cyclic tasks.
type ControllerState = { Mode: Mode; Supervisor: Supervisor<string>; Why: string }

/// What the controller asks of the resource.
type Command =
    | RestartTask of string
    | HaltTask of string
    | SafeOutputs
    /// a line for the log
    | Announce of string

/// The orchestration of a controller, as the Erlang way: the cyclic tasks are processes under a supervisor.  A task that faults (a division by zero, the watchdog) is
/// restarted with a fresh state, the others run on; when it faults again and again within the window, the supervisor gives up, the outputs go to the safe state and the
/// controller is `Failed` until an operator resets it.  All of it is a function from the state and an event to a new state and commands, so it runs and tests the same way
/// everywhere, and the host (`SoftPlc`) is the only part that does things.
module Controller =
    let defaults : Config = { Strategy = OneForOne; MaxRestarts = 3; WindowMs = 10000L }

    let create (config: Config) (tasks: string list) : ControllerState =
        let sup, _ = Supervisor.create config.Strategy config.MaxRestarts config.WindowMs tasks
        { Mode = Stopped; Supervisor = sup; Why = "" }

    let run (st: ControllerState) : ControllerState * Command list =
        match st.Mode with
        | Stopped -> { st with Mode = Running }, [ Announce "RUN" ]
        | Running -> st, []
        | Failed -> st, [ Announce("cannot run: the controller has failed (" + st.Why + "); reset it first") ]

    let stop (st: ControllerState) : ControllerState * Command list =
        match st.Mode with
        | Running -> { st with Mode = Stopped }, [ Announce "STOP" ]
        | _ -> st, []

    /// The tasks reported faults at `now`: each one is a child that died.
    let faults (now: int64) (config: Config) (reported: Fault list) (st: ControllerState) : ControllerState * Command list =
        let step (acc: ControllerState * Command list) (f: Fault) : ControllerState * Command list =
            let s, cmds = acc
            if s.Mode <> Running then acc
            else
                let sup, orders = Supervisor.exited now f.Task s.Supervisor
                let restarts = sup.Restarts.Length
                let mapped =
                    orders
                    |> List.collect (fun o ->
                        match o with
                        | Start t when t = f.Task ->
                            [ Announce("task " + f.Task + " faulted: " + f.Message + "; restarted (" + string restarts + " of " + string config.MaxRestarts + ")")
                              RestartTask t ]
                        | Start t -> [ RestartTask t ]
                        | Stop t -> [ HaltTask t ]
                        | GiveUp ->
                            [ Announce("task " + f.Task + " faulted: " + f.Message + "; more than " + string config.MaxRestarts + " restarts in " + string config.WindowMs + " ms, given up")
                              SafeOutputs ])
                let failed = orders |> List.exists (fun o -> match o with GiveUp -> true | _ -> false)
                let mode = if failed then Failed else s.Mode
                { s with Supervisor = sup; Mode = mode; Why = (if failed then f.Task + ": " + f.Message else s.Why) }, cmds @ mapped
        List.fold step (st, []) reported

    /// An operator resets a failed (or stopped) controller: a clean supervisor, stopped.
    let reset (config: Config) (tasks: string list) : ControllerState * Command list = create config tasks, [ Announce "RESET" ]

/// A soft PLC: a program in a resource, the controller that runs it, the log.  `Download` compiles Structured Text and loads it (while it runs, as an online change that keeps
/// the state); `Tick now` runs the tasks that are due.  The clock is the caller's, so a run can be replayed.
type SoftPlc(config: Config, budget: int) =
    let mutable resource : Resource option = None
    let mutable state : ControllerState = Controller.create config []
    let events = ResizeArray<int64 * string>()
    let mutable lastNow = 0L

    let log (now: int64) (text: string) : unit =
        events.Add((now, text))
        if events.Count > 200 then events.RemoveAt 0

    let taskNames (r: Resource) : string list = r.Tasks |> Array.map (fun t -> t.Def.Name) |> List.ofArray

    let execute (now: int64) (r: Resource) (commands: Command list) : unit =
        for c in commands do
            match c with
            | RestartTask t -> r.RestartTask t
            | HaltTask t -> r.HaltTask(t, "stopped by the supervisor")
            | SafeOutputs -> r.SafeOutputs()
            | Announce text -> log now text

    new() = SoftPlc(Controller.defaults, 1000000)

    member _.Mode : Mode = state.Mode
    member _.Why : string = state.Why
    member _.Resource : Resource option = resource
    member _.Config : Config = config

    /// The log, oldest first: when (on the clock of the controller) and what.
    member _.Events : (int64 * string)[] = events.ToArray()

    /// Compiles the text and loads it.  Running, this is an online change (the variables keep their values); stopped, the program starts from its initial values.
    /// The mistakes of the text come back with their positions and nothing changes.
    member _.Download(text: string, now: int64) : Result<unit, Diagnostic list> =
        match Compiler.ofText text with
        | Error problems -> Error problems
        | Ok program ->
            match resource with
            | Some r when state.Mode = Running ->
                r.Change program
                state <- { Controller.create config (taskNames r) with Mode = Running }
                log now "online change"
            | _ ->
                let r = Resource(program, now, budget)
                resource <- Some r
                state <- Controller.create config (taskNames r)
                log now "download"
            Ok()

    /// RUN.
    member _.Run(now: int64) : unit =
        match resource with
        | Some r ->
            let st, cmds = Controller.run state
            state <- st
            execute now r cmds
        | None -> log now "nothing to run: download a program first"

    /// STOP: the tasks do not run; the outputs keep what they have.
    member _.Stop(now: int64) : unit =
        match resource with
        | Some r ->
            let st, cmds = Controller.stop state
            state <- st
            execute now r cmds
        | None -> ()

    /// RESET (cold): every variable as declared, a clean supervisor, stopped.
    member _.Reset(now: int64) : unit =
        match resource with
        | Some r ->
            r.ColdStart()
            let st, cmds = Controller.reset config (taskNames r)
            state <- st
            execute now r cmds
        | None -> ()

    /// Runs what is due at `now`.  Faults go to the supervisor, which restarts the task or gives up.
    member _.Tick(now: int64) : unit =
        lastNow <- now
        match resource with
        | Some r when state.Mode = Running ->
            let reported = r.Advance now
            if reported.Length > 0 then
                let st, cmds = Controller.faults now config (List.ofArray reported) state
                state <- st
                execute now r cmds
        | _ -> ()
