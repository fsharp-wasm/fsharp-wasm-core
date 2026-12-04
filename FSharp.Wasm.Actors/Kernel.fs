namespace FSharp.Wasm.Actors

// The processes of an operating system as a state machine: what the `Supervisor` and the `Pool` do for workers that a job goes to, this does for programs that live as long as a window does.
// It follows four rules that make a process easy to reason about, and that a host can keep because the process is a module with an instance of its own (a Web Worker, an iframe, a task):
//   1. nothing is shared: only data crosses (a message in, a snapshot out);
//   2. nothing blocks: a process is sent a message and answers when it is done, and nobody waits for it;
//   3. one message at a time: the next is handed out when the one before has been handled;
//   4. a handler has a time budget: a process that holds a message longer than that is killed, and its supervisor decides what happens next.
// Like the rest of this library it runs nothing: it is told what happened (an event, with the time) and says what the host has to do (a command).  A whole run can be replayed from its events.

/// A program that can be started: its name and its version.
type ModuleRef = { Name: string; Version: int }

/// Where an upgrade is: the message that was being handled is finished first, then the process is asked for its state.
type UpgradePhase =
    | Draining
    | Snapshotting

[<RequireQualifiedAccess>]
type ProcStatus =
    /// asked to start, not up yet
    | Starting
    /// up, with nothing in flight
    | Idle
    /// one message is being handled
    | Busy
    /// to be replaced by `target`: nothing new is handed out meanwhile
    | Upgrading of target: ModuleRef * phase: UpgradePhase
    /// died; the host is starting it again
    | Down
    /// given up by its supervisor: nothing more happens to it
    | Stopped

/// What the kernel tells the shell about a process, for a window to say and a task manager to show.
[<RequireQualifiedAccess>]
type Notice =
    /// the module trapped (a fault inside it)
    | Trapped
    /// the shell ended the instance (a task manager's "restart"): the supervisor treats it as a failure, as any other end
    | Killed
    /// it held a message, a start or an upgrade longer than its budget and was killed
    | TimedOut
    /// started again by its supervisor
    | Restarted
    /// too many restarts within the window: it is not started again
    | GivenUp
    /// replaced by the new version of its program
    | Upgraded
    /// an upgrade was asked for a process that is not in a state to take one (it is starting, down, upgrading already) or for the version it runs
    | UpgradeRefused

/// What a process asks for when it is created.
type Spec =
    { Name: string
      Module: ModuleRef
      /// the longest a message may be held, in ms
      BudgetMs: int64
      /// more restarts than this within `WindowMs` and the supervisor gives up
      MaxRestarts: int
      WindowMs: int64
      /// the messages that may wait: when one more comes the oldest is dropped (a process that is behind sees the latest, not every step)
      MailboxLimit: int }

module Spec =
    let make (name: string) (m: ModuleRef) : Spec =
        { Name = name; Module = m; BudgetMs = 1000L; MaxRestarts = 3; WindowMs = 10000L; MailboxLimit = 256 }

type Proc<'Msg> =
    { Pid: Pid
      Spec: Spec
      /// the program it runs now (after an upgrade, the new one)
      Module: ModuleRef
      Status: ProcStatus
      /// when the status began (the clock of the host, in ms): the start of the handler that is running, of the start, of the phase of the upgrade
      Since: int64
      /// the messages waiting, oldest first
      Mailbox: 'Msg list
      /// the number of the message being handled, 0 for none; a message is numbered when it is handed out
      InFlight: int
      Seq: int
      /// the last state the process handed over: what a restart or an upgrade starts from
      Checkpoint: Snapshot option
      Supervisor: Supervisor<Pid>
      Restarts: int
      /// deaths in a row without a message handled in between
      Streak: int
      Handled: int
      /// messages that were being handled when the process died (the suspect: it is not sent again)
      Dropped: int
      /// messages pushed out of a full mailbox
      Overflowed: int
      /// messages waiting when the supervisor gave up
      Discarded: int
      /// how long the last handler took, in ms
      LastMs: int64 }

type Kernel<'Msg> =
    { Procs: Proc<'Msg> list
      NextPid: int
      /// how long a module may take to start
      StartBudgetMs: int64 }

/// What the world tells the kernel.
type KernelEvent<'Msg> =
    /// the module of this process is instantiated and ready for its first message
    | Up of Pid
    /// a message for this process (from the shell, from another process, from a timer)
    | Send of Pid * 'Msg
    /// the process has handled the message of this number
    | Handled of Pid * seq: int
    /// the process handed over its state (unasked after a change, or asked for by an upgrade)
    | Checkpointed of Pid * Snapshot
    /// the module trapped, or its worker was lost
    | Crashed of Pid
    /// the shell ends the instance from outside, however it is doing (a task manager's "restart"): what the process was handling is dropped, the supervisor decides, as for a crash
    | Kill of Pid
    /// run this version of the program from now on, from the state the process has
    | Upgrade of Pid * ModuleRef
    /// the process is no longer wanted (its window was closed)
    | Close of Pid
    /// time has passed: the watchdog looks at every process
    | Tick

/// What the kernel asks the world to do.
type KernelCommand<'Msg> =
    /// start an instance of this module; with a snapshot it starts from that state, without one from its `init`
    | StartProc of Pid * ModuleRef * restore: Snapshot option
    /// end the instance (terminate the worker, remove the frame): safe to do for one that is gone already
    | StopProc of Pid
    /// put this message in the process, numbered; the process answers `Handled` with the number
    | Deliver of Pid * seq: int * 'Msg
    /// ask the process for its state; it answers `Checkpointed`
    | AskSnapshot of Pid
    | Notify of Pid * Notice

module Kernel =
    let create (startBudgetMs: int64) : Kernel<'Msg> = { Procs = []; NextPid = 1; StartBudgetMs = startBudgetMs }

    let tryFind (pid: Pid) (k: Kernel<'Msg>) : Proc<'Msg> option = k.Procs |> List.tryFind (fun p -> p.Pid = pid)

    let private set (p: Proc<'Msg>) (k: Kernel<'Msg>) : Kernel<'Msg> =
        { k with Procs = k.Procs |> List.map (fun x -> if x.Pid = p.Pid then p else x) }

    /// A new process: its number, and the command that starts it (from `init`, there is no state yet).
    let spawn (now: int64) (spec: Spec) (k: Kernel<'Msg>) : Kernel<'Msg> * Pid * KernelCommand<'Msg> list =
        let pid = k.NextPid
        let sup, _ = Supervisor.create OneForOne spec.MaxRestarts spec.WindowMs [ pid ]
        let p =
            { Pid = pid; Spec = spec; Module = spec.Module; Status = ProcStatus.Starting; Since = now; Mailbox = []; InFlight = 0; Seq = 0
              Checkpoint = None; Supervisor = sup; Restarts = 0; Streak = 0; Handled = 0; Dropped = 0; Overflowed = 0; Discarded = 0; LastMs = 0L }
        { k with Procs = k.Procs @ [ p ]; NextPid = pid + 1 }, pid, [ StartProc(pid, spec.Module, None) ]

    /// Hand the next message to a process that is idle.
    let private pump (now: int64) (p: Proc<'Msg>) : Proc<'Msg> * KernelCommand<'Msg> list =
        match p.Status, p.Mailbox with
        | ProcStatus.Idle, msg :: rest ->
            let seq = p.Seq + 1
            { p with Status = ProcStatus.Busy; Mailbox = rest; Seq = seq; InFlight = seq; Since = now }, [ Deliver(p.Pid, seq, msg) ]
        | _ -> p, []

    /// A process died (it trapped, or the watchdog killed it).  The message it was handling is dropped, the ones waiting are kept, and its supervisor decides.  A restart goes on from the
    /// last state the process handed over, unless that state has already been the death of it twice in a row: it is not restored a third time, the process starts from its `init`.
    let private died (now: int64) (why: Notice) (p: Proc<'Msg>) : Proc<'Msg> * KernelCommand<'Msg> list =
        // an upgrade that was under way goes on: the new program is the one that starts again
        let target = match p.Status with ProcStatus.Upgrading(t, _) -> t | _ -> p.Module
        let streak = p.Streak + 1
        let sup, cs = Supervisor.exited now p.Pid p.Supervisor
        let dead = { p with Module = target; InFlight = 0; Dropped = p.Dropped + (if p.InFlight <> 0 then 1 else 0); Streak = streak; Supervisor = sup; Status = ProcStatus.Down }
        if List.contains SupervisorCommand.GiveUp cs then
            { dead with Status = ProcStatus.Stopped; Mailbox = []; Discarded = dead.Discarded + dead.Mailbox.Length }, [ StopProc p.Pid; Notify(p.Pid, why); Notify(p.Pid, Notice.GivenUp) ]
        else
            let restore = if streak >= 2 then None else p.Checkpoint
            { dead with Status = ProcStatus.Starting; Since = now; Checkpoint = restore; Restarts = p.Restarts + 1 },
            [ StopProc p.Pid; Notify(p.Pid, why); StartProc(p.Pid, target, restore); Notify(p.Pid, Notice.Restarted) ]

    let private on (pid: Pid) (k: Kernel<'Msg>) (f: Proc<'Msg> -> Proc<'Msg> * KernelCommand<'Msg> list) : Kernel<'Msg> * KernelCommand<'Msg> list =
        match tryFind pid k with
        | Some p ->
            let p', cs = f p
            set p' k, cs
        | None -> k, []

    /// The kernel after an event at time `now`, and what the world has to do about it.
    let update (now: int64) (event: KernelEvent<'Msg>) (k: Kernel<'Msg>) : Kernel<'Msg> * KernelCommand<'Msg> list =
        match event with
        | Up pid ->
            on pid k (fun p -> if p.Status = ProcStatus.Starting then pump now { p with Status = ProcStatus.Idle; Since = now } else p, [])
        | Send(pid, msg) ->
            on pid k (fun p ->
                if p.Status = ProcStatus.Stopped then p, []
                else
                    let full = p.Mailbox.Length >= max 1 p.Spec.MailboxLimit
                    let waiting = if full then List.tail p.Mailbox else p.Mailbox
                    pump now { p with Mailbox = waiting @ [ msg ]; Overflowed = p.Overflowed + (if full then 1 else 0) })
        | Handled(pid, seq) ->
            // the answer to a message of an earlier life of the process, or one that was answered already: nothing
            on pid k (fun p ->
                if seq = 0 || p.InFlight <> seq then p, []
                else
                    let done' = { p with InFlight = 0; Handled = p.Handled + 1; Streak = 0; LastMs = now - p.Since }
                    match p.Status with
                    | ProcStatus.Upgrading(t, UpgradePhase.Draining) ->
                        { done' with Status = ProcStatus.Upgrading(t, UpgradePhase.Snapshotting); Since = now }, [ AskSnapshot pid ]
                    | _ -> pump now { done' with Status = ProcStatus.Idle; Since = now })
        | Checkpointed(pid, snap) ->
            on pid k (fun p ->
                match p.Status with
                | ProcStatus.Upgrading(t, UpgradePhase.Snapshotting) ->
                    // the swap: the old instance ends, the new program starts from the state that was just handed over, and what waited in the mailbox waits for it
                    { p with Module = t; Status = ProcStatus.Starting; Since = now; Checkpoint = Some snap; InFlight = 0 },
                    [ StopProc pid; StartProc(pid, t, Some snap); Notify(pid, Notice.Upgraded) ]
                | ProcStatus.Starting | ProcStatus.Down | ProcStatus.Stopped -> p, []
                | _ -> { p with Checkpoint = Some snap }, [])
        | Crashed pid ->
            on pid k (fun p -> if p.Status = ProcStatus.Down || p.Status = ProcStatus.Stopped then p, [] else died now Notice.Trapped p)
        | Kill pid ->
            on pid k (fun p -> if p.Status = ProcStatus.Down || p.Status = ProcStatus.Stopped then p, [] else died now Notice.Killed p)
        | Upgrade(pid, target) ->
            on pid k (fun p ->
                if target = p.Module then p, [ Notify(pid, Notice.UpgradeRefused) ]
                else
                    match p.Status with
                    | ProcStatus.Idle -> { p with Status = ProcStatus.Upgrading(target, UpgradePhase.Snapshotting); Since = now }, [ AskSnapshot pid ]
                    | ProcStatus.Busy -> { p with Status = ProcStatus.Upgrading(target, UpgradePhase.Draining) }, []
                    | _ -> p, [ Notify(pid, Notice.UpgradeRefused) ])
        | Close pid ->
            match tryFind pid k with
            | Some _ -> { k with Procs = k.Procs |> List.filter (fun p -> p.Pid <> pid) }, [ StopProc pid ]
            | None -> k, []
        | Tick ->
            // the watchdog: a handler, an upgrade or a start that takes longer than its budget ends the process
            k.Procs
            |> List.fold
                (fun (k', cs) p ->
                    let overdue =
                        match p.Status with
                        | ProcStatus.Busy | ProcStatus.Upgrading _ -> now - p.Since > p.Spec.BudgetMs
                        | ProcStatus.Starting -> now - p.Since > k.StartBudgetMs
                        | _ -> false
                    if overdue then
                        let p', more = died now Notice.TimedOut p
                        set p' k', cs @ more
                    else k', cs)
                (k, [])

    /// A process is up and takes messages (it may be handling one).
    let isRunning (p: Proc<'Msg>) : bool =
        match p.Status with
        | ProcStatus.Idle | ProcStatus.Busy | ProcStatus.Upgrading _ -> true
        | _ -> false

    /// The state of a process as a word, for a task manager.
    let statusText (s: ProcStatus) : string =
        match s with
        | ProcStatus.Starting -> "starting"
        | ProcStatus.Idle -> "idle"
        | ProcStatus.Busy -> "busy"
        | ProcStatus.Upgrading(_, UpgradePhase.Draining) -> "upgrading (finishing a message)"
        | ProcStatus.Upgrading(_, UpgradePhase.Snapshotting) -> "upgrading (saving its state)"
        | ProcStatus.Down -> "down"
        | ProcStatus.Stopped -> "stopped"
