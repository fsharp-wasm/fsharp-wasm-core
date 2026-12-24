namespace FSharp.Wasm.Store

/// A document that is changed by commands, on devices that are offline for a while.
///
/// One side decides (`Authority`): it applies commands in the order they arrive and writes each into its log, the refused ones with the reason.  A device holds a `Replica`: the state as
/// far as it has read that log (`Base`), the commands it has made since (`Pending`), and what it shows (`View` = the pending commands on top of the base).  Reading the log is the only
/// channel: it brings the others' changes, acknowledges one's own and tells what was refused, so a lost answer loses nothing.  `apply` must be deterministic: what a command needs from
/// the outside (a time, an identifier) is part of the command.

/// One entry of the log: who made the command (a device and its number there, which is what makes delivery idempotent), and why it was refused, if it was.
type Entry<'C> = { Device: string; Seq: int; Command: 'C; Refused: string option }

type Authority<'S> = { State: 'S; Revision: int; Seen: Map<string, int> }

module Authority =

    let create (state: 'S) : Authority<'S> = { State = state; Revision = 0; Seen = Map.empty }

    /// The number of the last command of a device that was answered (0: none).
    let seen (device: string) (a: Authority<'S>) : int = Map.tryFind device a.Seen |> Option.defaultValue 0

    /// An entry of the log taken up again (a start from storage).
    let replay (apply: 'S -> 'C -> Result<'S, string>) (a: Authority<'S>) (e: Entry<'C>) : Authority<'S> =
        let state =
            match e.Refused with
            | Some _ -> a.State
            | None -> (match apply a.State e.Command with Ok s -> s | Error _ -> a.State)
        { State = state; Revision = a.Revision + 1; Seen = Map.add e.Device (max e.Seq (seen e.Device a)) a.Seen }

    /// A command of a device: `None` when it was answered before, otherwise the authority after it and the entry to write at its end of the log.
    let offer (apply: 'S -> 'C -> Result<'S, string>) (device: string) (seq: int) (command: 'C) (a: Authority<'S>) : (Authority<'S> * Entry<'C>) option =
        if seq <= seen device a then None
        else
            let state, refused =
                match apply a.State command with
                | Ok s -> s, None
                | Error e -> a.State, Some e
            Some({ State = state; Revision = a.Revision + 1; Seen = Map.add device seq a.Seen }, { Device = device; Seq = seq; Command = command; Refused = refused })

    /// The commands a device delivered, in order: the authority after them and the entries to write (those that were answered before give none).
    let take (apply: 'S -> 'C -> Result<'S, string>) (device: string) (commands: (int * 'C) list) (a: Authority<'S>) : Authority<'S> * Entry<'C> list =
        let a, entries =
            commands
            |> List.fold (fun (a, entries) (seq, command) ->
                match offer apply device seq command a with
                | Some(next, entry) -> next, entry :: entries
                | None -> a, entries) (a, [])
        a, List.rev entries

type Replica<'S, 'C> =
    { Device: string
      Base: 'S
      View: 'S
      /// how many entries of the authority's log `Base` holds
      Revision: int
      /// the number of the next command of this device
      Next: int
      /// made here and not yet seen in the log, the oldest first
      Pending: Entry<'C> list
      /// commands of this device that the authority refused, the newest first
      Refused: Entry<'C> list
      /// an entry that the authority accepted did not apply here: the program is not the one the authority runs, and the replica must be read again from the start
      Diverged: bool }

module Replica =

    /// A device that has read nothing.  `device` must be new for every replica that starts empty (a random id): its numbers start at 1.
    let create (device: string) (initial: 'S) : Replica<'S, 'C> =
        { Device = device; Base = initial; View = initial; Revision = 0; Next = 1; Pending = []; Refused = []; Diverged = false }

    let private onTop (apply: 'S -> 'C -> Result<'S, string>) (state: 'S) (pending: Entry<'C> list) : 'S =
        pending |> List.fold (fun s e -> match apply s e.Command with Ok next -> next | Error _ -> s) state

    /// A command made here: applied to what is shown and queued, or why it cannot be done now.
    let issue (apply: 'S -> 'C -> Result<'S, string>) (command: 'C) (r: Replica<'S, 'C>) : Result<Replica<'S, 'C>, string> =
        apply r.View command
        |> Result.map (fun view ->
            { r with View = view; Next = r.Next + 1; Pending = r.Pending @ [ { Device = r.Device; Seq = r.Next; Command = command; Refused = None } ] })

    /// The entries of the authority's log from place `from` on.  Entries that were read before are skipped; a gap (`from` beyond what was read) changes nothing.
    let receive (apply: 'S -> 'C -> Result<'S, string>) (from: int) (entries: Entry<'C> list) (r: Replica<'S, 'C>) : Replica<'S, 'C> =
        if from > r.Revision then r
        else
            let news = entries |> List.skip (min (r.Revision - from) (List.length entries))
            if List.isEmpty news then r
            else
                let baseState, diverged =
                    news |> List.fold (fun (s, bad) e ->
                        match e.Refused with
                        | Some _ -> s, bad
                        | None -> (match apply s e.Command with Ok next -> next, bad | Error _ -> s, true)) (r.Base, r.Diverged)
                let own = news |> List.filter (fun e -> e.Device = r.Device)
                let answered = own |> List.fold (fun n e -> max n e.Seq) 0
                let pending = r.Pending |> List.filter (fun e -> e.Seq > answered)
                let refused = own |> List.filter (fun e -> e.Refused.IsSome) |> List.rev
                { r with
                    Base = baseState
                    View = onTop apply baseState pending
                    Revision = r.Revision + List.length news
                    Pending = pending
                    Refused = refused @ r.Refused
                    Diverged = diverged }

    /// What the device holds, taken up again from what was kept: the log it has read and the commands it had not yet seen there.
    let restore (apply: 'S -> 'C -> Result<'S, string>) (device: string) (initial: 'S) (log: Entry<'C> list) (next: int) (pending: Entry<'C> list) : Replica<'S, 'C> =
        let read = receive apply 0 log (create device initial)
        { read with Next = next; Pending = pending; View = onTop apply read.Base pending }
