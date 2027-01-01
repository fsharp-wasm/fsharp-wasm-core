namespace FSharp.Wasm.Graph

open System.Collections.Generic
open FSharp.Wasm.Persist

/// One step on the tape: what was done, by whom, the patch that undoes it, and what the engine did for it (how many calcs it reached, ran, and how many it left alone because they came out the same).
type Entry =
    { Number: int
      Label: string
      Actor: int
      /// it came from somewhere else
      Remote: bool
      Patch: Patch
      Inverse: Patch
      Flushed: Flushed }

module internal Touched =
    /// The node an edit is about.
    let node (op: Op) : int =
        match op with
        | Create(id, _) | Delete id | Revive id | Set(id, _, _, _) | Put(id, _, _, _, _) | Insert(id, _, _, _, _) | Drop(id, _, _) | Restore(id, _, _)
        | Append(id, _, _) | Truncate(id, _, _) | Write(id, _, _, _) -> id

/// The history of a `Doc` for one actor: every step is on the tape, the steps of this actor can be undone and done again (an undo is a new edit that restores what the step replaced, so it
/// travels like any other), and the steps that arrive from elsewhere are on the tape and leave the undo alone.
type Timeline(doc: Doc) =
    /// every step in the order it happened, with a chain through the steps of each node: a persistent journal, so that a reader's version of the tape is frozen and costs nothing to take
    let mutable tape : Journal<Entry> = Journal.empty
    /// the patch that takes a step of this actor back, the label of the step (what the tape says of an undo and of a redo), and whether `Extend` may still add to it
    let undo = ResizeArray<Patch * string * bool>()
    let redo = Stack<Patch * string>()
    let mutable limit = System.Int32.MaxValue
    let pushUndo (step: Patch * string * bool) =
        undo.Add step
        // the oldest steps of this actor go first; the tape keeps every step
        if undo.Count > limit then undo.RemoveRange(0, undo.Count - max 0 limit)
    let popUndo () =
        let top = undo.[undo.Count - 1]
        undo.RemoveAt(undo.Count - 1)
        top

    let record (label: string) (remote: bool) (a: Applied) : unit =
        let entry = { Number = Journal.count tape + 1; Label = label; Actor = a.Patch.Actor; Remote = remote; Patch = a.Patch; Inverse = a.Inverse; Flushed = a.Flushed }
        tape <- Journal.append (a.Patch.Ops |> List.map Touched.node) entry tape

    member _.Doc : Doc = doc
    /// How many steps of this actor can be undone: the oldest are forgotten when another comes (the tape keeps them).  Unlimited until it is set, as `Edit.History`'s `Limit` is the size it was created with.
    member _.Limit with get () = limit and set (n: int) = limit <- n; (if undo.Count > n then undo.RemoveRange(0, undo.Count - max 0 n))
    member _.Tape : Entry[] = Journal.toArray tape
    /// The tape as it is now, as a value: it does not change when steps are added, and taking it copies nothing.
    member _.Journal : Journal<Entry> = tape
    /// The steps that touched a node (an undo of one, and a step from elsewhere, are among them), the newest first: what happened to this node, without reading the whole tape.
    member _.HistoryOf(node: int) : Entry list = Journal.chain node tape
    member _.CanUndo : bool = undo.Count > 0
    member _.CanRedo : bool = redo.Count > 0

    /// A step of this actor: it is on the tape and can be undone; what could be done again is gone.
    member _.Do(label: string, build: Tx -> unit) : Applied =
        let a = doc.Edit(label, build)
        record label false a
        pushUndo (a.Inverse, label, false)
        redo.Clear()
        a

    /// Like `Do`, but one step to undo with the `Extend`s of the same label that came right before (the letters of a word being typed).  The tape still has every one of them.
    member _.Extend(label: string, build: Tx -> unit) : Applied =
        let a = doc.Edit(label, build)
        record label false a
        let back =
            if undo.Count > 0 && (let (_, last, isOpen) = undo.[undo.Count - 1] in isOpen && last = label) then
                let (inverse, _, _) = popUndo ()
                { a.Inverse with Ops = a.Inverse.Ops @ inverse.Ops }
            else a.Inverse
        pushUndo (back, label, true)
        redo.Clear()
        a

    /// The last step is complete: the next `Extend` starts a new one (the caret was put elsewhere).
    member _.Seal() : unit =
        if undo.Count > 0 then
            let (inverse, label, isOpen) = undo.[undo.Count - 1]
            if isOpen then
                popUndo () |> ignore
                pushUndo (inverse, label, false)

    /// A patch made elsewhere: it is applied and on the tape, and it is not a step of this actor to undo.
    member _.Receive(patch: Patch) : Applied =
        let a = doc.Apply patch
        record patch.Label true a
        a

    /// Take back the last step of this actor.
    member _.Undo() : Applied option =
        if undo.Count = 0 then None
        else
            let (inverse, label, _) = popUndo ()
            let a = doc.Apply inverse
            record ("undo " + label) false a
            redo.Push((a.Inverse, label))
            Some a

    /// Do again what was taken back.
    member _.Redo() : Applied option =
        if redo.Count = 0 then None
        else
            let (again, label) = redo.Pop()
            let a = doc.Apply again
            record ("redo " + label) false a
            pushUndo (a.Inverse, label, false)
            Some a
