namespace FSharp.Wasm.Store

/// What the autosave has done with the last change.
type SaveState =
    | Clean
    /// a change is waiting for the quiet moment
    | Waiting
    | Saving
    | Saved
    | Failed of string

/// A document that is saved by itself: the host tells it, on every frame, a stamp of the document (a number that changes when the document does: the length of its log, a version) and the time; the
/// autosave waits until the document has been quiet for `quietMs` (or `maxWaitMs` have passed since the first change that is not saved: a person who types for a minute is saved too), then asks for
/// the text (`encode` is called only then: the encoding costs something) and saves it.  The stamp the document started with is clean: loading a document is no change.
type Autosaver(store: Store, key: string, quietMs: float, maxWaitMs: float, start: int) =
    let mutable stamp = start
    let mutable firstChange = -1.0
    let mutable lastChange = -1.0
    let mutable state = Clean
    let mutable writes = 0

    let write (encode: unit -> string) : unit =
        state <- Saving
        firstChange <- -1.0
        lastChange <- -1.0
        writes <- writes + 1
        store.Save key (encode ()) (fun r ->
            match r with
            | Ok() -> if state = Saving then state <- Saved
            | Error e -> state <- Failed e)

    member _.State = state
    /// How many times the document was written: what a test of the debounce counts.
    member _.Writes = writes

    /// Call it on every frame.
    member _.Observe(current: int, nowMs: float, encode: unit -> string) : unit =
        if current <> stamp then
            stamp <- current
            if firstChange < 0.0 then firstChange <- nowMs
            lastChange <- nowMs
            state <- Waiting
        // the check is not an `else`: a document that changes on every frame never has a quiet moment, and the longest wait is what saves it
        if state = Waiting && (nowMs - lastChange >= quietMs || nowMs - firstChange >= maxWaitMs) then write encode

    /// Save now what has not been saved (the page is being left).
    member _.Flush(encode: unit -> string) : unit = if state = Waiting then write encode

    /// The document is something else now (it was loaded, or discarded): its stamp is the clean one.
    member _.Reset(current: int) : unit =
        stamp <- current
        firstChange <- -1.0
        lastChange <- -1.0
        state <- Clean
