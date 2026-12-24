namespace FSharp.Wasm.Store

/// One document that an application keeps in a store, from the first load to the last write: it is opened (the saved text goes to `restore`), saved by itself while it changes (`Autosaver`), and
/// written at once when the host is left.  What an application had to write for each of its documents is here once:
///
/// - **Nothing is saved before the load has answered.**  A store that answers later (IndexedDB, a server) must not be written over by the document that the application started with.  A load that
///   fails (the store is down, a permission is refused) blocks the document: it is not saved, and it says so, rather than replacing what it could not read.
/// - **A text that cannot be opened is kept.**  `restore` answers an `Error` with a sentence for a person (another kind of document, a newer version, a step that was taken before the load
///   answered); the text goes to `<key>.refused`, so that the next save does not destroy it.
/// - **What goes wrong is told once**, to `tell`, and taken back (`tell ""`) when a save has gone through after it.
///
/// `stamp` is a number that changes when the document does (the length of a log, a counter), `encode` makes the text and is only called when a save is due, `what` is how the document is named in a
/// sentence ("plan", "settings").
type Document(store: Store, key: string, what: string, quietMs: float, maxWaitMs: float, stamp: unit -> int, encode: unit -> string, restore: string -> Result<unit, string>, tell: string -> unit) =
    let saver = Autosaver(store, key, quietMs, maxWaitMs, 0)
    let mutable loaded = false
    let mutable blocked = false
    let mutable told = ""

    let say (text: string) : unit =
        told <- text
        tell text

    /// Whether the saved text was answered for (found, not found, or refused): from then on the document is saved.
    member _.Ready = loaded && not blocked
    /// The load failed and the document is not saved: what it could not read is not written over.
    member _.Blocked = blocked
    member _.State = saver.State
    member _.Writes = saver.Writes

    /// Read what was saved and hand it to `restore`.  Call it once, when the host starts.
    member _.Open() : unit =
        store.Load key (fun r ->
            match r with
            | Ok None -> loaded <- true
            | Ok(Some text) ->
                loaded <- true
                match restore text with
                | Ok() -> saver.Reset(stamp ())          // what restore made is the clean state: opening is no change
                | Error reason ->
                    // no reset: what the document is now was not saved, and a change that was made while the load was answering must not be taken for clean
                    store.Save (key + ".refused") text (fun kept ->
                        match kept with
                        | Ok() -> say (reason + " The saved text is kept as " + key + ".refused.")
                        | Error e -> say (reason + " It could not be kept either: " + e + "."))
            | Error e ->
                blocked <- true
                say ("The saved " + what + " could not be read: " + e + ". It is not saved over."))

    /// Call it on every frame, with the time.
    member this.Frame(nowMs: float) : unit =
        if this.Ready then
            saver.Observe(stamp (), nowMs, encode)
            match saver.State with
            | Failed e when told <> e ->
                told <- e
                tell ("The " + what + " could not be saved: " + e + ".")
            | Saved when told <> "" -> say ""
            | _ -> ()

    /// The host is being left: what waits for its quiet moment is written now.
    member this.Leave() : unit = if this.Ready then saver.Flush encode
