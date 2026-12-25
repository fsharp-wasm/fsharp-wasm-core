namespace FSharp.Wasm.Store

open FSharp.Wasm.Data

/// What a `Store` holds of a replica: enough for `Replica.restore`.
type Kept<'C> = { Device: string; Next: int; Log: Entry<'C> list; Pending: Entry<'C> list }

/// A replica that outlives its page, in a `Store` of its own (`Store.prefixed` when it shares one): the log it has read in pages of `pageSize` entries (`log/<page>`), and
/// its name, numbers and pending commands in one document (`meta`).  The pages are written first and the document last: a write that is cut short leaves what was kept
/// before (a page may then hold more entries than the document counts).
module ReplicaStore =

    let pageSize = 200

    let private pageKey (page: int) = "log/" + string page

    /// Keep `replica`.  `log` holds every entry it has read, by its place; `written` is how many of them the store holds already (0: none), so that only the pages that
    /// grew are written.  Nothing of the replica may be sent before this has answered `Ok`: a number of a command that is used twice is taken for the same command.
    let save (codec: CommandCodec<'C>) (store: Store) (replica: Replica<'S, 'C>) (log: Map<int, Entry<'C>>) (written: int) (k: Result<unit, string> -> unit) : unit =
        let total = replica.Revision
        let entries (from: int) (upTo: int) = JArr [ for i in from .. upTo - 1 -> ReplicaWire.entry codec (Map.find i log) ]
        let meta () =
            JObj [ "device", JStr replica.Device; "next", ReplicaWire.int' replica.Next; "revision", ReplicaWire.int' total
                   "pending", JArr(replica.Pending |> List.map (ReplicaWire.entry codec)) ]
        let rec pages (page: int) =
            if written < total && page * pageSize < total then
                store.Save (pageKey page) (Json.stringify (entries (page * pageSize) (min total ((page + 1) * pageSize)))) (fun r ->
                    match r with
                    | Ok() -> pages (page + 1)
                    | Error e -> k (Error e))
            else store.Save "meta" (Json.stringify (meta ())) k
        pages (written / pageSize)

    let private parsed (read: Json -> Result<'a, string>) (text: string) : Result<'a, string> = Json.parse text |> Result.bind read

    let private metaOf (codec: CommandCodec<'C>) (j: Json) : Result<Kept<'C> * int, string> =
        result {
            let! device = ReplicaWire.text "device" j
            let! next = ReplicaWire.count "next" j
            let! revision = ReplicaWire.count "revision" j
            let! pending = ReplicaWire.list "pending" (ReplicaWire.entryOf codec) j
            return ({ Device = device; Next = next; Log = []; Pending = pending }: Kept<'C>), revision
        }

    let private pageOf (codec: CommandCodec<'C>) (j: Json) : Result<Entry<'C> list, string> =
        match j with
        | JArr items -> Results.traverse (ReplicaWire.entryOf codec) items
        | _ -> Error "a page of the log is a list"

    /// What was kept: `None` when the store holds nothing, `Error` when it cannot be read whole.
    let load (codec: CommandCodec<'C>) (store: Store) (k: Result<Kept<'C> option, string> -> unit) : unit =
        let withPages (kept: Kept<'C>, revision: int) =
            let rec pages (page: int) (read: Entry<'C> list list) =
                if page * pageSize >= revision then k (Ok(Some { kept with Log = read |> List.rev |> List.concat }))
                else
                    let wanted = min pageSize (revision - page * pageSize)
                    store.Load (pageKey page) (fun r ->
                        match r |> Result.bind (Results.ofOption "a page of the log is missing") |> Result.bind (parsed (pageOf codec)) with
                        | Ok entries when entries.Length >= wanted -> pages (page + 1) (List.truncate wanted entries :: read)
                        | Ok _ -> k (Error "a page of the log is cut short")
                        | Error e -> k (Error e))
            pages 0 []
        store.Load "meta" (fun r ->
            match r with
            | Error e -> k (Error e)
            | Ok None -> k (Ok None)
            | Ok(Some text) ->
                match parsed (metaOf codec) text with
                | Ok meta -> withPages meta
                | Error e -> k (Error e))
