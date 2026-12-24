namespace FSharp.Wasm.Store

open FSharp.Wasm.Data

/// The commands of an application as JSON.
type CommandCodec<'C> = { Write: 'C -> Json; Read: Json -> Result<'C, string> }

/// What a device sends to the authority: who it is, how far it has read, and what it has done since (with the numbers it gave).
type Push<'C> = { Device: string; Revision: int; Commands: (int * 'C) list }

/// The answer: the entries of the log from place `From` on; the log holds `Total` (more than these when the answer was cut: ask again).
type Pull<'C> = { From: int; Total: int; Entries: Entry<'C> list }

/// The messages of `Replica` and `Authority` as JSON, for a command codec; how they travel is the application's.
module ReplicaWire =

    let internal int' (n: int) = JNum(float n)

    let internal text (name: string) (j: Json) : Result<string, string> =
        Json.field name j |> Json.asString |> Results.ofOption (name + " is not a text")

    let internal count (name: string) (j: Json) : Result<int, string> =
        match Json.field name j |> Json.asNumber with
        | Some n when n >= 0.0 && n <= 2147483647.0 && n = floor n -> Ok(int n)
        | _ -> Error(name + " is no count")

    let internal list (name: string) (read: Json -> Result<'a, string>) (j: Json) : Result<'a list, string> =
        match Json.field name j with
        | Some(JArr items) -> Results.traverse read items
        | _ -> Error(name + " is not a list")

    let private command (codec: CommandCodec<'C>) (j: Json) : Result<'C, string> =
        Json.field "command" j |> Results.ofOption "there is no command" |> Result.bind codec.Read

    let entry (codec: CommandCodec<'C>) (e: Entry<'C>) : Json =
        JObj([ "device", JStr e.Device; "seq", int' e.Seq; "command", codec.Write e.Command ]
             @ (match e.Refused with Some reason -> [ "refused", JStr reason ] | None -> []))

    let entryOf (codec: CommandCodec<'C>) (j: Json) : Result<Entry<'C>, string> =
        result {
            let! device = text "device" j
            let! seq = count "seq" j
            let! c = command codec j
            return ({ Device = device; Seq = seq; Command = c; Refused = Json.field "refused" j |> Json.asString }: Entry<'C>)
        }

    /// What a replica sends now: at most `limit` of its pending commands, the oldest first.
    let outgoing (limit: int) (r: Replica<'S, 'C>) : Push<'C> =
        { Device = r.Device; Revision = r.Revision; Commands = r.Pending |> List.truncate limit |> List.map (fun e -> e.Seq, e.Command) }

    let push (codec: CommandCodec<'C>) (p: Push<'C>) : Json =
        JObj [ "device", JStr p.Device; "revision", int' p.Revision
               "commands", JArr(p.Commands |> List.map (fun (seq, c) -> JObj [ "seq", int' seq; "command", codec.Write c ])) ]

    let pushOf (codec: CommandCodec<'C>) (j: Json) : Result<Push<'C>, string> =
        result {
            let! device = text "device" j
            let! revision = count "revision" j
            let! commands =
                j |> list "commands" (fun item ->
                    result {
                        let! seq = count "seq" item
                        let! c = command codec item
                        return seq, c
                    })
            return ({ Device = device; Revision = revision; Commands = commands }: Push<'C>)
        }

    let pull (codec: CommandCodec<'C>) (p: Pull<'C>) : Json =
        JObj [ "from", int' p.From; "total", int' p.Total; "entries", JArr(p.Entries |> List.map (entry codec)) ]

    let pullOf (codec: CommandCodec<'C>) (j: Json) : Result<Pull<'C>, string> =
        result {
            let! from = count "from" j
            let! total = count "total" j
            let! entries = j |> list "entries" (entryOf codec)
            return { From = from; Total = total; Entries = entries }
        }
