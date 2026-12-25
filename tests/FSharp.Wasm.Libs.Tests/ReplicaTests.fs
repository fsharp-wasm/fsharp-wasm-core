/// The tests of FSharp.Wasm.Store's replica: commands that are made offline, delivered once, refused with a reason and put on top of what others did.  The document is a stock of units that
/// never goes below zero: what two devices offline cannot know of each other.  Under .NET and as WebAssembly GC.
module FSharp.Wasm.Libs.ReplicaTests

open Wasmecto
open FSharp.Wasm.Store
open FSharp.Wasm.Data

let private apply (stock: int) (delta: int) : Result<int, string> =
    if stock + delta < 0 then Error("only " + string stock + " left") else Ok(stock + delta)

let private codec : CommandCodec<int> =
    { Write = fun n -> JNum(float n)
      Read = fun j -> match j with JNum n -> Ok(int n) | _ -> Error "not a number" }

/// The authority with its log: what a server keeps.
let private deliver (entries: Entry<int> list) (a: Authority<int>, log: Entry<int> list) : Authority<int> * Entry<int> list =
    entries |> List.fold (fun (a, log) e ->
        match Authority.offer apply e.Device e.Seq e.Command a with
        | Some(next, entry) -> next, log @ [ entry ]
        | None -> a, log) (a, log)

let private sync (r: Replica<int, int>) (server: Authority<int> * Entry<int> list) =
    let a, log = deliver r.Pending server
    Replica.receive apply r.Revision (List.skip r.Revision log) r, (a, log)

let private issue (delta: int) (r: Replica<int, int>) = match Replica.issue apply delta r with Ok next -> next | Error e -> failwith e

/// The log as a device keeps it: every entry by its place.
let private placed (entries: Entry<int> list) : Map<int, Entry<int>> = entries |> List.mapi (fun i e -> i, e) |> Map.ofList

let private loaded (store: Store) : Result<Kept<int> option, string> =
    let mutable answer = Error "no answer"
    ReplicaStore.load codec store (fun r -> answer <- r)
    answer

let private saved (store: Store) (r: Replica<int, int>) (log: Entry<int> list) (written: int) : unit =
    ReplicaStore.save codec store r (placed log) written (fun x -> Expect.isTrue (Result.isOk x) "saved")

let suites =
    [ testList "Store: replica" [
        testCase "a command is shown at once and is pending until the log holds it" <| fun () ->
            let r = Replica.create "a" 0 |> issue 5 |> issue -2
            Expect.equal (r.View, r.Base, r.Pending.Length) (3, 0, 2) "offline"
            let r, (a, _) = sync r (Authority.create 0, [])
            Expect.equal (r.View, r.Base, r.Pending.Length, a.State) (3, 3, 0, 3) "synced"
        testCase "a command that cannot be done is not queued" <| fun () ->
            Expect.equal (Replica.issue apply -1 (Replica.create "a" 0) |> Result.map (fun _ -> ())) (Error "only 0 left") "refused at once"
        testCase "two devices take the last units offline: the first to arrive has them, the other is told why not" <| fun () ->
            let start = Authority.create 0, []
            let a, server = sync (Replica.create "a" 0 |> issue 10) start
            let b, server = sync (Replica.create "b" 0) server
            let a, b = issue -7 a, issue -6 b
            let a, server = sync a server
            let b, (authority, _) = sync b server
            Expect.equal (a.View, b.View, authority.State) (3, 3, 3) "all agree"
            Expect.equal (b.Refused |> List.map (fun e -> e.Command, e.Refused)) [ -6, Some "only 3 left" ] "b knows why"
            Expect.equal (b.Pending.Length, a.Refused.Length) (0, 0) "nothing left to send"
        testCase "a delivery that is repeated, because the answer was lost, is done once" <| fun () ->
            let r = Replica.create "a" 0 |> issue 4
            let server = deliver r.Pending (Authority.create 0, [])
            let authority, log = deliver r.Pending server
            Expect.equal (authority.State, log.Length) (4, 1) "once"
            let r = Replica.receive apply 0 log r
            Expect.equal (r.View, r.Pending.Length) (4, 0) "and the replica learns it from the log"
        testCase "entries read before are skipped, a gap changes nothing" <| fun () ->
            let _, log = deliver (Replica.create "a" 0 |> issue 1 |> issue 2).Pending (Authority.create 0, [])
            let r = Replica.receive apply 0 log (Replica.create "b" 0)
            Expect.equal (Replica.receive apply 0 log r).View 3 "again"
            Expect.equal (Replica.receive apply 7 log r).Revision 2 "a gap"
        testCase "what was kept comes back as it was, and the authority replays its log to the same state" <| fun () ->
            let r, (authority, log) = sync (Replica.create "a" 0 |> issue 8) (Authority.create 0, [])
            let r = issue -3 r
            let back = Replica.restore apply "a" 0 log r.Next r.Pending
            Expect.equal (back.View, back.Base, back.Revision, back.Next, back.Pending.Length) (r.View, r.Base, r.Revision, r.Next, 1) "replica"
            Expect.equal (log |> List.fold (Authority.replay apply) (Authority.create 0)) authority "authority"
        testCase "an accepted entry that does not apply here is noticed" <| fun () ->
            let r = Replica.receive apply 0 [ { Device = "x"; Seq = 1; Command = -1; Refused = None } ] (Replica.create "a" 0)
            Expect.isTrue r.Diverged "the programs differ"
        testCase "take answers the commands of a device once" <| fun () ->
            let a, entries = Authority.take apply "a" [ 1, 5; 2, -9; 3, 1 ] (Authority.create 0)
            Expect.equal (a.State, entries |> List.map (fun e -> e.Seq, e.Refused)) (6, [ 1, None; 2, Some "only 5 left"; 3, None ]) "in order"
            let again, none = Authority.take apply "a" [ 1, 5; 3, 1 ] a
            Expect.equal (again.State, none.Length) (6, 0) "a second delivery changes nothing"
        testCase "the messages go to text and back" <| fun () ->
            let r = Replica.create "a" 0 |> issue 5 |> issue -2
            let sent = ReplicaWire.outgoing 1 r
            Expect.equal sent.Commands [ 1, 5 ] "cut to the limit"
            let read (j: Json) = match Json.parse (Json.stringify j) with Ok v -> v | Error e -> failwith e
            Expect.equal (ReplicaWire.pushOf codec (read (ReplicaWire.push codec sent))) (Ok sent) "push"
            let _, entries = Authority.take apply "a" [ 1, 5; 2, -9 ] (Authority.create 0)
            let pulled = { From = 0; Total = 2; Entries = entries }
            Expect.equal (ReplicaWire.pullOf codec (read (ReplicaWire.pull codec pulled))) (Ok pulled) "pull"
            Expect.isTrue (ReplicaWire.pushOf codec (JObj [ "device", JStr "a" ]) |> Result.isError) "a message with a part missing"
      ]
      testList "Store: replica kept" [
        testCase "what is kept is read back over several pages, and only what grew is written again" <| fun () ->
            let store = Store.memory ()
            Expect.equal (loaded store) (Ok None) "nothing yet"
            let made = [ 1 .. 450 ] |> List.fold (fun r _ -> issue 1 r) (Replica.create "a" 0)
            let synced, (_, log) = sync made (Authority.create 0, [])
            let more = synced |> issue -3
            saved store more log 0
            match loaded store with
            | Ok(Some kept) ->
                let back = Replica.restore apply kept.Device 0 kept.Log kept.Next kept.Pending
                Expect.equal (back.View, back.Base, back.Revision, back.Next, back.Pending.Length) (447, 450, 450, 452, 1) "as it was"
            | other -> failwith "not read back"
            // the first pages are not written again: what stands there stays
            store.Save "log/0" "[]" ignore
            saved store more log 450
            Expect.equal (loaded store |> Result.map (fun _ -> ())) (Error "a page of the log is cut short") "a page that lost entries is told"
      ] ]
