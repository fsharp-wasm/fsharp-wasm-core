/// People who share sealed records: a small company, its devices and its server in one process.  The cryptography here only has to behave like it (what is sealed opens with its own
/// key or password and with nothing else).
module FSharp.Wasm.Libs.AccountsTests

open System.Collections.Generic
open FSharp.Wasm.Data
open FSharp.Wasm.Accounts
open Wasmecto

type private Role =
    | Owner
    | Clerk

type private Data =
    | Shared
    | Money

let private policy : Policy<Role, Data> =
    { Scope = "shop"; Noun = "company"; Roles = [ Owner, "owner", "Owner"; Clerk, "clerk", "Clerk" ]; Compartments = [ Shared, "shared"; Money, "money" ]
      Grant = fun role data -> if role = Owner || data = Shared then Right.Write else Right.Hidden
      Manages = (fun role -> role = Owner)
      Newcomer = Clerk
      Shortest = 8 }

let private password = "correct horse"

type private Server() =
    let store = Dictionary<string, string>()
    let mutable now = 1.8e12
    let table : Table =
        { Get = (fun key -> match store.TryGetValue key with | true, v -> Some v | _ -> None)
          Put = fun key value -> store.[key] <- value
          Now = fun () -> now }
    member _.Wait(minutes: int) = now <- now + float minutes * 60000.0
    member _.Stored : string list = [ for kv in store -> kv.Value ]
    /// What the host keeps beside the records, as the edge host does with the server's answer.
    member val Blobs = Dictionary<string, string>()
    member val Offline = false with get, set
    member this.Handle(headers: (string * string) list, body: string) : int * string =
        let header (name: string) = headers |> List.tryFind (fun (k, _) -> k = name) |> Option.map snd
        if this.Offline then 0, ""
        elif (header Wire.FileHeader).IsNone then Ledger.handle policy table header body
        else
            match Ledger.file policy table header body.Length with
            | Error(status, why) -> status, Json.stringify (JObj [ "error", JStr why ])
            | Ok directive ->
                let key = directive.Substring(4)
                if directive.StartsWith "put " then
                    this.Blobs.[key] <- body
                    200, ""
                else
                    match this.Blobs.TryGetValue key with
                    | true, blob -> 200, blob
                    | _ -> 404, ""

let private cut (blob: string) : string * string =
    let at = blob.IndexOf '.'
    if at < 0 then blob, "" else blob.Substring(0, at), blob.Substring(at + 1)

/// One device: the session, the driver, and what the application was given to apply.  A blob of the fake vault is "digest.plain" with the plain text's spaces and newlines
/// escaped, because the server takes no space in an entry.
type private Device(server: Server, name: string, actor: int) =
    let keys = Dictionary<int, string>()
    let mutable nextKey = 0
    let mutable random = 0
    let mutable state : State<Role, Data> = Session.create actor
    let mutable records : string list = []
    let mutable notices : string list = []
    let mutable rejected = ""
    let mutable driver : Driver<Role, Data> option = None
    let queue = Queue<State<Role, Data> -> State<Role, Data>>()
    let mutable busy = false

    let pump () =
        if not busy then
            busy <- true
            while queue.Count > 0 do
                let outs, next = Session.drain (queue.Dequeue() state)
                state <- next
                for out in outs do
                    match out with
                    | Out.Run effect -> driver.Value.Run effect
                    | Out.Received items -> records <- records @ [ for _, payload in items -> payload ]
                    | Out.Entered
                    | Out.Left -> records <- []
                    | Out.Notice text -> notices <- text :: notices
                    | Out.Rejected why -> rejected <- why
                    | Out.Changed
                    | Out.Settled -> ()
            busy <- false

    let apply (change: State<Role, Data> -> State<Role, Data>) =
        queue.Enqueue change
        pump ()

    let escape (s: string) = s.Replace("%", "%25").Replace(" ", "%20").Replace("\n", "%0A").Replace("\t", "%09")
    let unescape (s: string) = s.Replace("%09", "\t").Replace("%0A", "\n").Replace("%20", " ").Replace("%25", "%")

    let openUnder (mark: string) (blob: string) (plain: string -> unit) (failed: string -> unit) =
        let head, rest = cut blob
        if head = mark then plain (unescape rest) else failed "wrong key"

    let crypto : Crypto =
        { Random =
            fun _ ->
                random <- random + 1
                name + "random" + string random + "-xxxxxxxxxxxxxxxx"
          Adopt =
            fun secret key _ ->
                nextKey <- nextKey + 1
                keys.[nextKey] <- Account.verifier secret
                key nextKey
          Seal = fun id text sealed' failed -> if keys.ContainsKey id then sealed' (keys.[id] + "." + escape text) else failed "locked"
          Unseal = fun id blob plain failed -> if keys.ContainsKey id then openUnder keys.[id] blob plain failed else failed "locked"
          Lock = fun id -> keys.Remove id |> ignore
          SealUnder = fun password text sealed' _ -> sealed' (Account.verifier ("under:" + password) + "." + escape text)
          OpenUnder = fun password blob plain failed -> openUnder (Account.verifier ("under:" + password)) blob plain failed
          Derive = fun password salt derived _ -> derived (Account.verifier (password + "|" + salt)) }

    let ports : Ports =
        { Crypto = crypto
          Post =
            fun headers body answered ->
                let status, text = server.Handle(headers, body)
                answered status text }

    do driver <- Some(Driver(policy, ports, fun reply -> apply (Session.reply policy 1000L reply)))

    member _.State = state
    member _.Records = records
    member _.Notices = notices
    member _.Rejected = rejected
    member _.Keys = keys.Count
    member _.Do(change: State<Role, Data> -> State<Role, Data>) = apply change

    /// Fill the form of a purpose and submit it; the reason when it is refused.
    member _.Submit(purpose: Purpose, values: (string * string) list) : string =
        let value (key: string) = values |> List.tryFind (fun (k, _) -> k = key) |> Option.map snd |> Option.defaultValue ""
        match Session.submit policy purpose value state with
        | Ok next ->
            apply (fun _ -> next)
            ""
        | Error why -> why

    member val Shelf = FSharp.Wasm.Store.Store.memory ()
    member val Files : FileReply list = [] with get, set
    member this.File(effect: string * string -> FileEffect<Data>) =
        let code = state.Code
        let login = state.Me |> Option.map (fun m -> m.Login) |> Option.defaultValue ""
        driver.Value.Files(this.Shelf, effect (code, login), fun r -> this.Files <- this.Files @ [ r ])

    member _.Write(data: Data, text: string) = apply (Session.written 1000L "note" [ data, text ])
    member _.Sync() = apply (Session.sync policy)

    member _.Saved : Json = JObj(Session.save policy state)
    member _.Restore(saved: Json) = apply (fun _ -> Session.restore policy saved)

let private founded (server: Server) : Device =
    let d = Device(server, "a", 1)
    d.Submit(Purpose.FoundSpace, [ "name", "Head"; "login", "Owner1"; "password", password; "repeat", password ]) |> ignore
    d

/// The owner's device, connected, with a clerk's account and one entry of each kind.
let private company () : Server * Device =
    let server = Server()
    let a = founded server
    a.Submit(Purpose.NewAccount, [ "name", "Second"; "login", "clerk1"; "role", "Clerk"; "password", password ]) |> ignore
    a.Write(Shared, "the door code is 12")
    a.Write(Money, "the till holds 40")
    a.Do(Session.connect policy)
    server, a

let private joined (server: Server) (first: Device) : Device =
    let b = Device(server, "b", 2)
    b.Submit(Purpose.JoinSpace, [ "code", first.State.Code; "login", "clerk1"; "password", password ]) |> ignore
    b

let private accounts =
    testList "Accounts" [
        testCase "a verifier is the SHA-256 of the proof" <| fun () ->
            Expect.equal (Account.verifier "abc") "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad" "FIPS 180-4"

        testCase "a founder is signed in; forms are checked" <| fun () ->
            let d = Device(Server(), "a", 1)
            Expect.equal (d.Submit(Purpose.FoundSpace, [ "name", "Head"; "login", "owner1"; "password", "short" ])) "At least 8 characters." "short"
            Expect.equal (d.Submit(Purpose.FoundSpace, [ "name", "Head"; "login", "owner1"; "password", password; "repeat", "other words" ])) "The two passwords differ." "differ"
            Expect.equal (d.Submit(Purpose.NewAccount, [])) "This is not yours to do." "nobody is signed in"
            d.Submit(Purpose.FoundSpace, [ "name", "Head"; "login", "Owner1"; "password", password; "repeat", password ]) |> ignore
            Expect.equal (d.State.Me |> Option.map (fun a -> a.Login, a.Role)) (Some("owner1", Owner)) "signed in, the login in lower case"
            Expect.equal d.Keys 2 "a key for each kind of data"

        testCase "what is written is kept sealed, and opens again only with the password" <| fun () ->
            let server = Server()
            let d = founded server
            d.Write(Shared, "the door code is 12")
            let again = Device(server, "a", 1)
            again.Restore d.Saved
            Expect.equal (again.State.Me, again.Records, again.Keys) (None, [], 0) "nothing"
            again.Submit(Purpose.SignIn, [ "login", "owner1"; "password", "not the password" ]) |> ignore
            Expect.isTrue (again.State.Me.IsNone && again.Rejected <> "") "wrong"
            again.Submit(Purpose.SignIn, [ "login", "owner1"; "password", password ]) |> ignore
            Expect.equal again.Records [ "the door code is 12" ] "the same records"
            Expect.equal (again.State.Trail |> List.map (fun s -> s.By, s.What)) [ "owner1", "note" ] "and who wrote them"

        testCase "a clerk joins and gets what a clerk reads" <| fun () ->
            let server, a = company ()
            let b = joined server a
            Expect.equal (b.State.Me |> Option.map (fun x -> x.Role)) (Some Clerk) "signed in"
            Expect.equal b.Records [ "the door code is 12" ] "no money"
            Expect.isTrue (b.State.Actor <> a.State.Actor) "its own actor"
            Expect.isFalse (server.Stored |> List.exists (fun v -> v.Contains password)) "no password on the server"

        testCase "signed out, nothing read stays" <| fun () ->
            let server, a = company ()
            a.Do Session.signOut
            Expect.equal (a.State.Me, a.Records, a.Keys, a.State.Trail) (None, [], 0, []) "gone"

        testCase "a disabled account is signed out at its next exchange" <| fun () ->
            let server, a = company ()
            let b = joined server a
            a.Do(Session.setDisabled policy "clerk1" true)
            b.Sync()
            Expect.isTrue (b.State.Me.IsNone && b.Records.IsEmpty) "out"

        testCase "the server takes accounts from a manager only, and keeps one" <| fun () ->
            let server, a = company ()
            let b = joined server a
            let promoted = { b.State.Me.Value with Role = Owner }
            b.Do(Session.reply policy 2000L (Reply.AccountMade promoted))
            a.Sync()
            Expect.equal (a.State.Accounts |> List.find (fun x -> x.Login = "clerk1")).Role Clerk "still a clerk"
            a.Do(Session.setDisabled policy "owner1" true)
            Expect.equal a.Notices.Head "Nobody disables their own account." "not oneself"

        testCase "guessing is slowed: ten different wrong passwords shut an account for a quarter of an hour" <| fun () ->
            let server, a = company ()
            let code = a.State.Code
            let right (login: string) = Account.verifier (password + "|" + Account.salt policy code login)
            let ask (login: string) (proof: string) =
                fst (server.Handle([ Wire.CodeHeader, code; Wire.UserHeader, login; Wire.ProofHeader, proof ], "{\"since\":0}"))
            for _ in 1 .. 20 do Expect.equal (ask "owner1" "stale") 401 "a device with an old password asks again and again"
            Expect.equal (ask "owner1" (right "owner1")) 200 "which is one guess"
            for i in 1 .. 9 do ask "owner1" ("guess" + string i) |> ignore
            Expect.equal (ask "owner1" (right "owner1")) 429 "ten guesses: the right one has to wait too"
            Expect.equal (ask "owner1" "guess10") 429 "and no more are looked at"
            Expect.equal (ask "clerk1" (right "clerk1")) 200 "other accounts go on"
            server.Wait 15
            Expect.equal (ask "owner1" (right "owner1")) 200 "after the pause"

        testCase "a file is kept sealed beside the records; who reads its kind of data opens it, and nobody else" <| fun () ->
            let server, a = company ()
            let b = joined server a
            let shelf (d: Device) (prefix: string) =
                let mutable found : string list = []
                d.Shelf.Keys prefix (function Ok keys -> found <- keys | Error _ -> ())
                found
            server.Offline <- true
            a.File(fun _ -> FileEffect.Keep(Shared, "plan-1", "the floor plan"))
            a.File(fun _ -> FileEffect.Keep(Money, "slip-1", "the pay slip"))
            a.File(FileEffect.Send)
            Expect.equal (a.Files, shelf a "out/") ([ FileReply.Kept "plan-1"; FileReply.Kept "slip-1" ], [ "out/money/slip-1"; "out/shared/plan-1" ]) "without a server they wait"
            server.Offline <- false
            a.File(FileEffect.Send)
            Expect.equal (shelf a "out/", shelf a "file/") ([], [ "file/money/slip-1"; "file/shared/plan-1" ]) "sent"
            Expect.isTrue (server.Blobs.Count = 2 && server.Blobs.Values |> Seq.forall (fun blob -> blob.IndexOf "floor plan" < 0 && blob.IndexOf "pay slip" < 0)) "sealed"
            b.File(fun (code, login) -> FileEffect.Fetch(code, login, Shared, "plan-1", true))
            b.File(fun (code, login) -> FileEffect.Fetch(code, login, Money, "slip-1", true))
            b.File(fun (code, login) -> FileEffect.Fetch(code, login, Shared, "gone", true))
            Expect.equal b.Files
                [ FileReply.Opened("plan-1", "the floor plan")
                  FileReply.Lost("slip-1", "No key for money.")
                  FileReply.Lost("gone", "The file is not on the server yet: the device that added it has to connect.") ]
                "the clerk reads what is shared"
            server.Offline <- true
            b.File(fun (code, login) -> FileEffect.Fetch(code, login, Shared, "plan-1", true))
            Expect.equal (List.last b.Files) (FileReply.Opened("plan-1", "the floor plan")) "what was opened once is on the device"

        testCase "a request without a code, a login and a proof is refused" <| fun () ->
            let server = Server()
            Expect.equal (fst (server.Handle([], "{}"))) 400 "nothing"
            Expect.equal (fst (server.Handle([ Wire.CodeHeader, "../../etc"; Wire.UserHeader, "owner1"; Wire.ProofHeader, "x" ], "{\"since\":0}"))) 400 "a path"
            Expect.equal (fst (server.Handle([ Wire.CodeHeader, "abcdefghijklmnop"; Wire.UserHeader, "owner1"; Wire.ProofHeader, "x" ], "{\"since\":0}"))) 401 "nobody"
    ]

let suites : Test list = [ accounts ]
