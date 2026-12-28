namespace FSharp.Wasm.Accounts

open System
open FSharp.Wasm.Data

/// The keys and values of a server, and its clock (milliseconds since 1970).  Two requests for one set of records must not run into each other: the host runs one at a time,
/// or repeats one whose write lost.
type Table =
    { Get: string -> string option
      Put: string -> string -> unit
      Now: unit -> float }

/// The server: per set of records its accounts, a list of sealed entries that only grows, and the actors it has handed out.
/// Keys: `s/<code>/users`, `s/<code>/head`, `s/<code>/<n>` ("compartment author blob"), `s/<code>/actors`, `s/<code>/miss/<login>`.
/// It holds devices to the roles: a person is handed only the kinds of data they read, and only what they write is kept.  Guessing a password is slowed per account.
[<RequireQualifiedAccess>]
module Ledger =

    /// Entries handed out per answer.
    [<Literal>]
    let private Page = 50

    /// What one set of records can hold: far above years of use, low enough that a runaway client cannot fill a store without end.
    [<Literal>]
    let private MostEntries = 100000

    /// So many different wrong passwords within so many minutes, and the account takes no sign-in until they have passed.
    [<Literal>]
    let private Guesses = 10

    [<Literal>]
    let private Pause = 15

    /// A code names the keys of a set of records: long, and nothing that could leave them.
    let validCode (code: string) : bool =
        code.Length >= 16 && code.Length <= 64 && code |> Seq.forall (fun c -> Char.IsLetterOrDigit c || c = '-')

    let private actorFor (table: Table) (key: string) (wanted: int) : int option =
        let taken =
            match table.Get key with
            | Some list -> list.Split(',') |> Array.choose Numbers.parseInt |> Set.ofArray
            | None -> Set.empty
        let free =
            if wanted >= 0 && wanted < Wire.Actors && not (taken.Contains wanted) then Some wanted
            else Seq.init Wire.Actors id |> Seq.tryFind (fun a -> not (taken.Contains a))
        free |> Option.map (fun a ->
            table.Put key (taken.Add a |> Seq.map string |> String.concat ",")
            a)

    let private readUsers (p: Policy<'r, 'c>) (table: Table) (space: string) : Account<'r> list =
        match table.Get(space + "users") |> Option.map Json.parse with
        | Some(Ok(JArr items)) -> items |> List.choose (Account.ofJson p)
        | _ -> []

    /// The server's word: a change is numbered after what it replaces, and the verifier and keys it leaves empty stay.
    let private merge (users: Account<'r> list) (changes: Account<'r> list) : Account<'r> list =
        changes
        |> List.fold (fun (all: Account<'r> list) change ->
            match all |> List.tryFind (fun u -> u.Login = change.Login) with
            | Some old ->
                let next =
                    { change with
                        Version = old.Version
                        Verifier = (if change.Verifier = "" then old.Verifier else change.Verifier)
                        Keyring = (if change.Keyring = "" then old.Keyring else change.Keyring) }
                if next = old then all
                else all |> List.map (fun u -> if u.Login = change.Login then { next with Version = old.Version + 1 } else u)
            | None -> all @ [ change ]) users

    /// Who asks, and the accounts as the request leaves them.  A set of records begins with the request that brings its first manager.
    let private admit (p: Policy<'r, 'c>) (users: Account<'r> list) (login: string) (proof: string) (changes: Account<'r> list) =
        let proves (a: Account<'r>) = a.Login = login && a.Verifier <> "" && a.Verifier = Account.verifier proof
        let denied = Error(401, "unknown login or wrong password")
        let manager = (Policy.title p (Policy.founder p)).ToLowerInvariant()
        if users.IsEmpty then
            match changes |> List.tryFind proves with
            | Some founder when p.Manages founder.Role -> Ok(founder, merge [] changes)
            | _ -> denied
        else
            match users |> List.tryFind proves with
            | None -> denied
            | Some me when me.Disabled -> Error(403, "this account is disabled")
            | Some me ->
                // whoever does not manage changes their password, and nothing else of any account
                let allowed =
                    if p.Manages me.Role then Some changes
                    elif changes |> List.forall (fun c -> c.Login = login) then
                        Some(changes |> List.map (fun c -> { me with Verifier = c.Verifier; Keyring = c.Keyring; Temporary = false }))
                    else None
                match allowed with
                | None -> Error(403, "only a " + manager + " changes accounts")
                | Some changes ->
                    let next = merge users changes
                    if next |> List.exists (fun a -> a.Verifier = "" || a.Keyring = "") then Error(400, "an account needs its verifier and its keys")
                    elif not (next |> List.exists (fun a -> p.Manages a.Role && not a.Disabled)) then Error(409, "a " + p.Noun + " keeps one active " + manager)
                    else Ok(next |> List.find (fun u -> u.Login = login), next)

    /// Count the wrong passwords of one account.  The same one again is a device that still has the old password, not another guess; a right one does not reset the count,
    /// or whoever guesses would go on for as long as the owner keeps synchronising.
    let private guarded (table: Table) (key: string) (proof: string) (admit: unit -> Result<'a, int * string>) : Result<'a, int * string> =
        let now = int (table.Now() / 60000.0)
        let count, since, last =
            match (table.Get key |> Option.defaultValue "").Split(' ') with
            | [| count; since; last |] ->
                match Numbers.parseInt count, Numbers.parseInt since with
                | Some count, Some since when now - since < Pause -> count, since, last
                | _ -> 0, now, ""
            | _ -> 0, now, ""
        if count >= Guesses then Error(429, "too many wrong passwords: try again in " + string Pause + " minutes")
        else
            match admit () with
            | Error(401, _) as denied ->
                let tried = Account.verifier proof
                if tried <> last then table.Put key (String.concat " " [ string (count + 1); string since; tried ])
                denied
            | other -> other

    /// Who asks, behind the slowing of guesses: counted for accounts that exist only, so a client cannot fill the store with names it made up.
    let private authenticate (p: Policy<'r, 'c>) (table: Table) (space: string) (users: Account<'r> list) (login: string) (proof: string) (changes: Account<'r> list) =
        let admitted () = admit p users login proof changes
        if users |> List.exists (fun u -> u.Login = login) then guarded table (space + "miss/" + login) proof admitted
        else admitted ()

    let private validId (id: string) : bool =
        id.Length > 0 && id.Length <= 64 && id |> Seq.forall (fun c -> (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9') || c = '-')

    /// May this person store or read a file of a kind of data (`Wire.FileHeader`)?  The ledger holds no file: it answers with what its host is to do with its blob store,
    /// "put <key>" or "get <key>".  `size`: the length of the body.
    let file (p: Policy<'r, 'c>) (table: Table) (header: string -> string option) (size: int) : Result<string, int * string> =
        match header Wire.CodeHeader, header Wire.UserHeader, header Wire.ProofHeader, header Wire.FileHeader |> Option.map (fun v -> v.Split(' ')) with
        | Some code, Some login, Some proof, Some [| verb; key; id |] when validCode code && Account.validLogin login && validId id && (verb = "put" || verb = "get") ->
            let space = "s/" + code + "/"
            match authenticate p table space (readUsers p table space) login proof [], Policy.compartmentOfKey p key with
            | Error e, _ -> Error e
            | _, None -> Error(400, "no such kind of data")
            | Ok(me, _), Some c ->
                let right = p.Grant me.Role c
                if right = Right.Hidden || (verb = "put" && right <> Right.Write) then Error(403, "your role does not allow this")
                elif size > Wire.LongestEntry then Error(413, "the file is too large")
                else Ok(verb + " " + space + "file/" + key + "/" + id)
        | _ -> Error(400, "a " + p.Noun + " code, a login, a proof and a file are needed")

    /// What a push does: the answer, or a status and the reason.
    let exchange (p: Policy<'r, 'c>) (table: Table) (code: string) (login: string) (proof: string) (push: Push<'r, 'c>) : Result<Answer<'r, 'c>, int * string> =
        let space = "s/" + code + "/"
        let head = table.Get(space + "head") |> Option.bind Numbers.parseInt |> Option.defaultValue 0
        let users = readUsers p table space
        match authenticate p table space users login proof push.Accounts with
        | Error e -> Error e
        | Ok _ when push.Since < 0 || push.Since > head -> Error(409, "the " + p.Noun + " does not have that many entries")
        | Ok _ when push.Entries |> List.exists (fun e -> e.Blob.Length > Wire.LongestEntry) -> Error(413, "entry too long")
        | Ok _ when head + push.Entries.Length > MostEntries -> Error(507, "the " + p.Noun + " is full")
        | Ok(me, next) ->
            if next <> users then table.Put (space + "users") (Json.stringify (JArr(List.map (Account.json p) next)))
            let until = min head (push.Since + Page)
            let entries =
                [ for n in push.Since .. until - 1 do
                    match (table.Get(space + string n) |> Option.defaultValue "").Split(' ') with
                    | [| compartment; author; blob |] ->
                        match Policy.compartmentOfKey p compartment with
                        | Some c when p.Grant me.Role c <> Right.Hidden -> yield { Author = author; Compartment = c; Blob = blob }
                        | _ -> ()
                    | _ -> () ]
            let more = until < head
            let actor = push.Join |> Option.bind (actorFor table (space + "actors"))
            // entries are kept once the device has seen everything before them
            let kept = if more then [] else push.Entries |> List.filter (fun e -> p.Grant me.Role e.Compartment = Right.Write && e.Blob.IndexOf ' ' < 0)
            kept |> List.iteri (fun i e -> table.Put (space + string (head + i)) (Policy.compartment p e.Compartment + " " + login + " " + e.Blob))
            if not kept.IsEmpty then table.Put (space + "head") (string (head + kept.Length))
            Ok
                { Next = (if more then until else head + kept.Length)
                  Entries = entries
                  Accepted = not more
                  Refused = (if more then 0 else push.Entries.Length - kept.Length)
                  More = more
                  Actor = actor
                  Accounts = next |> List.map (fun u -> if u.Login = login then u else Account.shown u) }

    /// A `POST` to `Wire.Path`, for whatever server: the headers by name and the body in, the status and the JSON of the answer out.
    let handle (p: Policy<'r, 'c>) (table: Table) (header: string -> string option) (body: string) : int * string =
        let refuse (status: int) (why: string) = status, Json.stringify (JObj [ "error", JStr why ])
        match header Wire.CodeHeader, header Wire.UserHeader, header Wire.ProofHeader, Wire.readPush p body with
        | Some code, Some login, Some proof, Some push when validCode code && Account.validLogin login ->
            match exchange p table code login proof push with
            | Ok a -> 200, Wire.answerText p a
            | Error(status, why) -> refuse status why
        | _ -> refuse 400 ("a " + p.Noun + " code, a login, a proof and a push are needed")
