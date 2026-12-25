namespace FSharp.Wasm.Accounts

open FSharp.Wasm.Data

/// An entry as the device keeps it.
type Kept<'c> =
    { Entry: Entry<'c>
      /// the server has not taken it yet
      Pending: bool }

/// A line of the audit log.
type Step<'c> =
    { At: int64
      By: string
      What: string
      Compartment: 'c }

/// What is on its way to the server.
type Flight =
    { Blobs: Set<string>
      Logins: string list }

/// What a form is for.
[<RequireQualifiedAccess>]
type Purpose =
    | SignIn
    | FoundSpace
    /// a set of records to try things with: the form asks for a password, the application gives the rest
    | TrySample
    | JoinSpace
    | NewAccount
    /// a new password and, with it, the keys of a role
    | ResetAccount of login: string
    | ChangePassword

/// A field of a form; with `Options` it is a choice among them.
type FormField =
    { Key: string
      Label: string
      Secret: bool
      Options: string list
      Value: string }

/// What has to happen outside; keys and proofs of passwords stay with whoever carries it out (`Driver`).
[<RequireQualifiedAccess>]
type Effect<'r, 'c> =
    /// new records: their code, the keys of the compartments and the founder; answered by `Entered`
    | Found of login: string * name: string * password: string
    /// open the keys of an account, kept here or fetched from the server; answered by `Entered`
    | Enter of code: string * login: string * password: string * kept: Account<'r> option * synced: bool
    /// a device that is new; answered by `Joined`
    | Join of code: string * login: string * password: string * actor: int
    /// the keys of the role sealed under a password, for a new or reset account; answered by `AccountMade`
    | Hire of code: string * account: Account<'r> * password: string
    /// the person's own password; a server is told before anything changes; answered by `Rekeyed`
    | Rekey of code: string * account: Account<'r> * password: string * synced: bool
    /// seal a step of a compartment; answered by `Sealed`
    | Seal of compartment: 'c * plain: string
    /// open entries; answered by `Opened`
    | Unseal of Entry<'c> list
    | Exchange of code: string * login: string * Push<'r, 'c>
    /// forget keys and proof
    | Forget

/// What comes back from whoever carries the effects out.
[<RequireQualifiedAccess>]
type Reply<'r, 'c> =
    | Entered of code: string * account: Account<'r>
    | Joined of code: string * account: Account<'r> * answer: Answer<'r, 'c>
    | AccountMade of Account<'r>
    | Rekeyed of Account<'r>
    | Sealed of blob: string
    | Opened of (Entry<'c> * string) list
    | Answered of Answer<'r, 'c>
    /// the server turned the request down
    | Refused of status: int * why: string
    /// the exchange did not happen; it is tried again later
    | SyncNote of string
    | Failed of string

/// What the application is told, in this order.
[<RequireQualifiedAccess>]
type Out<'r, 'c> =
    | Run of Effect<'r, 'c>
    | Notice of string
    /// what the device keeps has changed: save it
    | Changed
    /// somebody is signed in and nothing is read yet: start from empty records
    | Entered
    /// opened entries, oldest first: their payloads are to be applied
    | Received of (Step<'c> * string) list
    /// signed out: nothing read may stay
    | Left
    /// the form that was submitted is done with
    | Settled
    /// what was submitted did not work
    | Rejected of string

/// Who is signed in, what is kept and what goes to the server.  Every change is a function of this; what it asks of the application is in `Outbox` (`Session.drain`).
type State<'r, 'c when 'r: equality and 'c: equality> =
    { /// the number this device edits as
      Actor: int
      Me: Account<'r> option
      Accounts: Account<'r> list
      /// logins whose accounts the server has not taken yet
      Changed: string list
      /// the code of the records, "" before there are any
      Code: string
      Synced: bool
      /// how far the server has been read, for each set of compartments somebody here reads
      Cursors: Map<string, int>
      /// newest first
      Kept: Kept<'c> list
      /// steps that wait to be sealed, oldest first; the first is being sealed
      Queue: ('c * string) list
      Flight: Flight option
      /// something changed while the server was asked
      Again: bool
      /// signing out once everything is sealed
      Leaving: bool
      /// the audit log, as far as it can be read, newest first
      Trail: Step<'c> list
      Status: string
      /// newest first
      Outbox: Out<'r, 'c> list }

[<RequireQualifiedAccess>]
module Session =

    /// What one push carries, in characters of entries.
    [<Literal>]
    let private Budget = 400000

    let create (actor: int) : State<'r, 'c> =
        { Actor = actor; Me = None; Accounts = []; Changed = []; Code = ""; Synced = false; Cursors = Map.empty; Kept = []; Queue = []; Flight = None; Again = false
          Leaving = false; Trail = []; Status = ""; Outbox = [] }

    let private emit (out: Out<'r, 'c>) (s: State<'r, 'c>) = { s with Outbox = out :: s.Outbox }
    let private run (effect: Effect<'r, 'c>) (s: State<'r, 'c>) = emit (Out.Run effect) s
    let private notice (text: string) (s: State<'r, 'c>) = emit (Out.Notice text) s
    let private changed (s: State<'r, 'c>) = emit Out.Changed s

    /// What the application is told since the last time, in order, and the state without it.
    let drain (s: State<'r, 'c>) : Out<'r, 'c> list * State<'r, 'c> = List.rev s.Outbox, { s with Outbox = [] }

    // ---- accounts --------------------------------------------------------------------------------------------------------------------------

    let account (login: string) (accounts: Account<'r> list) : Account<'r> option = accounts |> List.tryFind (fun a -> a.Login = login)

    let private upsert (a: Account<'r>) (accounts: Account<'r> list) : Account<'r> list =
        if accounts |> List.exists (fun x -> x.Login = a.Login) then accounts |> List.map (fun x -> if x.Login = a.Login then a else x)
        else accounts @ [ a ]

    /// The accounts after the server has spoken: its word holds, except for what is still on its way there, and the keys kept here stay as long as the account has not changed.
    let private learn (kept: Account<'r> list) (pending: string list) (theirs: Account<'r> list) : Account<'r> list =
        let merged =
            theirs |> List.map (fun t ->
                match account t.Login kept with
                | Some mine when List.contains t.Login pending -> mine
                | Some mine when t.Keyring = "" && mine.Version = t.Version -> mine
                | _ -> t)
        merged @ (kept |> List.filter (fun a -> (account a.Login theirs).IsNone))

    let manages (p: Policy<'r, 'c>) (s: State<'r, 'c>) : bool =
        match s.Me with
        | Some me -> p.Manages me.Role
        | None -> false

    let private activeManagers (p: Policy<'r, 'c>) (s: State<'r, 'c>) : int =
        (s.Accounts |> List.filter (fun a -> p.Manages a.Role && not a.Disabled)).Length

    let private keepsOne (p: Policy<'r, 'c>) : string = "A " + p.Noun + " keeps one active " + (Policy.title p (Policy.founder p)).ToLowerInvariant() + "."

    // ---- the exchange ----------------------------------------------------------------------------------------------------------------------

    /// The cursor of a role: what the server hands out depends on the compartments, so two who read the same share it.
    let private reading (p: Policy<'r, 'c>) (role: 'r) : string = Policy.reads p role |> List.map (Policy.compartment p) |> String.concat ","

    /// Entries of the compartments the person writes that the server has not taken, up to the budget.
    let private outgoing (p: Policy<'r, 'c>) (s: State<'r, 'c>) (me: Account<'r>) : Entry<'c> list =
        let rec take (size: int) (rest: Entry<'c> list) =
            match rest with
            | e :: others when size = 0 || size + e.Blob.Length <= Budget -> e :: take (size + e.Blob.Length) others
            | _ -> []
        s.Kept |> List.rev |> List.choose (fun k -> if k.Pending && p.Grant me.Role k.Entry.Compartment = Right.Write then Some k.Entry else None) |> take 0

    /// Ask the server, unless it is being asked: then once more when it has answered.
    let sync (p: Policy<'r, 'c>) (s: State<'r, 'c>) : State<'r, 'c> =
        match s.Me with
        | Some me when s.Synced ->
            match s.Flight with
            | Some _ -> { s with Again = true }
            | None ->
                let entries = outgoing p s me
                let accounts = s.Changed |> List.filter (fun l -> manages p s || l = me.Login) |> List.choose (fun l -> account l s.Accounts)
                // a device that has never had an answer says which actor it edits as, so that no other device is given the same one
                let join = if s.Cursors.IsEmpty then Some s.Actor else None
                let push = { Since = Map.tryFind (reading p me.Role) s.Cursors |> Option.defaultValue 0; Entries = entries; Join = join; Accounts = accounts }
                { s with
                    Flight = Some { Blobs = entries |> List.map (fun e -> e.Blob) |> Set.ofList; Logins = accounts |> List.map (fun a -> a.Login) }
                    Again = false; Status = "Synchronising…" }
                |> run (Effect.Exchange(s.Code, me.Login, push))
        | _ -> s

    // ---- signing out -----------------------------------------------------------------------------------------------------------------------

    /// Nothing that was read stays; what is kept stays sealed.
    let private forget (s: State<'r, 'c>) : State<'r, 'c> =
        { s with Me = None; Queue = []; Flight = None; Again = false; Leaving = false; Trail = []; Status = "" } |> run Effect.Forget |> emit Out.Left |> changed

    /// Sign out, once everything written is sealed.
    let signOut (s: State<'r, 'c>) : State<'r, 'c> =
        if s.Me.IsNone then s
        elif s.Queue.IsEmpty then forget s
        else { s with Leaving = true }

    // ---- keeping what was written ----------------------------------------------------------------------------------------------------------

    /// What was written, as payloads of their compartments: each goes into the queue with who, when and what in front of it, and into the audit log.
    let written (at: int64) (label: string) (parts: ('c * string) list) (s: State<'r, 'c>) : State<'r, 'c> =
        match s.Me with
        | None -> s
        | Some me ->
            let what = label.Replace('\t', ' ').Replace('\n', ' ')
            let queued = [ for c, payload in parts -> c, string at + "\t" + me.Login + "\t" + what + "\n" + payload ]
            let trail = [ for c, _ in parts -> { At = at; By = me.Login; What = what; Compartment = c } ]
            let next = { s with Queue = s.Queue @ queued; Trail = trail @ s.Trail }
            match s.Queue, queued with
            | [], (c, plain) :: _ -> run (Effect.Seal(c, plain)) next
            | _ -> next

    /// The head of the queue is sealed: it is kept, and the next one goes.
    let private sealedBlob (p: Policy<'r, 'c>) (blob: string) (s: State<'r, 'c>) : State<'r, 'c> =
        match s.Queue, s.Me with
        | (compartment, _) :: rest, Some me ->
            let entry = { Author = me.Login; Compartment = compartment; Blob = blob }
            let next = changed { s with Kept = { Entry = entry; Pending = true } :: s.Kept; Queue = rest }
            match rest with
            | (c, plain) :: _ -> run (Effect.Seal(c, plain)) next
            | [] -> if next.Leaving then forget next else sync p next
        | _ -> s

    /// The log line and the payload of an opened entry.
    let private parse (entry: Entry<'c>) (plain: string) : (Step<'c> * string) option =
        let cut = plain.IndexOf '\n'
        if cut < 0 then None
        else
            match plain.Substring(0, cut).Split('\t') with
            | [| at; by; what |] ->
                Numbers.parseFloat at |> Option.map (fun at -> { At = int64 at; By = by; What = what; Compartment = entry.Compartment }, plain.Substring(cut + 1))
            | _ -> None

    /// Entries were opened: their payloads are for the application; those that are new to this device are kept.
    let private opened (items: (Entry<'c> * string) list) (s: State<'r, 'c>) : State<'r, 'c> =
        if s.Me.IsNone then s
        else
            let parsed = items |> List.choose (fun (e, plain) -> parse e plain |> Option.map (fun p -> e, p))
            let known = s.Kept |> List.map (fun k -> k.Entry.Blob) |> Set.ofList
            let arrived = [ for e, _ in parsed do if not (known.Contains e.Blob) then yield { Entry = e; Pending = false } ]
            { s with Kept = List.rev arrived @ s.Kept; Trail = [ for _, (step, _) in List.rev parsed -> step ] @ s.Trail }
            |> emit (Out.Received [ for _, payload in parsed -> payload ])

    // ---- coming in -------------------------------------------------------------------------------------------------------------------------

    /// What an account reads of what is kept, oldest first.
    let private readable (p: Policy<'r, 'c>) (s: State<'r, 'c>) (role: 'r) : Entry<'c> list =
        s.Kept |> List.rev |> List.choose (fun k -> if p.Grant role k.Entry.Compartment <> Right.Hidden then Some k.Entry else None)

    /// The keys of the account are held.
    let private entered (p: Policy<'r, 'c>) (code: string) (me: Account<'r>) (s: State<'r, 'c>) : State<'r, 'c> =
        let s =
            { s with Me = Some me; Code = code; Accounts = upsert me s.Accounts; Trail = []; Queue = []; Flight = None; Again = false; Leaving = false }
            |> emit Out.Entered
            |> changed
        let cached = readable p s me.Role
        sync p (if cached.IsEmpty then s else run (Effect.Unseal cached) s)

    /// What the server said.
    let private answered (p: Policy<'r, 'c>) (a: Answer<'r, 'c>) (s: State<'r, 'c>) : State<'r, 'c> =
        match s.Me with
        | None -> s
        | Some me ->
            let flight = defaultArg s.Flight { Blobs = Set.empty; Logins = [] }
            let kept =
                if a.Accepted then s.Kept |> List.map (fun k -> if k.Pending && flight.Blobs.Contains k.Entry.Blob then { k with Pending = false } else k)
                else s.Kept
            let pending = if a.Accepted then s.Changed |> List.filter (fun l -> not (List.contains l flight.Logins)) else s.Changed
            let accounts = learn s.Accounts pending a.Accounts
            let next =
                changed
                    { s with
                        Kept = kept; Changed = pending; Accounts = accounts; Flight = None; Cursors = Map.add (reading p me.Role) a.Next s.Cursors
                        Status = "Synchronised" }
            let next = if a.Refused > 0 then notice "The server did not take some changes: your role does not write them." next else next
            match account me.Login accounts with
            | Some now when now.Disabled || now.Role <> me.Role ->
                signOut next |> notice (if now.Disabled then "This account was disabled." else "Your role changed: sign in again.")
            | now ->
                let next = { next with Me = now |> Option.orElse next.Me }
                let known = next.Kept |> List.map (fun k -> k.Entry.Blob) |> Set.ofList
                let fresh = a.Entries |> List.filter (fun e -> not (known.Contains e.Blob) && p.Grant me.Role e.Compartment <> Right.Hidden)
                let next = if fresh.IsEmpty then next else run (Effect.Unseal fresh) next
                // more to fetch, something new since the question, or entries that did not fit into it
                if a.More || next.Again || (a.Accepted && not (outgoing p next me).IsEmpty) then sync p next else next

    let private refused (status: int) (why: string) (s: State<'r, 'c>) : State<'r, 'c> =
        let s = { s with Flight = None; Status = why }
        match s.Me with
        | Some me when status = 401 || status = 403 && why.Contains "disabled" ->
            // the password was set anew elsewhere: what is kept of the account does not open the server any more
            let stale = if status = 401 then { me with Keyring = ""; Verifier = "" } else { me with Disabled = true }
            let s = { s with Accounts = upsert stale s.Accounts; Changed = s.Changed |> List.filter (fun l -> l <> me.Login) }
            signOut s |> notice (if status = 401 then "Your password was changed: sign in with the new one." else "This account was disabled.")
        | _ -> s

    /// This device joins: the first answer of the server tells it who is there.
    let private joined (p: Policy<'r, 'c>) (code: string) (me: Account<'r>) (a: Answer<'r, 'c>) (s: State<'r, 'c>) : State<'r, 'c> =
        match a.Actor with
        | None -> s |> notice ("The " + p.Noun + " has no room for another device.") |> emit (Out.Rejected "No room for another device.")
        | Some actor ->
            // the answer is in hand: nothing is asked before it is applied
            let s = entered p code me { s with Actor = actor; Synced = false; Accounts = a.Accounts; Kept = []; Changed = []; Cursors = Map.empty }
            answered p a { s with Synced = true }

    /// Turn synchronising on: everything kept and every account goes to the server.
    let connect (p: Policy<'r, 'c>) (s: State<'r, 'c>) : State<'r, 'c> =
        if s.Synced || not (manages p s) then sync p s
        else
            { s with Synced = true; Changed = s.Accounts |> List.map (fun a -> a.Login); Kept = s.Kept |> List.map (fun k -> { k with Pending = true }) }
            |> notice ("Connected. Other devices join with the " + p.Noun + " code, a login and its password.")
            |> changed
            |> sync p

    // ---- the accounts ----------------------------------------------------------------------------------------------------------------------

    /// The keys of an account's role sealed under a password, for an account the application makes itself.
    let hire (account: Account<'r>) (password: string) (s: State<'r, 'c>) : State<'r, 'c> = run (Effect.Hire(s.Code, account, password)) s

    /// An account was made or set anew here.
    let private accountMade (p: Policy<'r, 'c>) (at: int64) (a: Account<'r>) (s: State<'r, 'c>) : State<'r, 'c> =
        match s.Me with
        | None -> s
        | Some me ->
            { s with
                Accounts = upsert a s.Accounts; Changed = (s.Changed |> List.filter (fun l -> l <> a.Login)) @ [ a.Login ]
                Trail = { At = at; By = me.Login; What = "account " + a.Login; Compartment = (Policy.compartments p).Head } :: s.Trail }
            |> notice ("The account " + a.Login + " is ready. Its password is to be changed at the first sign-in.")
            |> emit Out.Settled
            |> changed
            |> sync p

    /// The person's own password was changed (and, if they synchronise, the server knows).
    let private rekeyed (a: Account<'r>) (s: State<'r, 'c>) : State<'r, 'c> =
        let others = s.Changed |> List.filter (fun l -> l <> a.Login)
        { s with Me = Some a; Accounts = upsert a s.Accounts; Changed = (if s.Synced then others else others @ [ a.Login ]) }
        |> notice "Your password is changed."
        |> emit Out.Settled
        |> changed

    let setDisabled (p: Policy<'r, 'c>) (login: string) (disabled: bool) (s: State<'r, 'c>) : State<'r, 'c> =
        match s.Me, account login s.Accounts with
        | Some me, Some a when p.Manages me.Role ->
            if disabled && login = me.Login then notice "Nobody disables their own account." s
            elif disabled && p.Manages a.Role && activeManagers p s < 2 then notice (keepsOne p) s
            else
                // what the server has already is not sent again: the person may have changed their password since
                let known = s.Synced && not (List.contains login s.Changed)
                let next = { a with Disabled = disabled; Version = a.Version + 1; Verifier = (if known then "" else a.Verifier); Keyring = (if known then "" else a.Keyring) }
                { s with Accounts = upsert next s.Accounts; Changed = (s.Changed |> List.filter (fun l -> l <> login)) @ [ login ] } |> changed |> sync p
        | _ -> s

    let reply (p: Policy<'r, 'c>) (at: int64) (r: Reply<'r, 'c>) (s: State<'r, 'c>) : State<'r, 'c> =
        match r with
        | Reply.Entered(code, me) -> entered p code me s
        | Reply.Joined(code, me, answer) -> joined p code me answer s
        | Reply.AccountMade a -> accountMade p at a s
        | Reply.Rekeyed a -> rekeyed a s
        | Reply.Sealed blob -> sealedBlob p blob s
        | Reply.Opened items -> opened items s
        | Reply.Answered answer -> answered p answer s
        | Reply.Refused(status, why) -> refused status why s
        | Reply.SyncNote text -> { s with Status = text; Flight = None }
        | Reply.Failed why -> emit (Out.Rejected why) s

    // ---- the forms -------------------------------------------------------------------------------------------------------------------------

    /// Whether the form of a purpose may be opened by whoever is here.
    let allowed (p: Policy<'r, 'c>) (purpose: Purpose) (s: State<'r, 'c>) : bool =
        match purpose with
        | Purpose.SignIn | Purpose.FoundSpace | Purpose.TrySample | Purpose.JoinSpace -> s.Me.IsNone
        | Purpose.NewAccount | Purpose.ResetAccount _ -> manages p s
        | Purpose.ChangePassword -> s.Me.IsSome

    /// The form cannot be left: a password that was given by somebody else is changed first.
    let forced (purpose: Purpose) (s: State<'r, 'c>) : bool =
        purpose = Purpose.ChangePassword && (match s.Me with Some me -> me.Temporary | None -> false)

    let private field (key: string) (label: string) : FormField = { Key = key; Label = label; Secret = false; Options = []; Value = "" }
    let private secret (key: string) (label: string) : FormField = { field key label with Secret = true }

    /// What the form of a purpose asks for.  An application may add fields of its own.
    let fields (p: Policy<'r, 'c>) (purpose: Purpose) (s: State<'r, 'c>) : FormField list =
        let role (chosen: 'r) = { field "role" "Role" with Options = Policy.roles p |> List.map (Policy.title p); Value = Policy.title p chosen }
        let login = field "login" "Login"
        let password = secret "password" "Password"
        let noun = p.Noun.Substring(0, 1).ToUpperInvariant() + p.Noun.Substring(1)
        match purpose with
        | Purpose.SignIn -> [ login; password ]
        | Purpose.FoundSpace -> [ field "name" "Your name"; login; password; secret "repeat" "Password again" ]
        | Purpose.TrySample -> [ secret "password" "A password for the sample accounts" ]
        | Purpose.JoinSpace -> [ field "code" (noun + " code"); login; password ]
        | Purpose.NewAccount -> [ field "name" "Name"; login; role p.Newcomer; secret "password" "Temporary password" ]
        | Purpose.ResetAccount target ->
            let current = match account target s.Accounts with Some a -> a.Role | None -> p.Newcomer
            [ role current; secret "password" "Temporary password" ]
        | Purpose.ChangePassword -> [ secret "password" "New password"; secret "repeat" "New password again" ]

    /// A filled form: what it says is checked here; the keys are made and opened by whoever carries out the effect.  `value` gives the text of a field ("" if there is none);
    /// `link` is the application's record of the person of a new account.
    let submit (p: Policy<'r, 'c>) (purpose: Purpose) (value: string -> string) (s: State<'r, 'c>) : Result<State<'r, 'c>, string> =
        let text (key: string) = (value key).Trim()
        let password = value "password"
        let login = (text "login").ToLowerInvariant()
        let roleOf () = Policy.ofTitle p (text "role") |> Option.defaultValue p.Newcomer
        let empty = s.Kept.IsEmpty && s.Accounts.IsEmpty
        let ask (effect: Effect<'r, 'c>) = Ok(run effect s)
        let newPassword (repeated: bool) (go: unit -> Result<State<'r, 'c>, string>) =
            if password.Length < p.Shortest then Error("At least " + string p.Shortest + " characters.")
            elif repeated && value "repeat" <> password then Error "The two passwords differ."
            else go ()
        let newLogin (repeated: bool) (go: unit -> Result<State<'r, 'c>, string>) =
            if text "name" = "" then Error "A name is needed."
            elif not (Account.validLogin login) then Error "A login has 2 to 32 letters, digits, dots or dashes."
            else newPassword repeated go
        if not (allowed p purpose s) then Error "This is not yours to do."
        else
            match purpose with
            | Purpose.SignIn ->
                if login = "" || password = "" then Error "Login and password."
                else
                    match account login s.Accounts with
                    | Some a when a.Disabled -> Error "This account is disabled."
                    | cached ->
                        if cached.IsNone && not s.Synced then Error "Unknown login or wrong password."
                        else ask (Effect.Enter(s.Code, login, password, cached, s.Synced))
            | Purpose.FoundSpace | Purpose.TrySample when not empty -> Error("This device already belongs to a " + p.Noun + ".")
            | Purpose.FoundSpace -> newLogin true (fun () -> ask (Effect.Found(login, text "name", password)))
            | Purpose.TrySample -> newLogin false (fun () -> ask (Effect.Found(login, text "name", password)))
            | Purpose.JoinSpace ->
                if not empty then Error("Joining a " + p.Noun + " needs a device without records of its own.")
                elif (text "code").Length < 16 then Error("That " + p.Noun + " code is too short: copy it from a device of the " + p.Noun + ".")
                elif login = "" || password = "" then Error "Login and password."
                else ask (Effect.Join(text "code", login, password, s.Actor))
            | Purpose.NewAccount ->
                newLogin false (fun () ->
                    if (account login s.Accounts).IsSome then Error "That login is taken."
                    else
                        let a =
                            { Login = login; Name = text "name"; Role = roleOf (); Link = text "link"; Disabled = false; Temporary = true; Version = 1; Verifier = ""
                              Keyring = "" }
                        ask (Effect.Hire(s.Code, a, password)))
            | Purpose.ResetAccount target ->
                newPassword false (fun () ->
                    match account target s.Accounts, s.Me with
                    | Some a, Some me ->
                        let role = roleOf ()
                        if a.Login = me.Login then Error "Change your own password instead."
                        elif p.Manages a.Role && not (p.Manages role) && activeManagers p s < 2 then Error(keepsOne p)
                        else ask (Effect.Hire(s.Code, { a with Role = role; Temporary = true; Disabled = false; Version = a.Version + 1 }, password))
                    | _ -> Error "No such account.")
            | Purpose.ChangePassword ->
                newPassword true (fun () ->
                    match s.Me with
                    | Some me -> ask (Effect.Rekey(s.Code, { me with Temporary = false; Version = me.Version + 1 }, password, s.Synced))
                    | None -> Error "Sign in first.")

    // ---- what a device keeps ---------------------------------------------------------------------------------------------------------------

    /// What a device keeps between visits, as fields of the application's own document; nothing in it is readable without a password.
    let save (p: Policy<'r, 'c>) (s: State<'r, 'c>) : (string * Json) list =
        let cursor (reading: string, at: int) = JObj [ "reading", JStr reading; "at", JNum(float at) ]
        let kept (k: Kept<'c>) = JObj [ "entry", Wire.entry p k.Entry; "pending", JBool k.Pending ]
        [ "actor", JNum(float s.Actor); "code", JStr s.Code; "synced", JBool s.Synced; "cursors", JArr(s.Cursors |> Map.toList |> List.map cursor)
          "accounts", JArr(List.map (Account.json p) s.Accounts); "changed", JArr(List.map JStr s.Changed); "entries", JArr(s.Kept |> List.rev |> List.map kept) ]

    /// A device as it was saved: nobody is signed in.
    let restore (p: Policy<'r, 'c>) (saved: Json) : State<'r, 'c> =
        let cursor (j: Json) = Json.field "reading" j |> Json.asString |> Option.map (fun r -> r, Json.intOr "at" 0 j)
        let kept (j: Json) = Json.field "entry" j |> Option.bind (Wire.entryOf p) |> Option.map (fun e -> { Entry = e; Pending = Json.boolOr "pending" false j })
        { create (Json.intOr "actor" 0 saved) with
            Code = Json.stringOr "code" "" saved; Synced = Json.boolOr "synced" false saved; Cursors = Wire.listOf "cursors" cursor saved |> Map.ofList
            Accounts = Wire.listOf "accounts" (Account.ofJson p) saved; Changed = Wire.listOf "changed" (Some >> Json.asString) saved; Kept = Wire.listOf "entries" kept saved |> List.rev }
