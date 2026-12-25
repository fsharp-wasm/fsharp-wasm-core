namespace FSharp.Wasm.Accounts

open System.Collections.Generic
open FSharp.Wasm.Data

/// Keys and passwords (`Browser.Vault` in a browser); every answer comes by a callback, the last one for a failure.
type Crypto =
    { /// random bytes in base64
      Random: int -> string
      /// 32 random bytes as a key
      Adopt: string -> (int -> unit) -> (string -> unit) -> unit
      Seal: int -> string -> (string -> unit) -> (string -> unit) -> unit
      Unseal: int -> string -> (string -> unit) -> (string -> unit) -> unit
      Lock: int -> unit
      /// password, text
      SealUnder: string -> string -> (string -> unit) -> (string -> unit) -> unit
      /// password, sealed
      OpenUnder: string -> string -> (string -> unit) -> (string -> unit) -> unit
      /// password, salt: what proves the password without telling it
      Derive: string -> string -> (string -> unit) -> (string -> unit) -> unit }

type Ports =
    { Crypto: Crypto
      /// headers and body to `Wire.Path`; answered with the status (0: not reached) and the text
      Post: (string * string) list -> string -> (int -> string -> unit) -> unit }

/// Carries out the effects of a `Session`.  The keys of a visit and the proof of the password live here and nowhere in a model.
type Driver<'r, 'c when 'r: equality and 'c: equality>(p: Policy<'r, 'c>, ports: Ports, dispatch: Reply<'r, 'c> -> unit) =
    let crypto = ports.Crypto
    let keys = Dictionary<'c, int>()
    let secrets = Dictionary<'c, string>()
    let mutable proof = ""
    // a visit ends with Forget: what was asked before it is not told after it
    let mutable visit = 0

    let tell (asked: int) (reply: Reply<'r, 'c>) = if asked = visit then dispatch reply
    let fail (why: string) = dispatch (Reply.Failed why)

    /// One after the other; the results in order.
    let each (work: 'a -> ('b -> unit) -> unit) (items: 'a list) (finished: 'b list -> unit) =
        let rec go (done': 'b list) (rest: 'a list) =
            match rest with
            | [] -> finished (List.rev done')
            | x :: others -> work x (fun y -> go (y :: done') others)
        go [] items

    let keyring (compartments: 'c list) : string =
        JObj [ for c in compartments do if secrets.ContainsKey c then yield Policy.compartment p c, JStr secrets.[c] ] |> Json.stringify

    let ofKeyring (text: string) : ('c * string) list =
        match Json.parse text with
        | Ok j -> [ for c in Policy.compartments p do match Json.field (Policy.compartment p c) j |> Json.asString with Some s -> yield c, s | None -> () ]
        | Error _ -> []

    let hold (ring: ('c * string) list) (held: unit -> unit) =
        each (fun (c, secret) next -> crypto.Adopt secret (fun key -> keys.[c] <- key; secrets.[c] <- secret; next ()) fail) ring (fun _ -> held ())

    let forget () =
        for key in keys.Values do crypto.Lock key
        keys.Clear()
        secrets.Clear()
        proof <- ""
        visit <- visit + 1

    let proofOf (code: string) (login: string) (password: string) (derived: string -> unit) = crypto.Derive password (Account.salt p code login) derived fail

    let post (code: string) (login: string) (proof: string) (push: Push<'r, 'c>) (answered: int -> string -> unit) =
        ports.Post [ Wire.CodeHeader, code; Wire.UserHeader, login; Wire.ProofHeader, proof ] (Wire.pushText p push) answered

    let why (status: int) (text: string) : string =
        match status, Json.parse text with
        | 0, _ -> "The server cannot be reached."
        | 401, _ -> "Unknown login or wrong password."
        | _, Ok j -> Json.stringOr "error" ("The server answered " + string status + ".") j
        | _ -> "The server answered " + string status + "."

    /// Open the keys of an account with its password.
    let unlock (account: Account<'r>) (password: string) (proven: string) (opened: unit -> unit) (wrong: unit -> unit) =
        crypto.OpenUnder password account.Keyring (fun ring -> hold (ofKeyring ring) (fun () -> proof <- proven; opened ())) (fun _ -> wrong ())

    /// Ask the server who this is, and open the keys it keeps for them.
    let fetch (code: string) (login: string) (password: string) (join: int option) (known: Account<'r> -> Answer<'r, 'c> -> unit) =
        proofOf code login password (fun proven ->
            post code login proven { Since = 0; Entries = []; Join = join; Accounts = [] } (fun status text ->
                match status, (if status = 200 then Wire.readAnswer p text else None) with
                | 200, Some answer ->
                    match answer.Accounts |> List.tryFind (fun a -> a.Login = login) with
                    | Some account -> unlock account password proven (fun () -> known account answer) (fun () -> fail "The keys of this account do not open.")
                    | None -> fail "The server does not know this account."
                | _ -> fail (why status text)))

    /// An account with its verifier and the keys of its role, sealed under the password.
    let equip (code: string) (account: Account<'r>) (password: string) (made: Account<'r> -> string -> unit) =
        proofOf code account.Login password (fun proven ->
            crypto.SealUnder password (keyring (Policy.reads p account.Role)) (fun ring -> made { account with Verifier = Account.verifier proven; Keyring = ring } proven) fail)

    member _.Run(effect: Effect<'r, 'c>) : unit =
        let asked = visit
        match effect with
        | Effect.Found(login, name, password) ->
            forget ()
            // letters, digits and dashes
            let code = (crypto.Random 24).Replace('+', '-').Replace('/', '-').Replace("=", "")
            let founder =
                { Login = login; Name = name; Role = Policy.founder p; Link = ""; Disabled = false; Temporary = false; Version = 1; Verifier = ""; Keyring = "" }
            hold [ for c in Policy.compartments p -> c, crypto.Random 32 ] (fun () ->
                equip code founder password (fun account proven ->
                    proof <- proven
                    dispatch (Reply.Entered(code, account))))
        | Effect.Enter(code, login, password, kept, synced) ->
            forget ()
            let remote () =
                if synced then fetch code login password None (fun account _ -> dispatch (Reply.Entered(code, account)))
                else fail "Unknown login or wrong password."
            match kept with
            | Some account when account.Keyring <> "" ->
                proofOf code login password (fun proven -> unlock account password proven (fun () -> dispatch (Reply.Entered(code, account))) remote)
            | _ -> remote ()
        | Effect.Join(code, login, password, actor) ->
            forget ()
            fetch code login password (Some actor) (fun account answer -> dispatch (Reply.Joined(code, account, answer)))
        | Effect.Hire(code, account, password) -> equip code account password (fun made _ -> tell asked (Reply.AccountMade made))
        | Effect.Rekey(code, account, password, synced) ->
            equip code account password (fun made proven ->
                let adopt () =
                    proof <- proven
                    tell asked (Reply.Rekeyed made)
                if not synced then adopt ()
                // the server is told with the old proof; only its yes makes the new one count
                else
                    post code made.Login proof { Since = 0; Entries = []; Join = None; Accounts = [ made ] } (fun status text ->
                        if status = 200 then adopt () else fail (why status text)))
        | Effect.Seal(compartment, plain) ->
            match keys.TryGetValue compartment with
            | true, key -> crypto.Seal key plain (fun blob -> tell asked (Reply.Sealed blob)) fail
            | _ -> fail ("No key for " + Policy.compartment p compartment + ".")
        | Effect.Unseal entries ->
            each
                (fun (e: Entry<'c>) next ->
                    match keys.TryGetValue e.Compartment with
                    | true, key -> crypto.Unseal key e.Blob (fun plain -> next (Some(e, plain))) (fun _ -> next None)
                    | _ -> next None)
                entries
                (fun opened -> tell asked (Reply.Opened(List.choose id opened)))
        | Effect.Exchange(code, login, push) ->
            post code login proof push (fun status text ->
                match status, (if status = 200 then Wire.readAnswer p text else None) with
                | 200, Some answer -> tell asked (Reply.Answered answer)
                | (401 | 403), _ -> tell asked (Reply.Refused(status, why status text))
                | 0, _ -> tell asked (Reply.SyncNote "Offline: changes wait on this device.")
                | _ -> tell asked (Reply.SyncNote(why status text)))
        | Effect.Forget -> forget ()
