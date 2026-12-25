namespace FSharp.Wasm.Accounts

open FSharp.Wasm.Data

type Account<'r> =
    { Login: string
      Name: string
      Role: 'r
      /// the application's record of this person (a member of staff, a contact), "" none
      Link: string
      Disabled: bool
      /// the password was given by somebody else: the person chooses their own before anything
      Temporary: bool
      /// counts the changes of the account: the higher one holds
      Version: int
      /// SHA-256 of the proof of the password; "" in what is handed to others
      Verifier: string
      /// the keys of the compartments, sealed under the password; "" in what is handed to others
      Keyring: string }

[<RequireQualifiedAccess>]
module Account =

    let validLogin (login: string) : bool =
        login.Length >= 2 && login.Length <= 32 && login |> Seq.forall (fun c -> (c >= 'a' && c <= 'z') || (c >= '0' && c <= '9') || c = '.' || c = '-' || c = '_')

    /// What the proof of a password is derived with: the same password elsewhere or under another login proves nothing here.
    let salt (p: Policy<'r, 'c>) (code: string) (login: string) : string = p.Scope + ":" + code + ":" + login

    /// What a server keeps of a proof (a proof is base64: one byte a character).
    let verifier (proof: string) : string =
        let digest = Sha256.hash [| for c in proof -> byte c |]
        let digit (n: int) = "0123456789abcdef".Substring(n, 1)
        digest |> Array.map (fun b -> digit (int b >>> 4) + digit (int b &&& 15)) |> String.concat ""

    /// The account as others see it.
    let shown (a: Account<'r>) : Account<'r> = { a with Verifier = ""; Keyring = "" }

    let json (p: Policy<'r, 'c>) (a: Account<'r>) : Json =
        JObj
            [ "login", JStr a.Login; "name", JStr a.Name; "role", JStr(Policy.key p a.Role); "link", JStr a.Link; "disabled", JBool a.Disabled; "temporary", JBool a.Temporary
              "version", JNum(float a.Version); "verifier", JStr a.Verifier; "keyring", JStr a.Keyring ]

    let ofJson (p: Policy<'r, 'c>) (j: Json) : Account<'r> option =
        match Json.field "login" j |> Json.asString, Json.field "role" j |> Json.asString |> Option.bind (Policy.ofKey p) with
        | Some login, Some role when validLogin login ->
            Some
                { Login = login; Name = Json.stringOr "name" login j; Role = role; Link = Json.stringOr "link" "" j; Disabled = Json.boolOr "disabled" false j
                  Temporary = Json.boolOr "temporary" false j; Version = Json.intOr "version" 0 j; Verifier = Json.stringOr "verifier" "" j; Keyring = Json.stringOr "keyring" "" j }
        | _ -> None
