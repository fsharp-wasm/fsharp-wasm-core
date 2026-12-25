namespace FSharp.Wasm.Accounts

/// What a role does with a kind of data.
[<RequireQualifiedAccess>]
type Right =
    | Hidden
    | Read
    | Write

/// What an application brings.  `'r` are its roles, `'c` the kinds of data that have a key of their own: who has not the key cannot read the data, and the server does not hand it to them.
type Policy<'r, 'c when 'r: equality and 'c: equality> =
    { /// names the application: what a password proves at one proves nothing at another
      Scope: string
      /// what one set of records and its people are called in messages: "school", "company"
      Noun: string
      /// each role, the key it is written as and its title
      Roles: ('r * string * string) list
      /// each kind of data and the key it is written as; the first is the one everybody reads
      Compartments: ('c * string) list
      Grant: 'r -> 'c -> Right
      /// who makes, changes and disables accounts
      Manages: 'r -> bool
      /// the role a new account is offered
      Newcomer: 'r
      /// the shortest password
      Shortest: int }

[<RequireQualifiedAccess>]
module Policy =

    let roles (p: Policy<'r, 'c>) : 'r list = p.Roles |> List.map (fun (r, _, _) -> r)

    let key (p: Policy<'r, 'c>) (role: 'r) : string = p.Roles |> List.pick (fun (r, k, _) -> if r = role then Some k else None)

    let title (p: Policy<'r, 'c>) (role: 'r) : string = p.Roles |> List.pick (fun (r, _, t) -> if r = role then Some t else None)

    let ofKey (p: Policy<'r, 'c>) (text: string) : 'r option = p.Roles |> List.tryPick (fun (r, k, _) -> if k = text then Some r else None)

    let ofTitle (p: Policy<'r, 'c>) (text: string) : 'r option = p.Roles |> List.tryPick (fun (r, _, t) -> if t = text then Some r else None)

    /// The role of whoever founds a set of records.
    let founder (p: Policy<'r, 'c>) : 'r = roles p |> List.find p.Manages

    let compartments (p: Policy<'r, 'c>) : 'c list = p.Compartments |> List.map fst

    let compartment (p: Policy<'r, 'c>) (c: 'c) : string = p.Compartments |> List.pick (fun (x, k) -> if x = c then Some k else None)

    let compartmentOfKey (p: Policy<'r, 'c>) (text: string) : 'c option = p.Compartments |> List.tryPick (fun (c, k) -> if k = text then Some c else None)

    /// The kinds of data a role holds the keys of.
    let reads (p: Policy<'r, 'c>) (role: 'r) : 'c list = compartments p |> List.filter (fun c -> p.Grant role c <> Right.Hidden)
