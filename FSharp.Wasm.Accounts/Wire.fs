namespace FSharp.Wasm.Accounts

open FSharp.Wasm.Data

/// A sealed step: who made it and which kind of data it is can be read, what it says cannot.
type Entry<'c> =
    { Author: string
      Compartment: 'c
      Blob: string }

type Push<'r, 'c> =
    { /// how many entries the device has seen for this person
      Since: int
      /// steps of this person that wait
      Entries: Entry<'c> list
      /// a device that is new asks for an actor, this one if it is free
      Join: int option
      /// accounts that were made or changed on the device
      Accounts: Account<'r> list }

type Answer<'r, 'c> =
    { /// what to ask with next time
      Next: int
      /// the entries after `Since` that this person reads, without those that were pushed
      Entries: Entry<'c> list
      /// what was pushed has been dealt with; false while there is more to fetch first
      Accepted: bool
      /// pushed entries of a kind of data this person does not write: they are not kept
      Refused: int
      More: bool
      /// the actor of a device that joined
      Actor: int option
      /// the person's own account in full, the others as they are shown
      Accounts: Account<'r> list }

/// What a device and the server say to each other.  A request carries the code of the records, the login and the proof of a password in headers; both sides compile this.
[<RequireQualifiedAccess>]
module Wire =

    [<Literal>]
    let Path = "/api/sync"

    [<Literal>]
    let CodeHeader = "x-space"

    [<Literal>]
    let UserHeader = "x-user"

    [<Literal>]
    let ProofHeader = "x-proof"

    /// Devices one set of records can have: the actor of an edit is a number below this.
    [<Literal>]
    let Actors = 1024

    /// The longest entry, in characters; below the megabyte a host takes as a body.
    [<Literal>]
    let LongestEntry = 900000

    /// A request for a file instead of a push: "put <compartment> <id>" with the sealed file as the body, or "get <compartment> <id>".
    [<Literal>]
    let FileHeader = "x-file"

    /// The largest file, in bytes: sealed from its base64 it stays below `LongestEntry`.
    [<Literal>]
    let LargestFile = 500000

    let entry (p: Policy<'r, 'c>) (e: Entry<'c>) : Json =
        JObj [ "author", JStr e.Author; "compartment", JStr(Policy.compartment p e.Compartment); "blob", JStr e.Blob ]

    let entryOf (p: Policy<'r, 'c>) (j: Json) : Entry<'c> option =
        match Json.field "compartment" j |> Json.asString |> Option.bind (Policy.compartmentOfKey p), Json.field "blob" j |> Json.asString with
        | Some compartment, Some blob -> Some { Author = Json.stringOr "author" "" j; Compartment = compartment; Blob = blob }
        | _ -> None

    /// The items of a list that can be read; one of an unknown role or kind of data is passed over.
    let listOf (name: string) (read: Json -> 'a option) (j: Json) : 'a list = [ for x in Json.listOf name j do match read x with Some v -> yield v | None -> () ]

    let private numberOr (name: string) (j: Json) : int option = Json.field name j |> Json.asNumber |> Option.map int

    let private optional (name: string) (value: int option) : (string * Json) list =
        match value with
        | Some v -> [ name, JNum(float v) ]
        | None -> []

    let pushText (p: Policy<'r, 'c>) (push: Push<'r, 'c>) : string =
        JObj(
            [ "since", JNum(float push.Since); "entries", JArr(List.map (entry p) push.Entries); "accounts", JArr(List.map (Account.json p) push.Accounts) ]
            @ optional "join" push.Join)
        |> Json.stringify

    let readPush (p: Policy<'r, 'c>) (text: string) : Push<'r, 'c> option =
        match Json.parse text with
        | Ok j ->
            numberOr "since" j
            |> Option.map (fun since -> { Since = since; Entries = listOf "entries" (entryOf p) j; Join = numberOr "join" j; Accounts = listOf "accounts" (Account.ofJson p) j })
        | Error _ -> None

    let answerText (p: Policy<'r, 'c>) (a: Answer<'r, 'c>) : string =
        JObj(
            [ "next", JNum(float a.Next); "entries", JArr(List.map (entry p) a.Entries); "accepted", JBool a.Accepted; "refused", JNum(float a.Refused); "more", JBool a.More
              "accounts", JArr(List.map (Account.json p) a.Accounts) ]
            @ optional "actor" a.Actor)
        |> Json.stringify

    let readAnswer (p: Policy<'r, 'c>) (text: string) : Answer<'r, 'c> option =
        match Json.parse text with
        | Ok j ->
            numberOr "next" j
            |> Option.map (fun next ->
                { Next = next; Entries = listOf "entries" (entryOf p) j; Accepted = Json.boolOr "accepted" false j; Refused = Json.intOr "refused" 0 j
                  More = Json.boolOr "more" false j; Actor = numberOr "actor" j; Accounts = listOf "accounts" (Account.ofJson p) j })
        | Error _ -> None
