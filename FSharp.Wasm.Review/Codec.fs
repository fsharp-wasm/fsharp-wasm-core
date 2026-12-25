/// A review as a saved document: the envelope of the store, kind "review".
module FSharp.Wasm.Review.Codec

open FSharp.Wasm.Data
open FSharp.Wasm.Edit
open FSharp.Wasm.Store

[<Literal>]
let private KindName = "review"

[<Literal>]
let private Newest = 1

let private num (n: int) = JNum(float n)

let private reply (r: Reply) : Json =
    JObj [ "author", JStr(Author.name r.Author); "body", JStr r.Body; "created", JNum(float r.Created) ]

let private comment (c: Comment) : Json =
    let range =
        match c.Passage with
        | Some r -> JArr [ num r.From.Line; num r.From.Col; num r.To.Line; num r.To.Col ]
        | None -> JNull
    JObj
        [ "number", num c.Number
          "kind", JStr(Kind.name c.Kind)
          "status", JStr(Status.name c.Status)
          "author", JStr(Author.name c.Author)
          "body", JStr c.Body
          "created", JNum(float c.Created)
          "range", range
          "quote", JStr c.Quote
          "before", JStr c.Before
          "after", JStr c.After
          "replies", JArr(List.map reply c.Replies) ]

let json (s: Snapshot) : Json =
    JObj
        [ "name", JStr s.Name
          "text", JStr(Lines.toText s.Lines)
          "comments", JArr(List.map comment s.Comments) ]

let encode (s: Snapshot) : string = Envelope.wrap KindName Newest (json s)

let private readReply (j: Json) : Reply =
    { Author = Author.parse (Json.stringOr "author" "you" j)
      Body = Json.stringOr "body" "" j
      Created = int64 (Json.numberOr "created" 0.0 j) }

let private readComment (j: Json) : Comment =
    let range =
        match Json.listOf "range" j with
        | [ JNum a; JNum b; JNum c; JNum d ] -> Some { From = { Line = int a; Col = int b }; To = { Line = int c; Col = int d } }
        | _ -> None
    { Id = 0
      Number = Json.intOr "number" 0 j
      Kind = Kind.parse (Json.stringOr "kind" "change" j)
      Status = Status.parse (Json.stringOr "status" "open" j)
      Author = Author.parse (Json.stringOr "author" "you" j)
      Body = Json.stringOr "body" "" j
      Created = int64 (Json.numberOr "created" 0.0 j)
      Passage = range
      Quote = Json.stringOr "quote" "" j
      Before = Json.stringOr "before" "" j
      After = Json.stringOr "after" "" j
      Replies = Json.listOf "replies" j |> List.map readReply }

let decode (text: string) : Result<Snapshot, string> =
    Envelope.unwrap KindName Newest text
    |> Result.map (fun (_, body) ->
        { Name = Json.stringOr "name" "" body
          Lines = Lines.ofText (Json.stringOr "text" "" body)
          Comments = Json.listOf "comments" body |> List.map readComment })
