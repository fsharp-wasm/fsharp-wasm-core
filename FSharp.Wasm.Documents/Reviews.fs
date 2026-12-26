/// A document from elsewhere as a review: its text as Markdown, its comments as comments on the same passages, with their replies and what was done.
module FSharp.Wasm.Documents.Reviews

open FSharp.Wasm.Edit
open FSharp.Wasm.Review

let ofDocument (actor: int) (name: string) (document: Document) : Review =
    let taken = Review(actor, name, Lines.toText document.Lines)
    // who wrote what is said when more than one person did
    let several = document.Remarks |> List.map (fun r -> r.Note.Author) |> List.distinct |> List.length > 1
    let signed (note: Note) = if note.Author = "" then note.Body else note.Author + ": " + note.Body
    for r in document.Remarks do
        let body = if several then signed r.Note else r.Note.Body
        let kind =
            match r.Wish with
            | Wish.Change -> Kind.Change
            | Wish.Remove -> Kind.Remove
            | Wish.Add -> Kind.Add
        let id = taken.Add(Some { From = r.From; To = r.To }, kind, body, You, r.Note.Created)
        for reply in r.Replies do taken.Reply(id, You, signed reply, reply.Created)
        if r.Done then taken.SetStatus(id, Done)
    taken
