/// What a document from elsewhere comes in as: its text as Markdown, and what people wrote beside it on the passages they meant.
namespace FSharp.Wasm.Documents

open FSharp.Wasm.Edit

/// What a person or a program wrote beside the text.
type Note = { Author: string; Body: string; Created: int64 }

/// What the mark on the passage asks for: a change (a comment, a highlight), its removal (struck out), or something added there (a caret).
[<RequireQualifiedAccess>]
type Wish =
    | Change
    | Remove
    | Add

/// A comment of the document: the passage it stands on (`From` before or at `To`), the replies to it, and whether it was marked as done.
type Remark =
    { Wish: Wish
      Note: Note
      Replies: Note list
      Done: bool
      From: Pos
      To: Pos }

type Document = { Lines: string[]; Remarks: Remark list }
