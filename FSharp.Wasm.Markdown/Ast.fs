/// Markdown (CommonMark and the GitHub tables, task lists and strikethrough an author of a plan uses) as data that knows where it came from: every block has its lines and every run of text its line
/// and column, so that a view can turn a place on the screen back into a place in the source (a comment on the preview is a comment on the text).
namespace FSharp.Wasm.Markdown

/// How a run of text is set.  `Link` is the address it leads to, "" when it is none.  `Image` is the address of a picture, "" when the run is none; its text is the description, in one run.
type Style =
    { Bold: bool
      Italic: bool
      Code: bool
      Strike: bool
      Link: string
      Image: string }

/// Text of one style that stands in one piece in the source: it starts at `Col` of line `Line` (both from 0).  A text of "\n" is a hard line break.
type Run = { Text: string; Style: Style; Line: int; Col: int }

type Align =
    | Start
    | Middle
    | End

type Block =
    | Heading of level: int * text: Run list
    | Paragraph of text: Run list
    /// `firstLine` is the source line of the first line of code.
    | Code of language: string * lines: string list * firstLine: int
    | Quote of Node list
    | List of start: int option * items: Item list
    | Table of align: Align list * header: Run list list * rows: Run list list list
    | Rule
    /// the `---` block at the top of a file, as it is
    | FrontMatter of lines: string list
    /// Blocks set apart by `::: info` and `:::` (the fenced divs of Pandoc): columns, a box.
    | Div of info: string * Node list

/// A block and the source lines (from 0, both inclusive) it was made from.
and Node = { Block: Block; First: int; Last: int }

/// An item of a list; `Task` is the state of a task box (`- [ ]`, `- [x]`).
and Item = { Task: bool option; Line: int; Children: Node list }

module Style =
    let plain : Style = { Bold = false; Italic = false; Code = false; Strike = false; Link = ""; Image = "" }
