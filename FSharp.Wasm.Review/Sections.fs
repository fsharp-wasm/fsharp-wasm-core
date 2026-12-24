/// The comments of a review as a tree: under the headings of the (Markdown) text their passages stand in.
namespace FSharp.Wasm.Review

open FSharp.Wasm.Markdown

/// A heading with comments on the passages under it, or with such headings below it.  The root is the text itself, with the comments on the whole of it and those before the first heading.
type Section = { Title: string; Line: int; Comments: Comment list; Sections: Section list }

module Sections =

    let headings (lines: string[]) : Outline.Heading list = Outline.headings (Parser.parseLines lines)

    /// The tree under `all`, the headings of the snapshot's text: who already has the text parsed does not parse it again.
    let tree (all: Outline.Heading list) (s: Snapshot) : Section =
        let home (c: Comment) =
            match c.Passage with
            | Some r -> all |> List.fold (fun at h -> if h.Line <= r.From.Line then h.Line else at) -1
            | None -> -1
        let under = s.Comments |> List.map (fun c -> home c, c)
        let at (line: int) = under |> List.choose (fun (l, c) -> if l = line then Some c else None)
        let rec build (hs: Outline.Heading list) : Section list =
            match hs with
            | [] -> []
            | h :: rest ->
                let below (x: Outline.Heading) = x.Level > h.Level
                let section = { Title = h.Title; Line = h.Line; Comments = at h.Line; Sections = build (List.takeWhile below rest) }
                let others = build (List.skipWhile below rest)
                if section.Comments.IsEmpty && section.Sections.IsEmpty then others else section :: others
        { Title = s.Name; Line = 0; Comments = at -1; Sections = build all }
