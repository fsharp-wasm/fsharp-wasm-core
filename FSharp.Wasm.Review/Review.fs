namespace FSharp.Wasm.Review

open System.Collections.Generic
open FSharp.Wasm.Edit
open FSharp.Wasm.Graph
open FSharp.Wasm.Persist

/// A review being worked on, kept in a `Doc` of the data layer: the lines are nodes (so that two who edit different lines do not undo each other), a comment is a node that refers to the nodes of
/// the lines its passage starts and ends on (so that it moves with them), and every change is a patch: undone, sent and applied elsewhere like any other.
///
/// The ids and stamps of a loaded review are those of actor 0 and are the same wherever the same snapshot is loaded; the steps of this `actor` (1 or more) come on top.
type Review(actor: int, start: Snapshot) =
    let doc = Doc(actor)

    // the first node of the load
    let root = 1024

    do
        let ops = ResizeArray<Op>()
        let mutable made = 0
        let mutable time = 0L
        let stamp () =
            time <- time + 1L
            Stamp.make time 0
        let node (kind: string) =
            made <- made + 1
            let id = made * 1024
            ops.Add(Create(id, kind))
            id
        let set (id: int) (field: string) (value: Atom) = ops.Add(Set(id, field, value, stamp ()))
        /// appends to a list of a node: the answer is what appends the next item
        let list (id: int) (field: string) =
            let mutable last = Stamp.none
            fun (child: int) ->
                let item = stamp ()
                ops.Add(Insert(id, field, last, item, Ref child))
                last <- item
        node "review" |> ignore
        set root "name" (Text start.Name)
        let line = list root "lines"
        let lineIds =
            (if start.Lines.Length = 0 then [| "" |] else start.Lines)
            |> Array.map (fun text ->
                let id = node "line"
                set id "text" (Text text)
                line id
                id)
        let comment = list root "comments"
        for c in start.Comments do
            let id = node "comment"
            set id "number" (Num(float c.Number))
            set id "kind" (Text(Kind.name c.Kind))
            set id "status" (Text(Status.name c.Status))
            set id "author" (Text(Author.name c.Author))
            set id "body" (Text c.Body)
            set id "created" (Num(float c.Created))
            set id "quote" (Text c.Quote)
            set id "before" (Text c.Before)
            set id "after" (Text c.After)
            match c.Passage with
            | Some r ->
                let r = Anchor.normal (if start.Lines.Length = 0 then [| "" |] else start.Lines) r
                set id "from" (Ref lineIds.[r.From.Line])
                set id "fromCol" (Num(float r.From.Col))
                set id "to" (Ref lineIds.[r.To.Line])
                set id "toCol" (Num(float r.To.Col))
            | None -> ()
            let reply = list id "replies"
            for p in c.Replies do
                let r = node "reply"
                set r "author" (Text(Author.name p.Author))
                set r "body" (Text p.Body)
                set r "created" (Num(float p.Created))
                reply r
            comment id
        doc.Apply { Actor = 0; Label = "load"; Ops = List.ofSeq ops } |> ignore

    let timeline = Timeline(doc)
    // as many steps of undo as `Edit.History` keeps by default; the tape of the document keeps every one
    do timeline.Limit <- 200
    let mutable version = 0
    // derived from the document, made again when it is asked for after a change
    let mutable text : (int[] * string[]) option = None
    let mutable comments : Comment list option = None

    let changed () =
        version <- version + 1
        text <- None
        comments <- None

    let str (id: int) (field: string) : string = Atom.toText (doc.Get(id, field))
    let num (id: int) (field: string) : float = match doc.Get(id, field) with Num n -> n | _ -> 0.0
    let refs (id: int) (field: string) : int[] = doc.Items(id, field) |> Array.map (function Ref i -> i | _ -> 0)

    let lines () : int[] * string[] =
        match text with
        | Some t -> t
        | None ->
            let ids = refs root "lines"
            let t = ids, ids |> Array.map (fun id -> str id "text")
            text <- Some t
            t

    let read (index: Dictionary<int, int>) (id: int) : Comment =
        let place (field: string) : Pos option =
            match doc.Get(id, field) with
            | Ref line ->
                match index.TryGetValue line with
                | true, i -> Some { Line = i; Col = int (num id (field + "Col")) }
                // the line went without the comment knowing (an edit made elsewhere): the passage is to be found again
                | _ -> Some Pos.zero
            | _ -> None
        let range =
            match place "from", place "to" with
            | Some a, Some b -> Some(Anchor.normal (snd (lines ())) { From = a; To = b })
            | _ -> None
        { Id = id
          Number = int (num id "number")
          Kind = Kind.parse (str id "kind")
          Status = Status.parse (str id "status")
          Author = Author.parse (str id "author")
          Body = str id "body"
          Created = int64 (num id "created")
          Passage = range
          Quote = str id "quote"
          Before = str id "before"
          After = str id "after"
          Replies =
            [ for r in refs id "replies" ->
                { Author = Author.parse (str r "author"); Body = str r "body"; Created = int64 (num r "created") } ] }

    /// The comments in the order of the text, those on the whole text first.
    let all () : Comment list =
        match comments with
        | Some c -> c
        | None ->
            let ids, _ = lines ()
            let index = Dictionary<int, int>()
            for i in 0 .. ids.Length - 1 do index.[ids.[i]] <- i
            let key (c: Comment) =
                match c.Passage with
                | Some r -> r.From.Line, r.From.Col, c.Number
                | None -> -1, 0, c.Number
            let c = [ for id in refs root "comments" -> read index id ] |> List.sortBy key
            comments <- Some c
            c

    let find (id: int) : Comment option = all () |> List.tryFind (fun c -> c.Id = id)

    let anchor (tx: Tx) (id: int) (ids: int[]) (r: Passage) =
        let set (field: string) (value: Atom) =
            if not (Atom.same (doc.Get(id, field)) value) then tx.Set(id, field, value)
        set "from" (Ref ids.[r.From.Line])
        set "fromCol" (Num(float r.From.Col))
        set "to" (Ref ids.[r.To.Line])
        set "toCol" (Num(float r.To.Col))

    /// A splice as edits of the line nodes, and the passages moved with it.  A line that goes on after the splice keeps its node, at whichever end of the new text it is.
    let splice (tx: Tx) (s: Splice) =
        let ids, before = lines ()
        let a, b = Lines.clamp before s.From, Lines.clamp before s.To
        let from, upTo = Pos.lower a b, Pos.higher a b
        let s = { From = from; To = upTo; Text = Lines.toText (Lines.ofText s.Text) }
        let found = all ()
        let marked = [ for c in found do
                            match c.Passage with
                            | Some r -> yield c.Id, r
                            | None -> () ]
        let after, _ = Lines.apply s before
        let removed = upTo.Line - from.Line + 1
        let added = after.Length - before.Length + removed
        let create (at: int) (value: string) =
            let id = tx.Create "line"
            tx.Set(id, "text", Text value)
            tx.Insert(root, "lines", at, Ref id)
        let write (id: int) (value: string) =
            if str id "text" <> value then tx.Set(id, "text", Text value)
        if removed = 1 && added > 1 && from.Col = 0 && upTo.Col < before.[from.Line].Length then
            // lines put in front of a line: it stays what it is, below them
            for i in 0 .. added - 2 do create (from.Line + i) after.[from.Line + i]
            write ids.[from.Line] after.[from.Line + added - 1]
        else
            let keepLast = removed > 1 && added > 1
            write ids.[from.Line] after.[from.Line]
            for _ in 1 .. removed - (if keepLast then 2 else 1) do tx.Remove(root, "lines", from.Line + 1)
            for i in 1 .. added - (if keepLast then 2 else 1) do create (from.Line + i) after.[from.Line + i]
            if keepLast then write ids.[upTo.Line] after.[from.Line + added - 1]
        text <- None
        let ids = fst (lines ())
        // the place `at` characters into the text that was put in
        let inserted (at: int) : Pos =
            let head = Lines.ofText (s.Text.Substring(0, at))
            if head.Length = 1 then { from with Col = from.Col + head.[0].Length }
            else { Line = from.Line + head.Length - 1; Col = head.[head.Length - 1].Length }
        // a comment whose passage was gone and comes back with what is put in (a paragraph cut and pasted elsewhere) is on it again
        let back =
            [ for c in found do
                  if s.Text <> "" && c.Quote <> "" && Anchor.state before c = Lost then
                      let at = s.Text.IndexOf c.Quote
                      if at >= 0 then yield c.Id, { From = inserted at; To = inserted (at + c.Quote.Length) } ]
        for id, r in marked do
            let moved =
                if r.From = r.To then
                    let p = Splice.move false s r.From
                    { From = p; To = p }
                else
                    let p, q = Splice.move true s r.From, Splice.move false s r.To
                    { From = p; To = Pos.higher p q }
            anchor tx id ids moved
        for id, p in back do anchor tx id ids p
        comments <- None

    let step (label: string) (build: Tx -> unit) =
        timeline.Do(label, build) |> ignore
        changed ()

    let newReply (tx: Tx) (comment: int) (author: Author) (body: string) (now: int64) =
        let r = tx.Create "reply"
        tx.Set(r, "author", Text(Author.name author))
        tx.Set(r, "body", Text body)
        tx.Set(r, "created", Num(float now))
        tx.Insert(comment, "replies", (doc.Items(comment, "replies")).Length, Ref r)

    /// Comments whose passage is gone are put where their quote stands, when it stands somewhere.
    let relocate (tx: Tx) =
        let ids, current = lines ()
        for c in all () do
            if Anchor.state current c = Lost then
                match Anchor.find current c with
                | Some r -> anchor tx c.Id ids r
                | None -> ()

    new(actor: int, name: string, source: string) = Review(actor, { Name = name; Lines = Lines.ofText source; Comments = [] })

    member _.Doc : Doc = doc
    /// Changes with every change of the review: what a view or an autosave compares.
    member _.Version : int = version
    member _.Name : string = str root "name"
    member _.Lines : string[] = snd (lines ())
    member _.Comments : Comment list = all ()
    member _.TryComment(id: int) : Comment option = find id
    member this.Snapshot : Snapshot = { Name = this.Name; Lines = this.Lines; Comments = this.Comments }

    member _.CanUndo : bool = timeline.CanUndo
    member _.CanRedo : bool = timeline.CanRedo
    member _.Undo() : bool =
        let did = (timeline.Undo()).IsSome
        if did then changed ()
        did
    member _.Redo() : bool =
        let did = (timeline.Redo()).IsSome
        if did then changed ()
        did

    /// A splice typed by hand: with those right before it, one step to undo.
    member _.Type(s: Splice) : unit =
        timeline.Extend("typing", fun tx -> splice tx s) |> ignore
        changed ()

    /// The caret was put elsewhere: what is typed next is a step of its own.
    member _.Seal() : unit = timeline.Seal()

    /// Splices as one step, each applying to the text as the ones before it left it.
    member _.Splice(label: string, splices: Splice list) : unit =
        step label (fun tx -> for s in splices do splice tx s)

    /// A change from outside (a model of language, a file): the splices, what it says to the comments and which of them it has done, one step to undo.
    member _.Revise(splices: Splice list, replies: (int * string) list, resolved: int list, author: Author, now: int64) : unit =
        step "revision" (fun tx ->
            for s in splices do splice tx s
            relocate tx
            for id, body in replies do newReply tx id author body now
            for id in resolved do tx.Set(id, "status", Text(Status.name Done)))

    member _.Rename(name: string) : unit = step "rename" (fun tx -> tx.Set(root, "name", Text name))

    /// A new comment on a passage (`None`: on the whole text); its id.
    member _.Add(range: Passage option, kind: Kind, body: string, author: Author, now: int64) : int =
        let ids, current = lines ()
        let number = 1 + (all () |> List.fold (fun n c -> max n c.Number) 0)
        let count = (doc.Items(root, "comments")).Length
        let mutable id = 0
        step "comment" (fun tx ->
            id <- tx.Create "comment"
            tx.Set(id, "number", Num(float number))
            tx.Set(id, "kind", Text(Kind.name kind))
            tx.Set(id, "status", Text(Status.name Open))
            tx.Set(id, "author", Text(Author.name author))
            tx.Set(id, "body", Text body)
            tx.Set(id, "created", Num(float now))
            match range with
            | Some r ->
                let r = Anchor.normal current r
                let quote, before, after = Anchor.capture current r
                tx.Set(id, "quote", Text quote)
                tx.Set(id, "before", Text before)
                tx.Set(id, "after", Text after)
                anchor tx id ids r
            | None -> ()
            tx.Insert(root, "comments", count, Ref id))
        id

    member _.SetBody(id: int, body: string) : unit = step "edit comment" (fun tx -> tx.Set(id, "body", Text body))
    member _.SetKind(id: int, kind: Kind) : unit = step "comment kind" (fun tx -> tx.Set(id, "kind", Text(Kind.name kind)))
    member _.SetStatus(id: int, status: Status) : unit = step "comment status" (fun tx -> tx.Set(id, "status", Text(Status.name status)))
    member _.Reply(id: int, author: Author, body: string, now: int64) : unit = step "reply" (fun tx -> newReply tx id author body now)

    member _.Delete(id: int) : unit =
        let at = refs root "comments" |> Array.tryFindIndex (fun i -> i = id)
        match at with
        | Some i ->
            step "delete comment" (fun tx ->
                tx.Remove(root, "comments", i)
                tx.Delete id)
        | None -> ()

    /// Put a comment on another passage.
    member _.Move(id: int, range: Passage) : unit =
        let ids, current = lines ()
        let r = Anchor.normal current range
        let quote, before, after = Anchor.capture current r
        step "move comment" (fun tx ->
            tx.Set(id, "quote", Text quote)
            tx.Set(id, "before", Text before)
            tx.Set(id, "after", Text after)
            anchor tx id ids r)

    /// How many steps the review has taken, its own and those from elsewhere: where `Since` reads from.
    member _.Steps : int = Journal.count timeline.Journal

    /// The patches of this actor's own steps from step `first` on (typing, undo and redo among them): what another place takes with `Receive` to follow.
    member _.Since(first: int) : Patch list =
        [ for e in Journal.since first timeline.Journal do
            if not e.Remote then yield e.Patch ]

    /// A patch made elsewhere (another tab, another person).
    member _.Receive(patch: Patch) : unit =
        timeline.Receive patch |> ignore
        changed ()
