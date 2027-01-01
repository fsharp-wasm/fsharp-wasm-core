/// A diagram: its kids are the boxes (any block, named by `name`) and the links between them (`edge`, `from` and `to` as `#name`, its text what stands on it).
module FSharp.Wasm.Info.DiagramElement

/// A link between two boxes that are there: its place among the kids, and the boxes by their places in `nodes`.
type Link = { At: int; From: int; To: int; Edge: Element }

/// The kids that are boxes, each with its place among the kids.
let nodes (diagram: Element) : (int * Element) list =
    diagram.Kids |> List.indexed |> List.filter (fun (_, kid) -> kid.Kind <> Kind.Edge)

let private named (nodes: (int * Element) list) : Map<string, int> =
    nodes
    |> List.indexed
    |> List.fold (fun found (place, (_, node)) ->
        match Element.str "name" node with
        | name when name <> "" && not (Map.containsKey ("#" + name) found) -> Map.add ("#" + name) place found
        | _ -> found) Map.empty

/// The links whose two ends are boxes of this diagram.
let links (diagram: Element) : Link list =
    let places = named (nodes diagram)
    diagram.Kids
    |> List.indexed
    |> List.choose (fun (at, edge) ->
        if edge.Kind <> Kind.Edge then None
        else
            match Map.tryFind (Element.str "from" edge) places, Map.tryFind (Element.str "to" edge) places with
            | Some a, Some b -> Some { At = at; From = a; To = b; Edge = edge }
            | _ -> None)

/// The diagram for a writer that does not arrange one: the boxes, then a line for each link, its ends said by their first words.
let flat (diagram: Element) : Element list =
    let found = nodes diagram
    let places = named found
    let words =
        found
        |> List.map (fun (_, node) ->
            let first = match node.Kids with kid :: _ -> Element.plainText kid | [] -> Element.plainText node
            match first.Split('\n').[0].Trim() with
            | "" -> Element.str "name" node
            | line -> line)
        |> Array.ofList
    let said (reference: string) =
        match Map.tryFind reference places with
        | Some place -> words.[place]
        | None -> reference.TrimStart('#')
    [ yield! List.map snd found
      for edge in diagram.Kids do
          if edge.Kind = Kind.Edge then
              let label = Element.plainText edge
              yield Element.node Kind.Paragraph [] [ Element.text (said (Element.str "from" edge) + " → " + said (Element.str "to" edge) + (if label = "" then "" else ": " + label)) ] ]
