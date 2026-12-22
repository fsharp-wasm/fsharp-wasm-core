/// FSharp.Wasm.Core — what the front end keeps in its file `Seq2` and names by the module (`List_except`): `except` of lists.  The file a call's import names is the
/// file that defines the function, so these are here and not with the rest of `List.fs` and `Array.fs`.  The equality is F#'s `=`, the structural one.
module Seq2Extras

/// `List.except` (the front end calls it `List_except`): the distinct elements of `xs` that `excluded` does not have, in the order they first occur.
let List_except (excluded: 'a list) (xs: 'a list) : 'a list =
    let rec go (seen: 'a list) (acc: 'a list) (rest: 'a list) : 'a list =
        match rest with
        | [] -> List.rev acc
        | x :: tail -> if List.contains x seen then go seen acc tail else go (x :: seen) (x :: acc) tail
    go excluded [] xs
