namespace FSharp.Wasm.Store

open FSharp.Wasm.Data

/// A saved document says what it is and which version of its layout it has: `{ "kind": …, "version": …, "body": … }`.  A reader that finds another kind, or a version that is newer than it knows,
/// refuses it with a reason (it never guesses), and an older one is migrated by the application, which is told the version.
module Envelope =

    let wrap (kind: string) (version: int) (body: Json) : string =
        Json.stringify (JObj [ "kind", JStr kind; "version", JNum(float version); "body", body ])

    /// The body and its version, when the text is a document of `kind` that is not newer than `newest`.
    let unwrap (kind: string) (newest: int) (text: string) : Result<int * Json, string> =
        match Json.parse text with
        | Error e -> Error("the saved document is not JSON: " + e)
        | Ok doc ->
            match Json.field "kind" doc |> Json.asString, Json.field "version" doc |> Json.asNumber, Json.field "body" doc with
            | Some k, Some v, Some body ->
                if k <> kind then Error("the saved document is a " + k + ", not a " + kind)
                elif int v > newest then Error("the saved document has version " + string (int v) + ", this program reads up to " + string newest)
                elif int v < 1 then Error "the saved document has no version"
                else Ok(int v, body)
            | _ -> Error "the saved document has no kind, version or body"
