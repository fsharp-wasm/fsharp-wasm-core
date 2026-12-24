namespace FSharp.Wasm.Store

open System.Collections.Generic

/// Where documents are kept: text under a key.  Every operation answers by calling back, once: a browser store (IndexedDB) and a server answer later, and a store that answers at once (memory, a
/// file) calls back before the operation returns, so a program that is written for the first works with both.  A failure is text a person can read, never an exception.  A store is a record of
/// functions, as the stores of every host are the same shape: `Name` says which one it is.
type Store =
    { Name: string
      /// the text under a key, or `None` when there is none
      Load: string -> (Result<string option, string> -> unit) -> unit
      Save: string -> string -> (Result<unit, string> -> unit) -> unit
      Remove: string -> (Result<unit, string> -> unit) -> unit
      /// the keys that begin with a prefix, in order
      Keys: string -> (Result<string list, string> -> unit) -> unit }

module Store =

    /// A store in memory: nothing outlives the process.  What a test and a first run use.
    let memory () : Store =
        let items = Dictionary<string, string>()
        { Name = "memory"
          Load = fun key k -> k (Ok(match items.TryGetValue key with | true, v -> Some v | _ -> None))
          Save = fun key text k -> items.[key] <- text; k (Ok())
          Remove = fun key k -> items.Remove key |> ignore; k (Ok())
          Keys = fun prefix k -> k (Ok(items.Keys |> Seq.filter (fun x -> x.StartsWith prefix) |> Seq.sort |> List.ofSeq)) }

    /// A store that keeps its documents under `prefix` in another one: two applications share a browser's storage or a directory without meeting.
    let prefixed (prefix: string) (inner: Store) : Store =
        { Name = inner.Name + "/" + prefix
          Load = fun key k -> inner.Load (prefix + key) k
          Save = fun key text k -> inner.Save (prefix + key) text k
          Remove = fun key k -> inner.Remove (prefix + key) k
          Keys = fun p k -> inner.Keys (prefix + p) (fun r -> k (r |> Result.map (List.map (fun x -> x.Substring prefix.Length)))) }

    /// A store whose every operation fails with `reason`: a host that has no storage (a private window, a quota used up) says so, and the application goes on without saving.
    let unavailable (reason: string) : Store =
        { Name = "unavailable"
          Load = fun _ k -> k (Error reason)
          Save = fun _ _ k -> k (Error reason)
          Remove = fun _ k -> k (Error reason)
          Keys = fun _ k -> k (Error reason) }
