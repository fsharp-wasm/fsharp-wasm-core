namespace FSharp.Wasm.Store.Files

open System
open System.IO
open System.Text
open FSharp.Wasm.Store

/// A store in a directory: one file for each key, written whole (to a file of its own name first, then moved over the old one, so a crash leaves the old document or the new one and never half of
/// either).  The name of the file is the key with every character that a file name cannot hold, and the characters of a path, written as `%XX` of their UTF-8 bytes: a key is never a path, and
/// `../x` is a name like another.
module FileStore =

    let private extension = ".doc"

    /// The file name of a key.
    let fileName (key: string) : string =
        let sb = StringBuilder()
        for b in Encoding.UTF8.GetBytes key do
            let c = char b
            if (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9') || c = '-' || c = '_' || (c = '.' && sb.Length > 0) then sb.Append c |> ignore
            else sb.Append('%').Append((int b).ToString("X2")) |> ignore
        sb.Append(extension).ToString()

    /// The key of a file name, `None` for a file that is not one of ours.
    let keyOf (name: string) : string option =
        if not (name.EndsWith extension) then None
        else
            let stem = name.Substring(0, name.Length - extension.Length)
            let bytes = ResizeArray<byte>()
            let mutable i = 0
            let mutable ok = true
            while ok && i < stem.Length do
                if stem.[i] = '%' then
                    if i + 2 < stem.Length && Uri.IsHexDigit stem.[i + 1] && Uri.IsHexDigit stem.[i + 2] then
                        bytes.Add(Convert.ToByte(stem.Substring(i + 1, 2), 16))
                        i <- i + 3
                    else ok <- false
                else
                    bytes.Add(byte stem.[i])
                    i <- i + 1
            if ok then Some(Encoding.UTF8.GetString(bytes.ToArray())) else None

    let private guard (what: string) (f: unit -> 'a) : Result<'a, string> =
        try Ok(f ())
        with
        | :? IOException as e -> Error(what + ": " + e.Message)
        | :? UnauthorizedAccessException as e -> Error(what + ": " + e.Message)

    /// The store of the directory `root` (it is made when the first document is saved).
    let create (root: string) : Store =
        let path (key: string) = Path.Combine(root, fileName key)
        { Name = "files " + root
          Load =
            fun key k ->
                k (guard ("cannot read " + key) (fun () -> if File.Exists(path key) then Some(File.ReadAllText(path key, UTF8Encoding(false))) else None))
          Save =
            fun key text k ->
                k (guard ("cannot write " + key) (fun () ->
                    Directory.CreateDirectory root |> ignore
                    let target = path key
                    let temp = target + "." + Guid.NewGuid().ToString("N") + ".tmp"
                    File.WriteAllText(temp, text, UTF8Encoding(false))
                    File.Move(temp, target, true)))
          Remove = fun key k -> k (guard ("cannot remove " + key) (fun () -> if File.Exists(path key) then File.Delete(path key)))
          Keys =
            fun prefix k ->
                k (guard "cannot list the documents" (fun () ->
                    if not (Directory.Exists root) then []
                    else
                        Directory.GetFiles root
                        |> Array.choose (fun f -> keyOf (Path.GetFileName f))
                        |> Array.filter (fun key -> key.StartsWith prefix)
                        |> Array.sort
                        |> List.ofArray)) }
