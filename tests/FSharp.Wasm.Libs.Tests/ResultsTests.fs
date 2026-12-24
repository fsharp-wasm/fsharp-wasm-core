/// The tests of `result { }` and `Results` of FSharp.Wasm.Data.  Under .NET and as WebAssembly GC.
module FSharp.Wasm.Libs.ResultsTests

open Wasmecto
open FSharp.Wasm.Data

let private positive (n: int) : Result<int, string> = if n > 0 then Ok n else Error("not positive: " + string n)

let private sum (limit: int option) (a: int) (b: int) : Result<int, string> =
    result {
        let! x = positive a
        let! y = positive b
        if limit.IsSome then
            do! Results.require (x + y <= limit.Value) "over the limit"
        return x + y
    }

let suites =
    [ testList "Data: results" [
        testCase "the steps run in order and the first refusal is the answer" <| fun () ->
            Expect.equal (sum None 2 3, sum None -1 0, sum None 2 0) (Ok 5, Error "not positive: -1", Error "not positive: 0") "bind"
        testCase "a condition inside an if is a step like another" <| fun () ->
            Expect.equal (sum (Some 5) 2 3, sum (Some 4) 2 3) (Ok 5, Error "over the limit") "if"
        testCase "fold and traverse stop at the first refusal" <| fun () ->
            Expect.equal (Results.fold (fun acc n -> positive n |> Result.map ((+) acc)) 0 [ 1; 2; 3 ]) (Ok 6) "fold"
            Expect.equal (Results.traverse positive [ 1; 2 ]) (Ok [ 1; 2 ]) "traverse"
            Expect.equal (Results.traverse positive [ 1; -2; -3 ]) (Error "not positive: -2") "first"
            Expect.equal (Results.ofOption "none" (Some 1), Results.ofOption "none" (None: int option)) (Ok 1, Error "none") "option"
      ] ]
