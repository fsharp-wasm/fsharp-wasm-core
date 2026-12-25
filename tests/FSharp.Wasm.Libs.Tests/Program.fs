/// The .NET run of the suites: TAP on standard output, exit code = number of failures.  (The WasmGC run is WasmTests.fs.)
module FSharp.Wasm.Libs.Program

[<EntryPoint>]
let main _ =
    if Wasmecto.Runner.runAll (fun line -> printfn "%s" line) (FSharp.Wasm.Libs.DataTests.suites @ FSharp.Wasm.Libs.SheetTests.suites @ FSharp.Wasm.Libs.UiTests.suites @ FSharp.Wasm.Libs.EditTests.suites @ FSharp.Wasm.Libs.IconsTests.suites @ FSharp.Wasm.Libs.FrameTests.suites @ FSharp.Wasm.Libs.FormulaTests.suites @ FSharp.Wasm.Libs.GraphTests.suites @ FSharp.Wasm.Libs.LiveTests.suites @ FSharp.Wasm.Libs.DesignTests.suites @ FSharp.Wasm.Libs.ActorsTests.suites @ FSharp.Wasm.Libs.PersistTests.suites @ FSharp.Wasm.Libs.SimTests.suites @ FSharp.Wasm.Libs.ParseTests.suites @ FSharp.Wasm.Libs.StoreTests.suites @ FSharp.Wasm.Libs.FileStoreTests.suites @ FSharp.Wasm.Libs.MarkdownTests.suites @ FSharp.Wasm.Libs.LinesTests.suites @ FSharp.Wasm.Libs.ReviewTests.suites @ FSharp.Wasm.Libs.DocumentsTests.suites @ FSharp.Wasm.Libs.ReplicaTests.suites @ FSharp.Wasm.Libs.ResultsTests.suites @ FSharp.Wasm.Libs.PayrollTests.suites @ FSharp.Wasm.Libs.AccountsTests.suites) = 0 then 0 else 1
