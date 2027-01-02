/// The WasmGC run of the suites.  A compiled module exports the functions of its last file, so this file exports `wasmecto_run`;
/// the module's initialiser has registered the suites by the time the host calls it.
module FSharp.Wasm.Libs.WasmTestsMain

open Wasmecto.Runner

do register (FSharp.Wasm.Libs.DataTests.suites @ FSharp.Wasm.Libs.FormatTests.suites @ FSharp.Wasm.Libs.SheetTests.suites @ FSharp.Wasm.Libs.UiTests.suites @ FSharp.Wasm.Libs.EditTests.suites @ FSharp.Wasm.Libs.IconsTests.suites @ FSharp.Wasm.Libs.FrameTests.suites @ FSharp.Wasm.Libs.FormulaTests.suites @ FSharp.Wasm.Libs.GraphTests.suites @ FSharp.Wasm.Libs.LiveTests.suites @ FSharp.Wasm.Libs.DesignTests.suites @ FSharp.Wasm.Libs.ActorsTests.suites @ FSharp.Wasm.Libs.ElmishTests.suites @ FSharp.Wasm.Libs.NavTests.suites @ FSharp.Wasm.Libs.PersistTests.suites @ FSharp.Wasm.Libs.SimTests.suites @ FSharp.Wasm.Libs.ParseTests.suites @ FSharp.Wasm.Libs.StoreTests.suites @ FSharp.Wasm.Libs.MarkdownTests.suites @ FSharp.Wasm.Libs.InfoTests.suites @ FSharp.Wasm.Libs.LinesTests.suites @ FSharp.Wasm.Libs.EditorTests.suites @ FSharp.Wasm.Libs.ReviewTests.suites @ FSharp.Wasm.Libs.DocumentsTests.suites @ FSharp.Wasm.Libs.ReplicaTests.suites @ FSharp.Wasm.Libs.ResultsTests.suites @ FSharp.Wasm.Libs.ApiTests.suites @ FSharp.Wasm.Libs.PayrollTests.suites @ FSharp.Wasm.Libs.ForecastTests.suites @ FSharp.Wasm.Libs.AccountsTests.suites @ FSharp.Wasm.Libs.QrTests.suites @ FSharp.Wasm.Libs.SecretsTests.suites @ FSharp.Wasm.Libs.RegistersTests.suites)

let wasmecto_run () : int = runRegistered ()
