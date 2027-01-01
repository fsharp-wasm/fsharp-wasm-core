namespace FSharp.Wasm.Frame


/// The ledger's way of writing a number.  It is `FSharp.Wasm.Data.Format` (docs/number-format.md): these names stay, as forwarding definitions, so that the applications that use them go on; new code uses `Data.Format`.
module Format =

    /// An amount as a ledger shows it: thousands separated by a comma, two decimals, a minus for a negative that is not zero when rounded; a dash for what is not a number.  No culture is asked: the same text in every host.
    let amount (x: float) : string = FSharp.Wasm.Data.Format.amount x

    /// An amount as it is typed into a field or copied into a spreadsheet: whole cents, no separator between the thousands and no decimal that it does not need (`784049.36`, `-0.5`, `100`); nothing for what is not a finite number.
    let editable (x: float) : string = FSharp.Wasm.Data.Format.editable x

    /// A count: the digits with a comma between the thousands (`1,000,000`).
    let count (n: int64) : string = FSharp.Wasm.Data.Format.count n

    /// Milliseconds with one decimal, rounded (`3.4`), for the time a step took.
    let millis (ms: float) : string = FSharp.Wasm.Data.Format.millis ms
