namespace FSharp.Wasm.Sim

/// A pseudo-random sequence that is a value: the same seed gives the same numbers under .NET and as WebAssembly GC, a copy of it can be kept and drawn from again, and a run
/// that is told its seed can be played back.  A linear congruential generator (the constants of Numerical Recipes) whose number is the upper 24 bits of the state: not for
/// secrets and not for statistics that care about the low bits, right for data made to look at, particles, and tests.
[<Struct>]
type Rng = { State: uint32 }

module Rng =

    let create (seed: uint32) : Rng = { State = seed }

    /// The next state.  The number of a state is `value`, so a loop that draws is `r <- Rng.next r; ... Rng.value r ...`.
    let next (r: Rng) : Rng = { State = r.State * 1664525u + 1013904223u }

    /// The number the state stands for: 0 up to 16 777 215.
    let value (r: Rng) : int = int (r.State >>> 8)

    /// A number from 0 up to, not including, `bound` (a bound below 1 gives 0).  The modulo leaves a bias of at most one in 2^24 / bound: no concern for what this is for.
    let below (bound: int) (r: Rng) : int = if bound < 1 then 0 else value r % bound

    /// A number from 0 up to, not including, 1.
    let unit (r: Rng) : float = float (value r) / 16777216.0

    /// A number from `lo` up to, not including, `hi`.
    let range (lo: float) (hi: float) (r: Rng) : float = lo + (hi - lo) * unit r

    /// A draw and the state after it, for code that threads the state: `let x, r = Rng.draw (Rng.range 0.0 1.0) r`.
    let draw (f: Rng -> 'a) (r: Rng) : 'a * Rng =
        let r' = next r
        f r', r'

    /// `count` numbers from 0 up to, not including, `bound`, and the state after them.
    let belowMany (count: int) (bound: int) (r: Rng) : int[] * Rng =
        let out : int[] = Array.zeroCreate (max 0 count)
        let mutable s = r
        for i in 0 .. out.Length - 1 do
            s <- next s
            out.[i] <- below bound s
        out, s
