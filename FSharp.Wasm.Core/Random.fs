/// System.Random for WasmGC targets.  A seeded generator gives the sequence that .NET gives for its seed (the generator .NET keeps for seeds: Knuth's subtractive one); an unseeded one takes
/// its seed from the host, `Math.random`, which a module imports only if it makes one.  Not left out under .NET by the compiler but by the project of this library: there the class is .NET's own.
namespace System

open Fable.Core

type Random(seed: int) =

    // the state of .NET's generator: 55 numbers in the slots 1 to 55, and two places in them
    let state : int[] = Array.zeroCreate 56
    let mutable first = 0
    let mutable second = 21

    do
        let subtraction = if seed = -2147483648 then 2147483647 else Math.Abs seed
        let mutable mj = 161803398 - subtraction
        let mutable mk = 1
        let mutable at = 0
        state.[55] <- mj
        for _ in 1 .. 54 do
            at <- at + 21
            if at >= 55 then at <- at - 55
            state.[at] <- mk
            mk <- mj - mk
            if mk < 0 then mk <- mk + 2147483647
            mj <- state.[at]
        for _ in 1 .. 4 do
            for i in 1 .. 55 do
                let n = i + 30
                state.[i] <- state.[i] - state.[1 + (if n >= 55 then n - 55 else n)]
                if state.[i] < 0 then state.[i] <- state.[i] + 2147483647

    // made on first use: a program that never asks for it imports nothing of the host
    static let mutable shared : Random option = None

    [<Import("Math.random", "global")>]
    static member private HostRandom() : float = nativeOnly

    /// Unseeded: the seed is the host's.
    new() = Random(int (Random.HostRandom() * 2147483647.0))

    static member Shared : Random =
        match shared with
        | Some random -> random
        | None ->
            let random = Random()
            shared <- Some random
            random

    /// The next number of the generator, 0 up to but not Int32.MaxValue.
    member private _.Step() : int =
        first <- if first >= 55 then 1 else first + 1
        second <- if second >= 55 then 1 else second + 1
        let mutable value = state.[first] - state.[second]
        if value = 2147483647 then value <- value - 1
        if value < 0 then value <- value + 2147483647
        state.[first] <- value
        value

    member this.NextDouble() : float = float (this.Step()) * (1.0 / 2147483647.0)

    member this.NextSingle() : float32 =
        // the rounding to 32 bits can reach 1, which is not in the range
        let mutable value = float32 (this.NextDouble())
        while value >= 1.0f do value <- float32 (this.NextDouble())
        value

    member this.Next() : int = this.Step()

    member this.Next(maxValue: int) : int =
        if maxValue < 0 then raise (ArgumentOutOfRangeException "maxValue")
        int (this.NextDouble() * float maxValue)

    member this.Next(minValue: int, maxValue: int) : int =
        if minValue > maxValue then raise (ArgumentOutOfRangeException "minValue")
        let range = int64 maxValue - int64 minValue
        if range <= 2147483647L then int (this.NextDouble() * float range) + minValue
        else
            // two draws for a range that one has not numbers enough for: the second gives the sign
            let drawn = this.Step()
            let signed = if this.Step() % 2 = 0 then -drawn else drawn
            let sample = (float signed + 2147483646.0) / 4294967293.0
            int (int64 (sample * float range) + int64 minValue)

    /// 64 bits in three draws of 22, 22 and 20.
    member private this.Bits() : uint64 =
        let low = uint64 (this.Next 4194304)
        let middle = uint64 (this.Next 4194304)
        let high = uint64 (this.Next 1048576)
        low ||| (middle <<< 22) ||| (high <<< 44)

    member this.NextInt64() : int64 =
        let mutable value = this.Bits() >>> 1
        while value = 9223372036854775807UL do value <- this.Bits() >>> 1
        int64 value

    member this.NextInt64(minValue: int64, maxValue: int64) : int64 =
        if minValue > maxValue then raise (ArgumentOutOfRangeException "minValue")
        let range = uint64 (maxValue - minValue)
        if range <= 1UL then minValue
        else
            // as many bits as hold the range, drawn again while they are beyond it
            let mutable bits = 0
            while bits < 64 && (range - 1UL) >>> bits <> 0UL do bits <- bits + 1
            let mutable value = this.Bits() >>> (64 - bits)
            while value >= range do value <- this.Bits() >>> (64 - bits)
            int64 value + minValue

    member this.NextInt64(maxValue: int64) : int64 =
        if maxValue < 0L then raise (ArgumentOutOfRangeException "maxValue")
        this.NextInt64(0L, maxValue)

    member this.NextBytes(buffer: byte[]) : unit =
        for i in 0 .. buffer.Length - 1 do
            buffer.[i] <- byte (this.Step())
