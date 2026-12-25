/// FSharp.Wasm.Core — what `Int32.Parse`, `Int64.Parse`, `Double.Parse`, their `TryParse` and their relatives are made of.
/// Pure F#, compiled by the fsharp-wasm backend.  The compiler turns a call of `TryParse` (in every form: `match Int32.TryParse s with | true, n`, `let ok, n = …`, `Int32.TryParse(s, &n)`)
/// into a call of `isWhole` or `isNumber` and, when that says yes, a call of `wholeValue` or `numberValue` stored into the out value; the names are the contract (`ParseHelpers_<name>`), as for
/// MathHelpers.  `Parse` (and the conversions `int s`, `int64 s`, `float s`) is a call of `parseWhole` or `parseNumber`, which raise what .NET raises.  What it accepts is what .NET accepts for the plain overload (`NumberStyles.Integer` and `NumberStyles.Float`, the invariant culture): white space around the text, one sign, ASCII digits;
/// for a number also one decimal point, an exponent, and the words NaN and Infinity.  Not hexadecimal, currency or any digit but 0 to 9.  The group separator "," is taken by `isNumber` as the plain overload
/// of `Double.TryParse` takes it (after the first digit, before the point, any number of them: "1,5" is 15) and not by `isWhole`, as `Int32.TryParse` does not.
/// A number is the nearest double (ties to even), as in .NET, for every text: the common cases by one exact multiplication or division, the rest by exact integer arithmetic.
/// No top-level values on purpose: everything is a literal or a local, so there is no module static-init order to worry about in the WasmGC backend.
module ParseHelpers

let private isWhite (c: char) : bool = c = ' ' || (c >= '\t' && c <= '\r')

let private isDigit (c: char) : bool = c >= '0' && c <= '9'

/// Where the text starts and ends once the white space around it is gone: `first` is the index of its first character, `last` the index after its last one.
let private first (s: string) : int =
    let mutable i = 0
    while i < s.Length && isWhite s.[i] do i <- i + 1
    i

let private last (s: string) (from: int) : int =
    let mutable j = s.Length
    while j > from && isWhite s.[j - 1] do j <- j - 1
    j

/// A whole number: an optional sign and at least one digit, nothing else.  `digits` says that the text is one; `fits` that its magnitude, kept in 64 bits, is too.
/// (The limit is checked without a division: 1844674407370955161 is the largest magnitude that can take one digit more.)
let private scan (s: string) : struct (bool * bool * bool * uint64) =
    if System.String.IsNullOrEmpty s then struct (false, false, false, 0UL)
    else
        let from = first s
        let upto = last s from
        let signed = from < upto && (s.[from] = '-' || s.[from] = '+')
        let negative = signed && s.[from] = '-'
        let start = if signed then from + 1 else from
        if start >= upto then struct (false, false, false, 0UL)
        else
            let mutable acc = 0UL
            let mutable digits = true
            let mutable fits = true
            let mutable i = start
            while digits && i < upto do
                let c = s.[i]
                if isDigit c then
                    let d = uint64 (int c - int '0')
                    if acc > 1844674407370955161UL || (acc = 1844674407370955161UL && d > 5UL) then fits <- false
                    else acc <- acc * 10UL + d
                else digits <- false
                i <- i + 1
            struct (digits, fits, negative, acc)

/// Whether a magnitude and a sign are a value of the type of `bitsize` bits.  "-0" is a whole number, 0, of every type.
let private inRange (negative: bool) (magnitude: uint64) (unsigned: bool) (bitsize: int) : bool =
    if unsigned then
        if negative then magnitude = 0UL
        elif bitsize >= 64 then true
        else magnitude <= (1UL <<< bitsize) - 1UL
    elif negative then magnitude <= (1UL <<< (bitsize - 1))
    else magnitude <= (1UL <<< (bitsize - 1)) - 1UL

let private signedBits (negative: bool) (magnitude: uint64) : int64 =
    if negative then int64 (0UL - magnitude) else int64 magnitude

/// Whether `s` is a whole number that fits the type of `bitsize` bits, `unsigned` or not (`SByte` 8, `Int16` 16, `Int32` 32, `Int64` 64 …).
let isWhole (s: string) (unsigned: bool) (bitsize: int) : bool =
    let struct (digits, fits, negative, magnitude) = scan s
    digits && fits && inRange negative magnitude unsigned bitsize

/// The number of a whole number that `isWhole` accepted, as 64 bits: negative as two's complement, and an unsigned one above Int64.MaxValue as the same bits (the caller narrows or reinterprets).
let wholeValue (s: string) : int64 =
    let struct (_, _, negative, magnitude) = scan s
    signedBits negative magnitude

let private malformed (s: string) : string = "The input string '" + s + "' was not in a correct format."

/// The type as .NET names it in the message of an `OverflowException`.
let private typeName (unsigned: bool) (bitsize: int) : string =
    match bitsize with
    | 8 -> if unsigned then "an unsigned byte" else "a signed byte"
    | 16 -> if unsigned then "a UInt16" else "an Int16"
    | 32 -> if unsigned then "a UInt32" else "an Int32"
    | _ -> if unsigned then "a UInt64" else "an Int64"

/// `wholeValue` for `Parse`: the text that is no number raises `FormatException`, the number the type cannot hold `OverflowException`, null `ArgumentNullException`.
let parseWhole (s: string) (unsigned: bool) (bitsize: int) : int64 =
    if isNull s then raise (System.ArgumentNullException "s")
    let struct (digits, fits, negative, magnitude) = scan s
    if not digits then raise (System.FormatException (malformed s))
    elif fits && inRange negative magnitude unsigned bitsize then signedBits negative magnitude
    else raise (System.OverflowException ("Value was either too large or too small for " + typeName unsigned bitsize + "."))

// ─── Numbers with a point and an exponent ────────────────────────────────────

/// 10 to the power n for 0 <= n <= 22, which are all exact as a double.
let private exact10 (n: int) : float =
    let mutable p = 1.0
    for _ in 1 .. n do p <- p * 10.0
    p

/// 2 to the power n, exact for -1074 <= n <= 1023; further up it is infinity, which is the right answer for the one caller.
let private pow2 (n: int) : float =
    let mutable b = if n < 0 then 0.5 else 2.0
    let mutable k = if n < 0 then -n else n
    let mutable r = 1.0
    while k > 0 do
        if k &&& 1 = 1 then r <- r * b
        b <- b * b
        k <- k >>> 1
    r

// Exact integers, for the numbers the fast case does not cover: little-endian 32-bit limbs of a fixed size.  The largest number that is needed is a mantissa of 768 digits (8 limbs per 77 digits)
// or a power of ten of about 1100 digits, shifted by about 1130 bits: under 3800 bits.

let private limbs = 128

let private mulSmall (a: uint32[]) (k: uint32) : unit =
    let mutable carry = 0UL
    for i in 0 .. a.Length - 1 do
        let v = uint64 a.[i] * uint64 k + carry
        a.[i] <- uint32 (v &&& 0xFFFFFFFFUL)
        carry <- v >>> 32

let private addSmall (a: uint32[]) (k: uint32) : unit =
    let mutable carry = uint64 k
    let mutable i = 0
    while carry <> 0UL && i < a.Length do
        let v = uint64 a.[i] + carry
        a.[i] <- uint32 (v &&& 0xFFFFFFFFUL)
        carry <- v >>> 32
        i <- i + 1

/// a <- a * 10^e, in steps of 10^9 (the largest that fits a limb).
let private mulPow10 (a: uint32[]) (e: int) : unit =
    let mutable left = e
    while left >= 9 do
        mulSmall a 1000000000u
        left <- left - 9
    if left > 0 then mulSmall a (uint32 (exact10 left))

/// a <- a * 2^bits.
let private shiftLeft (a: uint32[]) (bits: int) : unit =
    let w = bits / 32
    let b = bits % 32
    let mutable i = a.Length - 1
    while i >= 0 do
        let hi = if i - w >= 0 then uint64 a.[i - w] else 0UL
        let lo = if i - w - 1 >= 0 then uint64 a.[i - w - 1] else 0UL
        a.[i] <- uint32 (((hi <<< b) ||| (lo >>> (32 - b))) &&& 0xFFFFFFFFUL)
        i <- i - 1

/// a <- a / 2, when the bit that goes is a zero (the one caller shifts back what it shifted up).
let private shiftRightOne (a: uint32[]) : unit =
    for i in 0 .. a.Length - 1 do
        let up = if i + 1 < a.Length then a.[i + 1] <<< 31 else 0u
        a.[i] <- (a.[i] >>> 1) ||| up

let private compareBig (a: uint32[]) (b: uint32[]) : int =
    let mutable i = a.Length - 1
    while i >= 0 && a.[i] = b.[i] do i <- i - 1
    if i < 0 then 0 elif a.[i] < b.[i] then -1 else 1

/// a <- a - b, for a >= b.
let private subtract (a: uint32[]) (b: uint32[]) : unit =
    let mutable borrow = 0L
    for i in 0 .. a.Length - 1 do
        let v = int64 a.[i] - int64 b.[i] - borrow
        a.[i] <- uint32 (v &&& 0xFFFFFFFFL)
        borrow <- if v < 0L then 1L else 0L

let private bitLength (a: uint32[]) : int =
    let mutable i = a.Length - 1
    while i >= 0 && a.[i] = 0u do i <- i - 1
    if i < 0 then 0
    else
        let mutable n = 32 * i
        let mutable top = a.[i]
        while top <> 0u do
            n <- n + 1
            top <- top >>> 1
        n

let private bitLength64 (v: uint64) : int =
    let mutable n = 0
    let mutable t = v
    while t <> 0UL do
        n <- n + 1
        t <- t >>> 1
    n

/// The double nearest to `n * 10^scale` (ties to even); `dropped` says that the true number is a little above that, by less than one unit of the last digit of `n`.  The quotient of the two integers is
/// taken to 55 or 56 bits by a restoring division, then rounded to 53 bits (fewer for a subnormal number) by the bits that follow it and by the remainder.
let private nearest (n: uint32[]) (scale: int) (dropped: bool) : float =
    let d = Array.zeroCreate<uint32> limbs
    d.[0] <- 1u
    if scale >= 0 then mulPow10 n scale else mulPow10 d (-scale)
    let s = 55 - (bitLength n - bitLength d)
    if s >= 0 then shiftLeft n s else shiftLeft d (-s)
    // n / d is now in [2^54, 2^56); t runs through d * 2^55 down to d * 2^0
    let t = Array.copy d
    shiftLeft t 55
    let mutable q = 0UL
    for i in 55 .. -1 .. 0 do
        if compareBig n t >= 0 then
            subtract n t
            q <- q ||| (1UL <<< i)
        shiftRightOne t
    let sticky = dropped || bitLength n > 0
    // the number of bits that do not fit: all but 53, and more where the result is subnormal (its unit is 2^-1074, which is 2^(s - 1074) of the quotient's)
    let k = max (bitLength64 q - 53) (s - 1074)
    if k > 56 then 0.0
    else
        let kept = q >>> k
        let rest = q &&& ((1UL <<< k) - 1UL)
        let half = 1UL <<< (k - 1)
        let r = if rest > half || (rest = half && (sticky || (kept &&& 1UL) = 1UL)) then kept + 1UL else kept
        // r * 2^(k - s), in two steps where the factor alone would be too small to be a double
        let e = k - s
        if e < -1000 then float r * pow2 -1000 * pow2 (e + 1000) else float r * pow2 e

/// A case-insensitive match of `word` at `at`, which ends where the text ends.
let private isWord (s: string) (at: int) (upto: int) (word: string) : bool =
    if upto - at <> word.Length then false
    else
        let mutable ok = true
        for k in 0 .. word.Length - 1 do
            let c = s.[at + k]
            let lower = if c >= 'A' && c <= 'Z' then char (int c + 32) else c
            if lower <> word.[k] then ok <- false
        ok

/// The text of a number, taken apart.  `Kind` is 0 for a number, 1 for NaN and 2 for Infinity.  A number's digits are `Start` up to `Stop` (with the point among them); `Mantissa` is the first 19 of
/// them as an integer, `Scale` the power of ten it stands for (the digits that did not fit count as the zeros they stand for), `Dropped` whether any of those was not a zero, and `Exponent` the one
/// the text gives (a huge one is saturated: it decides nothing but infinity or zero).  Only the text is checked here; `numberValue` is what the parts make.
[<Struct>]
type private Lexed =
    { Ok: bool; Kind: int; Negative: bool; Mantissa: uint64; Scale: int; Dropped: bool; Exponent: int; Start: int; Stop: int }

let private refused () : Lexed =
    { Ok = false; Kind = 0; Negative = false; Mantissa = 0UL; Scale = 0; Dropped = false; Exponent = 0; Start = 0; Stop = 0 }

let private lex (s: string) : Lexed =
    if System.String.IsNullOrEmpty s then refused ()
    else
        let from = first s
        let upto = last s from
        let signed = from < upto && (s.[from] = '-' || s.[from] = '+')
        let negative = signed && s.[from] = '-'
        let start = if signed then from + 1 else from
        if start >= upto then refused ()
        elif isWord s start upto "nan" then { refused () with Ok = true; Kind = 1; Negative = negative }
        elif isWord s start upto "infinity" then { refused () with Ok = true; Kind = 2; Negative = negative }
        else
            let mutable i = start
            let mutable mantissa = 0UL
            let mutable digits = 0          // digits seen in the mantissa
            let mutable kept = 0            // digits that went into `mantissa` (it stops at 19)
            let mutable scale = 0
            let mutable dropped = false
            let mutable pointSeen = false
            let mutable ok = true
            let mutable fin = false
            while ok && not fin && i < upto do
                let c = s.[i]
                if isDigit c then
                    digits <- digits + 1
                    if kept < 19 then
                        // leading zeros are no digits of the mantissa; the digits after the point move the scale
                        if mantissa <> 0UL || c <> '0' then kept <- kept + 1
                        mantissa <- mantissa * 10UL + uint64 (int c - int '0')
                        if pointSeen then scale <- scale - 1
                    else
                        if not pointSeen then scale <- scale + 1
                        if c <> '0' then dropped <- true
                    i <- i + 1
                elif c = '.' && not pointSeen then
                    pointSeen <- true
                    i <- i + 1
                // the group separator of the invariant culture, which the plain overload of Double.TryParse allows: any number of them after the first digit and before the point ("1,5" is 15)
                elif c = ',' && digits > 0 && not pointSeen then i <- i + 1
                elif c = 'e' || c = 'E' then fin <- true
                else ok <- false
            if not ok || digits = 0 then refused ()
            else
                let found = { refused () with Ok = true; Negative = negative; Mantissa = mantissa; Scale = scale; Dropped = dropped; Start = start; Stop = i }
                if not fin then found
                else
                    // the exponent: an optional sign and at least one digit
                    let mutable j = i + 1
                    let expNegative = j < upto && s.[j] = '-'
                    if j < upto && (s.[j] = '-' || s.[j] = '+') then j <- j + 1
                    if j >= upto then refused ()
                    else
                        let mutable e = 0
                        let mutable eok = true
                        while eok && j < upto do
                            let c = s.[j]
                            if isDigit c then
                                if e < 100000 then e <- e * 10 + (int c - int '0')
                                j <- j + 1
                            else eok <- false
                        if eok then { found with Exponent = (if expNegative then -e else e) } else refused ()

/// The digits of a number's mantissa as an exact integer: up to 768 significant ones (a tie between two doubles has at most 767, so this decides every one), the power of ten they stand for, and whether
/// more digits followed that were not zeros.
let private exactMantissa (s: string) (lx: Lexed) : struct (uint32[] * int * bool) =
    let n = Array.zeroCreate<uint32> limbs
    let mutable scale = 0
    let mutable kept = 0
    let mutable dropped = false
    let mutable pointSeen = false
    for i in lx.Start .. lx.Stop - 1 do
        let c = s.[i]
        if c = '.' then pointSeen <- true
        elif c <> ',' then
            let d = uint32 (int c - int '0')
            if kept < 768 then
                if kept > 0 || d <> 0u then
                    mulSmall n 10u
                    addSmall n d
                    kept <- kept + 1
                if pointSeen then scale <- scale - 1
            else
                if not pointSeen then scale <- scale + 1
                if d <> 0u then dropped <- true
    struct (n, scale, dropped)

/// Whether `s` is the text of a number as `Double.TryParse` takes it.
let isNumber (s: string) : bool = (lex s).Ok

/// The number of a text that `isNumber` accepted.  A mantissa of up to 2^53 and a power of ten of up to 22 either way is one multiplication or division of two doubles that are exact, so one
/// rounding; every other number goes through `nearest`.  Too large is infinity and too small is zero, as in .NET.
let numberValue (s: string) : float =
    let lx = lex s
    if lx.Kind = 1 then 0.0 / 0.0
    elif lx.Kind = 2 then (if lx.Negative then -1.0 / 0.0 else 1.0 / 0.0)
    else
        let scale = lx.Scale + lx.Exponent
        let mutable digits = 0
        let mutable t = lx.Mantissa
        while t <> 0UL do
            digits <- digits + 1
            t <- t / 10UL
        // the number is under 10^(digits + scale) and at least 10^(digits + scale - 1): 10^309 is past the largest double and 10^-324 is under half the smallest
        let v =
            if lx.Mantissa = 0UL || digits + scale <= -324 then 0.0
            elif digits + scale > 309 then 1.0 / 0.0
            elif lx.Mantissa <= 9007199254740992UL && scale >= -22 && scale <= 22 then
                (if scale >= 0 then float lx.Mantissa * exact10 scale else float lx.Mantissa / exact10 (-scale))
            else
                let struct (n, shift, dropped) = exactMantissa s lx
                nearest n (shift + lx.Exponent) dropped
        if lx.Negative then -v else v

/// `numberValue` for `Parse`: the text that is no number raises `FormatException`, null `ArgumentNullException`.
let parseNumber (s: string) : float =
    if isNull s then raise (System.ArgumentNullException "s")
    elif isNumber s then numberValue s
    else raise (System.FormatException (malformed s))
