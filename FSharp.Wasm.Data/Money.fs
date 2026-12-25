namespace FSharp.Wasm.Data

open System.Text

/// A currency: its ISO 4217 code, how many digits its minor unit has (cents: 2, yen: 0, dinar: 3), and what is written before an amount.
type Currency = { Code: string; Digits: int; Symbol: string }

module Currency =
    let usd = { Code = "USD"; Digits = 2; Symbol = "$" }
    let eur = { Code = "EUR"; Digits = 2; Symbol = "€" }
    let gbp = { Code = "GBP"; Digits = 2; Symbol = "£" }
    let chf = { Code = "CHF"; Digits = 2; Symbol = "CHF " }
    let zmw = { Code = "ZMW"; Digits = 2; Symbol = "K" }
    let jpy = { Code = "JPY"; Digits = 0; Symbol = "¥" }
    let kwd = { Code = "KWD"; Digits = 3; Symbol = "KD " }

    let all : Currency list = [ usd; eur; gbp; chf; zmw; jpy; kwd ]

    let tryOfCode (code: string) : Currency option = all |> List.tryFind (fun c -> c.Code = code)

/// How a fraction of a minor unit is rounded: toward zero, away from zero, to the nearest with a half going away from zero, to the nearest with a half going to the even one (what a ledger
/// that must not drift over many roundings uses).
[<RequireQualifiedAccess>]
type Rounding =
    | Down
    | Up
    | HalfUp
    | HalfEven

/// An amount: whole minor units (cents) in an int64, with its currency.  Never a float: a price times a number of seats is exact, and a sum of a million lines is the sum.
type Money = { Minor: int64; Currency: Currency }

module Money =

    let ofMinor (c: Currency) (minor: int64) : Money = { Minor = minor; Currency = c }
    let zero (c: Currency) : Money = ofMinor c 0L

    let private pow10 (n: int) : int64 =
        let mutable r = 1L
        for _ in 1 .. n do r <- r * 10L
        r

    /// Whole units of the currency (`ofMajor usd 12L` is $12.00).
    let ofMajor (c: Currency) (whole: int64) : Money = ofMinor c (whole * pow10 c.Digits)

    let isZero (m: Money) : bool = m.Minor = 0L
    let isNegative (m: Money) : bool = m.Minor < 0L
    let negate (m: Money) : Money = { m with Minor = -m.Minor }
    let abs (m: Money) : Money = if m.Minor < 0L then negate m else m

    let private sameCurrency (a: Money) (b: Money) : Result<unit, string> =
        if a.Currency.Code = b.Currency.Code then Ok () else Error ("currencies differ: " + a.Currency.Code + " and " + b.Currency.Code)

    /// The sum of two amounts of one currency; an error when the currencies differ (there is no exchange here).
    let add (a: Money) (b: Money) : Result<Money, string> =
        sameCurrency a b |> Result.map (fun () -> { a with Minor = a.Minor + b.Minor })

    let sub (a: Money) (b: Money) : Result<Money, string> =
        sameCurrency a b |> Result.map (fun () -> { a with Minor = a.Minor - b.Minor })

    /// The sum of a list in one currency (the currency is given, so that the sum of nothing is zero of something).
    let sum (c: Currency) (xs: Money list) : Result<Money, string> =
        let rec go (acc: Money) (rest: Money list) =
            match rest with
            | [] -> Ok acc
            | x :: more -> (match add acc x with Ok s -> go s more | Error e -> Error e)
        go (zero c) xs

    /// -1, 0 or 1; an error when the currencies differ.
    let compare (a: Money) (b: Money) : Result<int, string> =
        sameCurrency a b |> Result.map (fun () -> if a.Minor < b.Minor then -1 elif a.Minor > b.Minor then 1 else 0)

    /// `whole + n / d` for a divisor above zero, rounded as asked: which neighbour is the even one is a matter of the whole result.
    let private roundedDiv (rounding: Rounding) (whole: int64) (n: int64) (d: int64) : int64 =
        let q = n / d
        let r = n % d
        whole +
        if r = 0L then q
        else
            let away = if n < 0L then q - 1L else q + 1L
            let twice = 2L * (if r < 0L then -r else r)
            match rounding with
            | Rounding.Down -> q
            | Rounding.Up -> away
            | Rounding.HalfUp -> if twice >= d then away else q
            | Rounding.HalfEven -> if twice > d then away elif twice < d then q elif (whole + q) % 2L = 0L then q else away

    /// The share `num / den` of an amount, rounded as asked.  Both are meant to be below 2^31: the product of the remainder and `num` has to fit.
    let scale (rounding: Rounding) (num: int64) (den: int64) (m: Money) : Money =
        let q = m.Minor / den
        let r = m.Minor % den
        { m with Minor = roundedDiv rounding (q * num) (r * num) den }

    /// A share in basis points (hundredths of a percent): 825 is 8.25 %, as a tax or a discount is written.
    let percent (basisPoints: int) (rounding: Rounding) (m: Money) : Money = scale rounding (int64 basisPoints) 10000L m

    /// An amount times a whole number (a price times a quantity).
    let times (n: int64) (m: Money) : Money = { m with Minor = m.Minor * n }

    /// Split an amount in the ratio of the weights so that the parts add up to exactly the amount: every part gets its share rounded down and the minor units that are left go, one each, to the parts
    /// with the largest remainders (the first of equal ones first).  No weight below zero, and the weights add up to more than zero; otherwise the amount is not split.
    let allocate (weights: int list) (m: Money) : Money list =
        let total = weights |> List.sumBy int64
        if List.isEmpty weights || total <= 0L || weights |> List.exists (fun w -> w < 0) then [ m ]
        else
            let a = if m.Minor < 0L then -m.Minor else m.Minor
            let q = a / total
            let r = a % total
            let shares = weights |> List.map (fun w -> q * int64 w + (r * int64 w) / total)
            let remainders = weights |> List.map (fun w -> (r * int64 w) % total)
            let left = int (a - List.sum shares)
            let order = remainders |> List.mapi (fun i x -> (i, x)) |> List.sortBy (fun (i, x) -> (-x, i)) |> List.map fst
            let extra = order |> List.truncate left
            let sign = if m.Minor < 0L then -1L else 1L
            shares |> List.mapi (fun i s -> { m with Minor = sign * (s + (if List.contains i extra then 1L else 0L)) })

    let private grouped (sb: StringBuilder) (digits: string) : unit =
        for i in 0 .. digits.Length - 1 do
            if i > 0 && (digits.Length - i) % 3 = 0 then sb.Append ',' |> ignore
            sb.Append digits.[i] |> ignore

    /// The digits of an amount without a sign: thousands separated by a comma, the minor units after a point.  Exact for every int64 but the lowest one, since nothing goes through a float.
    let private digits (m: Money) : string =
        let a = if m.Minor < 0L then -m.Minor else m.Minor
        let unit = pow10 m.Currency.Digits
        let sb = StringBuilder()
        grouped sb (string (a / unit))
        if m.Currency.Digits > 0 then
            let f = string (a % unit)
            sb.Append '.' |> ignore
            for _ in 1 .. m.Currency.Digits - f.Length do sb.Append '0' |> ignore
            sb.Append f |> ignore
        sb.ToString()

    /// `$1,234.50`, `-$3.00`, `¥1,200`: the same text in every host (no culture is asked).
    let format (m: Money) : string = (if m.Minor < 0L then "-" else "") + m.Currency.Symbol + digits m

    /// `1,234.50 USD`: with the code, for where a symbol is not clear (statements, exports).
    let formatCode (m: Money) : string = (if m.Minor < 0L then "-" else "") + digits m + " " + m.Currency.Code

    /// A sum as a card shows it: `$842`, `$12.4k`, `$1.2M`.  Truncated, never rounded up: a card does not claim more than there is.
    let compact (m: Money) : string =
        let major = (if m.Minor < 0L then -m.Minor else m.Minor) / pow10 m.Currency.Digits
        let scaled (unit: int64) (suffix: string) =
            let tenths = major * 10L / unit
            string (tenths / 10L) + (if tenths % 10L = 0L then "" else "." + string (tenths % 10L)) + suffix
        (if m.Minor < 0L then "-" else "") + m.Currency.Symbol
        + (if major < 1000L then string major elif major < 1000000L then scaled 1000L "k" else scaled 1000000L "M")

    /// An amount from text: an optional minus, the symbol or the code (either side), digits with commas between the thousands, and at most as many decimals as the currency has.  None for anything else.
    let parse (c: Currency) (text: string) : Money option =
        let t = text.Trim()
        let negative = t.StartsWith "-" || t.StartsWith "(" && t.EndsWith ")"
        let body = (if t.StartsWith "-" then t.Substring 1 elif t.StartsWith "(" && t.EndsWith ")" then t.Substring(1, t.Length - 2) else t).Trim()
        let body = if body.StartsWith c.Symbol then body.Substring(c.Symbol.Length) else body
        let body = if body.EndsWith c.Code then body.Substring(0, body.Length - c.Code.Length) else body
        let body = body.Trim()
        let body = body.Replace(",", "")
        let isDigits (x: string) = x.Length > 0 && x |> Seq.forall (fun ch -> ch >= '0' && ch <= '9')
        let dot = body.IndexOf '.'
        let minor =
            if dot < 0 then (if isDigits body then Some (int64 body * pow10 c.Digits) else None)
            else
                let w = body.Substring(0, dot)
                let f = body.Substring(dot + 1)
                if c.Digits > 0 && isDigits w && (f.Length = 0 || isDigits f) && f.Length <= c.Digits then
                    Some (int64 w * pow10 c.Digits + (if f.Length = 0 then 0L else int64 f * pow10 (c.Digits - f.Length)))
                else None
        minor |> Option.map (fun x -> ofMinor c (if negative then -x else x))
