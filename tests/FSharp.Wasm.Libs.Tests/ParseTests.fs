/// The tests of ParseHelpers: what `Parse` and `TryParse` of the numbers are compiled to.  The expected answers are what .NET gives for the plain overloads (the invariant culture,
/// `NumberStyles.Integer` and `NumberStyles.Float`); each was read from the BCL once and written down here, so the same table runs under .NET and as WebAssembly GC.
module FSharp.Wasm.Libs.ParseTests

open Wasmecto

let private whole (text: string) (unsigned: bool) (bits: int) : string =
    if ParseHelpers.isWhole text unsigned bits then string (ParseHelpers.wholeValue text) else "no"

/// A number that is not a number is `nan` here: no row of the tables expects NaN as a value, the words get their own test.
let private number (text: string) : float =
    if ParseHelpers.isNumber text then ParseHelpers.numberValue text else nan

let private table (f: string -> 'a) (rows: (string * 'a) list) (what: string) =
    for text, expected in rows do
        Expect.equal (f text) expected (what + " of \"" + text + "\"")

let private refused (f: string -> bool) (texts: string list) (what: string) =
    for text in texts do
        Expect.isFalse (f text) (what + " refuses \"" + text + "\"")

let wholes =
    testList "ParseHelpers whole numbers" [
        testCase "a sign, digits and white space around them are a number; anything else is not" <| fun () ->
            table (fun t -> whole t false 32)
                [ "0", "0"; "-0", "0"; "+5", "5"; "  12\t", "12"; "\n-7\r", "-7"; "007", "7"
                  "", "no"; " ", "no"; "-", "no"; "+", "no"; "--1", "no"; "+-1", "no"; "1-", "no"
                  "12abc", "no"; "1 2", "no"; "1,000", "no"; "1.5", "no"; "1e3", "no"; "0x10", "no"
                  "\u0661\u0662", "no"; "\u00a012", "no" ] "Int32"
        testCase "Int32 holds -2147483648 to 2147483647" <| fun () ->
            table (fun t -> whole t false 32)
                [ "2147483647", "2147483647"; "2147483648", "no"; "-2147483648", "-2147483648"; "-2147483649", "no"
                  "99999999999999999999", "no" ] "Int32"
        testCase "Int64 holds -9223372036854775808 to 9223372036854775807" <| fun () ->
            table (fun t -> whole t false 64)
                [ "9223372036854775807", "9223372036854775807"; "9223372036854775808", "no"
                  "-9223372036854775808", "-9223372036854775808"; "-9223372036854775809", "no"
                  "18446744073709551616", "no"; "184467440737095516150", "no" ] "Int64"
        testCase "the small signed types stop at their own limits" <| fun () ->
            table (fun t -> whole t false 8) [ "127", "127"; "128", "no"; "-128", "-128"; "-129", "no" ] "SByte"
            table (fun t -> whole t false 16) [ "32767", "32767"; "32768", "no"; "-32768", "-32768"; "-32769", "no" ] "Int16"
        testCase "the unsigned types take no minus sign but -0, and stop at their own limits" <| fun () ->
            table (fun t -> whole t true 8) [ "255", "255"; "256", "no"; "-1", "no"; "-0", "0" ] "Byte"
            table (fun t -> whole t true 16) [ "65535", "65535"; "65536", "no"; "-1", "no" ] "UInt16"
            table (fun t -> whole t true 32) [ "4294967295", "4294967295"; "4294967296", "no"; "-1", "no" ] "UInt32"
        testCase "UInt64 reaches 18446744073709551615, kept as the same 64 bits" <| fun () ->
            Expect.isTrue (ParseHelpers.isWhole "18446744073709551615" true 64) "the largest"
            Expect.isFalse (ParseHelpers.isWhole "18446744073709551616" true 64) "one more"
            Expect.equal (ParseHelpers.wholeValue "18446744073709551615") -1L "all bits set"
            Expect.equal (ParseHelpers.wholeValue "9223372036854775808") System.Int64.MinValue "the first above Int64"
    ]

let numbers =
    testList "ParseHelpers numbers with a point and an exponent" [
        testCase "plain, signed and padded numbers" <| fun () ->
            table number
                [ "0", 0.0; "-0", 0.0; "1", 1.0; "+1.5", 1.5; "-2.25", -2.25; "  3.5 ", 3.5; ".5", 0.5; "5.", 5.0; "007.50", 7.5
                  "123456789012", 123456789012.0; "0.001", 0.001; "100", 100.0 ] "Double"
        testCase "an exponent moves the point, with either sign and either case" <| fun () ->
            table number
                [ "1e3", 1000.0; "1E3", 1000.0; "1e+3", 1000.0; "25e-1", 2.5; "1.5e2", 150.0; "0.5e1", 5.0; "1e0", 1.0; "12e-3", 0.012
                  "1e22", 1e22; "1e-5", 1e-5 ] "Double"
        testCase "what is not a number is refused" <| fun () ->
            refused ParseHelpers.isNumber
                [ ""; " "; "."; "-"; "e5"; "1e"; "1e+"; "1e5.5"; "1.2.3"; ",1"; ",.5"; "1.5,5"; "1e3,0"; "1 ,000"; "12abc"; "0x1p3"; "1 e3"; "--1"; "1_000"; "\u0661"; "nanx"; "inf"; "infinit" ] "isNumber"
        testCase "the group separator is skipped after the first digit and before the point, as the plain overload of Double.TryParse does" <| fun () ->
            table number [ "1,000", 1000.0; "1,5", 15.0; "1,,5", 15.0; "1,", 1.0; "1,.5", 1.5; "-1,000,000.5", -1000000.5; "1,e3", 1000.0; "1,000e1", 10000.0; "0,0", 0.0 ] "Double"
            Expect.isFalse (ParseHelpers.isWhole "1,000" false 32) "a whole number has none"
        testCase "NaN and Infinity are words, in any case, with a sign for the second" <| fun () ->
            table number [ "Infinity", infinity; "-infinity", -infinity; "+INFINITY", infinity ] "Double"
            for text in [ "NaN"; "nan"; " NaN " ] do
                Expect.isTrue (ParseHelpers.isNumber text) ("\"" + text + "\" is a number")
                let v = ParseHelpers.numberValue text
                Expect.isTrue (v <> v) ("\"" + text + "\" is NaN")
        testCase "a number too large is infinity and one too small is zero, as in .NET" <| fun () ->
            table number [ "1e309", infinity; "-1e309", -infinity; "1e-400", 0.0; "1e99999999999", infinity; "1e-99999999999", 0.0 ] "Double"
        testCase "the digits past the nineteenth still count: they decide which side of a tie a number is on" <| fun () ->
            table number
                [ "123456789012345678901234567890", 1.2345678901234568e29; "0.00000000000000000000000000001", 1e-29
                  // 46854800382915.1210960881 is above the tie 46854800382915.12109375 (the spacing there is 1/128), but its first 19 digits are below it
                  "46854800382.9151210960881e3", 46854800382915.125
                  // 2^53 + 1 is a tie, and rounds to the even one; a one far down the digits makes it the upper one
                  "9007199254740993", 9007199254740992.0; "9007199254740993.0000000000000000000000001", 9007199254740994.0
                  // the tie between 1 and the double above it: 1 + 2^-53 exactly, and a digit more
                  "1.00000000000000011102230246251565404236316680908203125", 1.0; "1.00000000000000011102230246251565404236316680908203126", 1.0000000000000002 ] "Double"
        testCase "the ends of the range: the largest double, the first number that is infinity, the smallest subnormal, the first number that is zero" <| fun () ->
            table number
                [ "1.7976931348623158e308", System.Double.MaxValue; "1.797693134862316e308", infinity
                  "2.4703282292062328e-324", System.Double.Epsilon; "2.4703282292062327e-324", 0.0; "2.2250738585072011e-308", 2.225073858507201e-308 ] "Double"
        testCase "the numbers a program writes down are the nearest doubles" <| fun () ->
            table number
                [ "0.1", 0.1; "0.3", 0.3; "3.14159", 3.14159; "2.718281828459045", 2.718281828459045; "9007199254740993", 9007199254740992.0
                  "4.9e-324", 4.9e-324; "2.2250738585072014e-308", 2.2250738585072014e-308; "0.30000000000000004", 0.30000000000000004 ] "Double"
    ]

/// What a `Parse` answered: the value's text, or the exception's kind and message.
let private parsed (read: unit -> 'a) : string =
    try string (read ()) with
    | :? System.FormatException as e -> "format: " + e.Message
    | :? System.OverflowException as e -> "overflow: " + e.Message

let private kind (read: unit -> 'a) : string =
    let answer = parsed read
    if answer.StartsWith "format:" then "format" elif answer.StartsWith "overflow:" then "overflow" else answer

/// `Parse` and the conversions as a program writes them: this is the compiler's work as much as the library's.
let parsing =
    testList "ParseHelpers Parse and the conversions" [
        testCase "a conversion of a text keeps every bit of its type" <| fun () ->
            Expect.equal (int64 "1798756200000") 1798756200000L "a time in milliseconds"
            Expect.equal (System.Int64.Parse "-9223372036854775808") System.Int64.MinValue "Int64.MinValue"
            Expect.equal (uint64 "18446744073709551615") System.UInt64.MaxValue "UInt64.MaxValue"
            Expect.equal (uint32 "4294967295") System.UInt32.MaxValue "UInt32.MaxValue"
            Expect.equal (int "-42", System.Int32.Parse " +7 ") (-42, 7) "Int32"
            Expect.equal (byte "255", int16 "-32768") (255uy, -32768s) "the small types"
        testCase "a number with a point or an exponent is read like TryParse reads it" <| fun () ->
            Expect.equal (float "1e3", System.Double.Parse " 2.5 ", float "-0.125") (1000.0, 2.5, -0.125) "Double"
            Expect.equal (float32 "0.5") 0.5f "Single"
        testCase "a text that is no number raises FormatException, never 0" <| fun () ->
            Expect.equal (parsed (fun () -> System.Int32.Parse "x")) "format: The input string 'x' was not in a correct format." "Int32"
            Expect.equal (parsed (fun () -> System.Int64.Parse "12abc")) "format: The input string '12abc' was not in a correct format." "Int64"
            Expect.equal (parsed (fun () -> System.Double.Parse "abc")) "format: The input string 'abc' was not in a correct format." "Double"
            Expect.equal (kind (fun () -> int "1.5"), kind (fun () -> int64 ""), kind (fun () -> float "")) ("format", "format", "format") "the conversions"
        testCase "a number the type cannot hold raises OverflowException, never a wrapped one" <| fun () ->
            Expect.equal (parsed (fun () -> System.Int32.Parse "2147483648")) "overflow: Value was either too large or too small for an Int32." "Int32"
            Expect.equal (parsed (fun () -> System.Int64.Parse "99999999999999999999")) "overflow: Value was either too large or too small for an Int64." "Int64"
            Expect.equal (parsed (fun () -> System.Byte.Parse "256")) "overflow: Value was either too large or too small for an unsigned byte." "Byte"
            Expect.equal (parsed (fun () -> System.UInt32.Parse "-1")) "overflow: Value was either too large or too small for a UInt32." "UInt32"
            Expect.equal (kind (fun () -> int "99999999999"), kind (fun () -> byte "300")) ("overflow", "overflow") "the conversions"
    ]

let suites = [ wholes; numbers; parsing ]
