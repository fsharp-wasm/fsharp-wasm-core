/// The tests of FSharp.Wasm.Data: JSON and numbers.  Written with Wasmecto, run under .NET (`dotnet run`) and as WebAssembly GC
/// (`bash build/test.sh wasm`): the library is meant for modules, so that is the run that counts.
module FSharp.Wasm.Libs.DataTests

open Wasmecto
open FSharp.Wasm.Data

let private has (haystack: string) (needle: string) = Expect.stringContains haystack needle ("contains " + needle)
let private isError (r: Result<Json, string>) = match r with Error _ -> true | Ok _ -> false

let numbers =
    testList "Numbers" [
        testCase "integers: sign, digits, range" <| fun () ->
            Expect.equal (Numbers.parseInt "42") (Some 42) "plain"
            Expect.equal (Numbers.parseInt "-7") (Some -7) "negative"
            Expect.equal (Numbers.parseInt "2147483647") (Some 2147483647) "max"
            Expect.equal (Numbers.parseInt "2147483648") None "too big"
            Expect.equal (Numbers.parseInt "-2147483648") (Some -2147483648) "min"
            Expect.equal (Numbers.parseInt "") None "empty"
            Expect.equal (Numbers.parseInt "-") None "sign only"
            Expect.equal (Numbers.parseInt "4x") None "garbage"
            Expect.equal (Numbers.parseUInt32 "4294967295") (Some 4294967295u) "uint max"
            Expect.equal (Numbers.parseUInt32 "4294967296") None "uint overflow"
        testCase "floats follow the JSON grammar" <| fun () ->
            Expect.equal (Numbers.parseFloat "1500") (Some 1500.0) "integer"
            Expect.equal (Numbers.parseFloat "1.5e3") (Some 1500.0) "exponent"
            Expect.equal (Numbers.parseFloat "-0.25") (Some -0.25) "negative fraction"
            Expect.equal (Numbers.parseFloat "123456789012345") (Some 123456789012345.0) "15 digits are exact"
            Expect.equal (Numbers.parseFloat "0.1") (Some 0.1) "a tenth"
            Expect.equal (Numbers.parseFloat "2.5E-1") (Some 0.25) "negative exponent"
            for bad in [ ""; "-"; "."; "1."; ".5"; "1e"; "1e+"; "abc"; "1.2.3" ] do
                Expect.equal (Numbers.parseFloat bad) None ("not a number: " + bad)
        testCase "finite" <| fun () ->
            Expect.isTrue (Numbers.isFinite 1.0) "one"
            Expect.isFalse (Numbers.isFinite (1.0 / 0.0)) "infinity"
            Expect.isFalse (Numbers.isFinite (0.0 / 0.0)) "NaN"
    ]

let json =
    let value =
        JObj [ "text", JStr "line\nbreak \"quoted\" \\ tab\t ünï ✓ 🚀 \u0001"
               "n", JNum 42.0
               "pi", JNum 3.25
               "neg", JNum -7.0
               "flags", JArr [ JBool true; JBool false; JNull ]
               "nested", JObj [ "empty", JArr []; "o", JObj [] ] ]
    testList "Json" [
        testCase "text round-trips, compact and pretty" <| fun () ->
            Expect.equal (Json.parse (Json.stringify value)) (Ok value) "compact"
            Expect.equal (Json.parse (Json.pretty value)) (Ok value) "pretty"
        testCase "the writer: escapes, integers without a fraction, no NaN" <| fun () ->
            has (Json.stringify (JStr "a\"b")) "a\\\"b"
            has (Json.stringify (JStr "\u0001")) "\\u0001"
            Expect.equal (Json.stringify (JNum 42.0)) "42" "whole numbers"
            Expect.equal (Json.stringify (JNum(0.0 / 0.0))) "null" "NaN has no JSON form"
            Expect.equal (Json.stringify (JObj [ "a", JArr [ JNum 1.0; JNull ] ])) "{\"a\":[1,null]}" "compact"
            Expect.equal (Json.pretty (JObj [ "a", JArr [ JNum 1.0 ]; "b", JObj [] ])) "{\n  \"a\": [\n    1\n  ],\n  \"b\": {}\n}" "pretty"
        testCase "the parser reads standard JSON, with escapes and surrogate pairs" <| fun () ->
            Expect.equal (Json.tryParse "\"\\u00e9\"") (Some(JStr "é")) "\\u escape"
            Expect.equal (Json.tryParse "\"\\ud83d\\ude80\"") (Some(JStr "🚀")) "a surrogate pair"
            Expect.equal (Json.tryParse " { \"k\" : [ 1 , 2 ] } ") (Some(JObj [ "k", JArr [ JNum 1.0; JNum 2.0 ] ])) "whitespace"
            Expect.equal (Json.tryParse "1.5e3") (Some(JNum 1500.0)) "exponent"
            Expect.equal (Json.tryParse "[true,false,null]") (Some(JArr [ JBool true; JBool false; JNull ])) "literals"
        testCase "what is not JSON is refused, and never raises" <| fun () ->
            for bad in [ ""; "{"; "}"; "[1,"; "{\"a\"}"; "{\"a\":}"; "{a:1}"; "[1 2]"; "\"unterminated"; "\"bad \\q escape\""; "tru"; "nul"; "01x"; "{\"a\":1} extra"; "\"\\u12\""; "\"tab\there\"" ] do
                Expect.isTrue (isError (Json.parse bad)) ("refused: " + bad)
                Expect.equal (Json.tryParse bad) None ("no value: " + bad)
        testCase "the error names the position of the first problem" <| fun () ->
            Expect.equal (Json.parse "[1,]") (Error "unexpected character at position 3") "after the comma"
            Expect.equal (Json.parse "") (Error "unexpected end at position 0") "empty"
            has (match Json.parse "{\"a\" 1}" with Error m -> m | Ok _ -> "") "expected ':'"
        testCase "nesting is bounded, so a hostile document cannot overflow the stack" <| fun () ->
            Expect.equal (Json.tryParse (String.replicate 1000 "[" + String.replicate 1000 "]")) None "1000 levels"
            Expect.isSome (Json.tryParse (String.replicate 60 "[" + String.replicate 60 "]")) "60 levels are fine"
        testCase "field and the accessors" <| fun () ->
            let v = (Json.tryParse "{\"text\":\"hi\",\"n\":3,\"ok\":true,\"xs\":[1,2]}").Value
            Expect.equal (Json.asString (Json.field "text" v)) (Some "hi") "string"
            Expect.equal (Json.asNumber (Json.field "n" v)) (Some 3.0) "number"
            Expect.equal (Json.asBool (Json.field "ok" v)) (Some true) "bool"
            Expect.equal (Json.asString (Json.field "missing" v)) None "missing"
            Expect.equal (Json.asNumber (Json.field "text" v)) None "wrong type"
        testCase "accessors with a fallback: a document with a missing field still loads" <| fun () ->
            let v = (Json.tryParse "{\"s\":\"v\",\"n\":3,\"b\":true,\"xs\":[1,2]}").Value
            Expect.equal (Json.stringOr "s" "d" v) "v" "present"
            Expect.equal (Json.stringOr "x" "d" v) "d" "missing"
            Expect.equal (Json.intOr "s" 7 v) 7 "wrong type falls back"
            Expect.equal (Json.intOr "n" 7 v) 3 "int"
            Expect.equal (Json.numberOr "n" 0.0 v) 3.0 "number"
            Expect.equal (Json.boolOr "b" false v) true "bool"
            Expect.equal (Json.listOf "xs" v) [ JNum 1.0; JNum 2.0 ] "list"
            Expect.equal (Json.listOf "nope" v) [] "no list"
    ]

let private usd (minor: int64) = Money.ofMinor Currency.usd minor
let private minors (xs: Money list) = xs |> List.map (fun m -> m.Minor)

let money =
    testList "Money" [
        testCase "amounts of one currency add and subtract; two currencies are an error and nothing is mixed" <| fun () ->
            Expect.equal (Money.add (usd 150L) (usd 275L)) (Ok (usd 425L)) "add"
            Expect.equal (Money.sub (usd 150L) (usd 275L)) (Ok (usd -125L)) "subtract"
            Expect.isTrue (match Money.add (usd 1L) (Money.ofMinor Currency.eur 1L) with Error _ -> true | Ok _ -> false) "USD and EUR"
            Expect.equal (Money.sum Currency.usd [ usd 1L; usd 2L; usd 3L ]) (Ok (usd 6L)) "sum"
            Expect.equal (Money.sum Currency.usd []) (Ok (usd 0L)) "the sum of nothing is zero of the currency"
            Expect.equal (Money.compare (usd 5L) (usd 7L)) (Ok -1) "compare"
        testCase "ofMajor uses the digits of the currency: dollars, yen and dinars" <| fun () ->
            Expect.equal (Money.ofMajor Currency.usd 12L).Minor 1200L "USD"
            Expect.equal (Money.ofMajor Currency.jpy 12L).Minor 12L "JPY has no minor unit"
            Expect.equal (Money.ofMajor Currency.kwd 12L).Minor 12000L "KWD has three"
        testCase "every rounding mode on the halves and around them, for both signs" <| fun () ->
            // 1/2, 3/2 and 5/2 of a cent are the halves; 24/10 and 26/10 are not
            let at (rounding: Rounding) (num: int64) = (Money.scale rounding num 10L (usd 1L)).Minor, (Money.scale rounding num 10L (usd -1L)).Minor
            Expect.equal (at Rounding.Down 5L) (0L, 0L) "down, half"
            Expect.equal (at Rounding.Up 5L) (1L, -1L) "up, half"
            Expect.equal (at Rounding.HalfUp 5L) (1L, -1L) "half up, half goes away from zero"
            Expect.equal (at Rounding.HalfEven 5L) (0L, 0L) "half even: 0.5 goes to 0"
            Expect.equal ((Money.scale Rounding.HalfEven 15L 10L (usd 1L)).Minor, (Money.scale Rounding.HalfEven 25L 10L (usd 1L)).Minor) (2L, 2L) "1.5 and 2.5 go to 2"
            Expect.equal ((Money.scale Rounding.HalfEven 35L 10L (usd 1L)).Minor, (Money.scale Rounding.HalfEven 35L 10L (usd -1L)).Minor) (4L, -4L) "3.5 goes to 4"
            Expect.equal ((Money.scale Rounding.HalfEven 15L 30L (usd 100001L)).Minor, (Money.scale Rounding.HalfEven 15L 30L (usd -100001L)).Minor) (50000L, -50000L) "the even one of the whole result, not of the remainder's share"
            Expect.equal (at Rounding.HalfUp 4L, at Rounding.HalfUp 6L) ((0L, 0L), (1L, -1L)) "not a half: the nearest"
            Expect.equal ((Money.scale Rounding.Down 26L 10L (usd 100L)).Minor, (Money.scale Rounding.Up 24L 10L (usd 100L)).Minor) (260L, 240L) "whole results are exact in every mode"
        testCase "a percentage in basis points: tax and discount" <| fun () ->
            Expect.equal (Money.percent 1900 Rounding.HalfUp (usd 1999L)).Minor 380L "19 % of $19.99 is $3.80 (379.81 cents)"
            Expect.equal (Money.percent 825 Rounding.HalfEven (usd 10000L)).Minor 825L "8.25 % of $100"
            Expect.equal (Money.percent 825 Rounding.Down (usd 10001L)).Minor 825L "8.25 % of $100.01, down"
            Expect.equal (Money.percent -1000 Rounding.HalfUp (usd 5000L)).Minor -500L "a discount is a negative share"
            Expect.equal (Money.times 3L (usd 1999L)).Minor 5997L "a price times a quantity"
        testCase "allocate adds up to exactly the amount, whatever the weights" <| fun () ->
            Expect.equal (minors (Money.allocate [ 1; 1; 1 ] (usd 100L))) [ 34L; 33L; 33L ] "a hundred cents in three"
            Expect.equal (minors (Money.allocate [ 70; 30 ] (usd 1000L))) [ 700L; 300L ] "70/30"
            Expect.equal (minors (Money.allocate [ 1; 1; 1 ] (usd -100L))) [ -34L; -33L; -33L ] "a negative amount"
            Expect.equal (minors (Money.allocate [ 0; 5 ] (usd 7L))) [ 0L; 7L ] "a zero weight gets nothing"
            Expect.equal (minors (Money.allocate [] (usd 7L))) [ 7L ] "no weights: not split"
            let mutable x = 12345L
            let draw (n: int) = x <- (x * 6364136223846793005L + 1442695040888963407L) &&& 0x7FFFFFFFFFFFFFFFL; int ((x >>> 33) % int64 n)
            for _ in 1 .. 300 do
                let amount = int64 (draw 2000000) - 1000000L
                let weights = [ for _ in 0 .. draw 6 -> draw 50 ] |> List.map (fun w -> w + 1)
                let parts = Money.allocate weights (usd amount)
                Expect.equal (parts |> List.sumBy (fun p -> p.Minor)) amount (sprintf "%d in %d parts adds up" amount weights.Length)
                Expect.equal parts.Length weights.Length "one part per weight"
        testCase "format is exact, grouped and the same everywhere; a float would not be" <| fun () ->
            Expect.equal (Money.format (usd 123450L)) "$1,234.50" "grouped"
            Expect.equal (Money.format (usd -300L)) "-$3.00" "negative"
            Expect.equal (Money.format (usd 5L)) "$0.05" "less than a dollar"
            Expect.equal (Money.format (usd 9007199254740993L)) "$90,071,992,547,409.93" "beyond what a double holds"
            Expect.equal (Money.format (Money.ofMinor Currency.jpy 1200L)) "¥1,200" "no decimals"
            Expect.equal (Money.format (Money.ofMinor Currency.kwd 12005L)) "KD 12.005" "three decimals"
            Expect.equal (Money.formatCode (usd 123450L)) "1,234.50 USD" "with the code"
        testCase "compact truncates, never rounds up" <| fun () ->
            Expect.equal (Money.compact (usd 84299L)) "$842" "under a thousand"
            Expect.equal (Money.compact (usd 1249999L)) "$12.4k" "thousands"
            Expect.equal (Money.compact (usd 129999999L)) "$1.2M" "millions"
            Expect.equal (Money.compact (usd -1000000L)) "-$10k" "negative, a whole thousand"
        testCase "parse reads what format writes, and refuses what is not an amount" <| fun () ->
            let mutable x = 99L
            let draw (n: int) = x <- (x * 6364136223846793005L + 1442695040888963407L) &&& 0x7FFFFFFFFFFFFFFFL; int ((x >>> 33) % int64 n)
            for _ in 1 .. 200 do
                let m = usd (int64 (draw 2000000000) - 1000000000L)
                Expect.equal (Money.parse Currency.usd (Money.format m)) (Some m) (Money.format m)
                Expect.equal (Money.parse Currency.usd (Money.formatCode m)) (Some m) (Money.formatCode m)
            Expect.equal (Money.parse Currency.usd "12") (Some (usd 1200L)) "whole"
            Expect.equal (Money.parse Currency.usd "12.5") (Some (usd 1250L)) "one decimal"
            Expect.equal (Money.parse Currency.usd "(3.00)") (Some (usd -300L)) "accountant's negative"
            Expect.equal (Money.parse Currency.jpy "¥1,200") (Some (Money.ofMinor Currency.jpy 1200L)) "yen"
            for bad in [ ""; "abc"; "1.234"; "1..2"; "$"; "12.5.1"; "1,2,x" ] do
                Expect.equal (Money.parse Currency.usd bad) None ("not an amount: " + bad)
            Expect.equal (Money.parse Currency.jpy "12.5") None "yen has no decimals"
    ]

let private rows (r: Result<string[][], string>) : string list list =
    match r with
    | Ok records -> records |> Array.map List.ofArray |> List.ofArray
    | Error e -> failwith e

let csv =
    testList "Csv" [
        testCase "records and fields: any line end, a last record without one, a blank line is no record" <| fun () ->
            Expect.equal (rows (Csv.parse "a,b,c\r\n1,2,3\r\n")) [ [ "a"; "b"; "c" ]; [ "1"; "2"; "3" ] ] "CRLF"
            Expect.equal (rows (Csv.parse "a,b\n1,2")) [ [ "a"; "b" ]; [ "1"; "2" ] ] "LF, no line end at the end"
            Expect.equal (rows (Csv.parse "a\r1\r")) [ [ "a" ]; [ "1" ] ] "CR"
            Expect.equal (rows (Csv.parse "a,b\n\n\n1,2\n")) [ [ "a"; "b" ]; [ "1"; "2" ] ] "blank lines"
            Expect.equal (rows (Csv.parse "")) [] "nothing"
            Expect.equal (rows (Csv.parse "\uFEFFx,y")) [ [ "x"; "y" ] ] "a byte order mark is not text"
        testCase "empty fields are fields" <| fun () ->
            Expect.equal (rows (Csv.parse ",\n,,")) [ [ ""; "" ]; [ ""; ""; "" ] ] "only separators"
            Expect.equal (rows (Csv.parse "a,\n\"\"")) [ [ "a"; "" ]; [ "" ] ] "a trailing separator, and a quoted empty field alone"
        testCase "quotes: a separator, a quote and a line break inside a field" <| fun () ->
            Expect.equal (rows (Csv.parse "\"a,b\",\"he said \"\"hi\"\"\",\"two\r\nlines\"")) [ [ "a,b"; "he said \"hi\""; "two\r\nlines" ] ] "all three"
            Expect.equal (rows (Csv.parse "\"x\"\ny")) [ [ "x" ]; [ "y" ] ] "a quoted field ends at the line end"
        testCase "another separator: a semicolon, a tab" <| fun () ->
            Expect.equal (rows (Csv.parseWith ';' "1,5;2\n3;4")) [ [ "1,5"; "2" ]; [ "3"; "4" ] ] "semicolon: the comma is text"
            Expect.equal (rows (Csv.parseWith '\t' "a\tb c\n1\t2")) [ [ "a"; "b c" ]; [ "1"; "2" ] ] "tab"
        testCase "what is not CSV is an error that says where" <| fun () ->
            let err (r: Result<string[][], string>) = (match r with Error e -> e | Ok _ -> "")
            Expect.stringStarts (err (Csv.parse "a,b\n1,\"open")) "2:3:" "a quote that is never closed"
            Expect.stringStarts (err (Csv.parse "a,b\"c")) "1:4:" "a quote in the middle of a field"
            Expect.stringStarts (err (Csv.parse "\"a\"b")) "1:4:" "text after the closing quote"
        testCase "a written field is quoted only where it has to be, and what is written is read back" <| fun () ->
            let records = [| [| "plain"; "a,b"; "say \"x\""; "two\nlines"; ""; " padded " |]; [| "é"; "日本"; "😀"; ";"; "\t"; "end" |] |]
            let text = Csv.write records
            Expect.equal text "plain,\"a,b\",\"say \"\"x\"\"\",\"two\nlines\",, padded \r\né,日本,😀,;,\t,end\r\n" "the text"
            Expect.equal (rows (Csv.parse text)) (records |> Array.map List.ofArray |> List.ofArray) "and back"
            Expect.equal (Csv.writeWith ';' [| [| "1,5"; "a;b" |] |]) "1,5;\"a;b\"\r\n" "the separator decides what is quoted"
        testCase "random records are read back as they were written (500)" <| fun () ->
            let alphabet = [| "a"; "b"; " "; ","; ";"; "\""; "\n"; "\r\n"; "x y"; "é"; "😀"; "" |]
            let mutable seed = 99
            let next () = (seed <- (seed * 1103515245 + 12345) &&& 0x7fffffff; (seed >>> 8))
            let mutable bad = 0
            for _ in 1 .. 500 do
                let cols = 1 + next () % 4
                let records =
                    [| for _ in 1 .. 1 + next () % 4 ->
                        [| for _ in 1 .. cols -> String.concat "" [ for _ in 1 .. next () % 5 -> alphabet.[next () % alphabet.Length] ] |] |]
                // a record whose only field is empty is a blank line when written without quotes: it is not a record
                let readable = records |> Array.filter (fun r -> not (r.Length = 1 && r.[0] = ""))
                match Csv.parse (Csv.write records) with
                | Ok back -> if back <> readable then bad <- bad + 1
                | Error _ -> bad <- bad + 1
            Expect.equal bad 0 "every record came back"
    ]

let sha =
    let ascii (s: string) = [| for c in s -> byte c |]
    let ofAscii (s: string) = Sha256.hash (ascii s) |> Sha256.toHex
    testList "Sha256" [
        testCase "the vectors of FIPS 180-4, and lengths around a block" <| fun () ->
            Expect.equal (ofAscii "") "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855" "nothing"
            Expect.equal (ofAscii "abc") "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad" "three"
            Expect.equal (ofAscii "abcdbcdecdefdefgefghfghighijhijkijkljklmklmnlmnomnopnopq") "248d6a61d20638b8e5c026930c3e6039a33ce45964ff2167f6ecedd419db06c1" "two blocks"
            Expect.equal (ofAscii (System.String('a', 64))) "ffe054fe7ae0cb6dc65c3af9b61d5209f439851db43d0ba5997337df154668eb" "a whole block"
            Expect.equal (ofAscii (System.String('a', 200))) "c2a908d98f5df987ade41b5fce213067efbcc21ef2240212a41e54b5e7c28ae5" "several"
        testCase "HMAC: the vectors of RFC 4231, a key longer than a block among them" <| fun () ->
            let mac (key: byte[]) (data: string) = Sha256.hmac key (ascii data) |> Sha256.toHex
            Expect.equal (mac (Array.create 20 0x0buy) "Hi There") "b0344c61d8db38535ca8afceaf0bf12b881dc200c9833da726e9376c2e32cff7" "case 1"
            Expect.equal (mac (ascii "Jefe") "what do ya want for nothing?") "5bdcc146bf60754e6a042426089575c75a003f089d2739839dec58b964ec3843" "case 2"
            Expect.equal (mac (Array.create 131 0xaauy) "Test Using Larger Than Block-Size Key - Hash Key First") "60e431591ee0b67f0d8a26aacbf5b77f8e0bc6213728c5140546040f0ee37f54" "case 6"
        testCase "digests are equal only when every byte and the length are" <| fun () ->
            Expect.isTrue (Sha256.equal [| 1uy; 2uy |] [| 1uy; 2uy |]) "same"
            Expect.isTrue (not (Sha256.equal [| 1uy; 2uy |] [| 1uy; 3uy |])) "a byte"
            Expect.isTrue (not (Sha256.equal [| 1uy; 2uy |] [| 1uy |])) "a length"
    ]

let base64 =
    let ascii (s: string) = [| for c in s -> byte c |]
    testList "Base64" [
        testCase "the vectors of RFC 4648, there and back" <| fun () ->
            for plain, coded in [ "", ""; "f", "Zg=="; "fo", "Zm8="; "foo", "Zm9v"; "foob", "Zm9vYg=="; "fooba", "Zm9vYmE="; "foobar", "Zm9vYmFy" ] do
                Expect.equal (Base64.encode (ascii plain)) coded plain
                Expect.equal (Base64.decode coded) (Some(ascii plain)) coded
                Expect.equal (Base64.decodeUrl (Base64.encodeUrl (ascii plain))) (Some(ascii plain)) plain
        testCase "the URL alphabet, and every byte" <| fun () ->
            Expect.equal (Base64.encodeUrl [| 0xfbuy; 0xffuy |]) "-_8" "no plus, no slash, no padding"
            let all = [| for i in 0 .. 255 -> byte i |]
            Expect.equal (Base64.decode (Base64.encode all)) (Some all) "standard"
            Expect.equal (Base64.decodeUrl (Base64.encodeUrl all)) (Some all) "url"
        testCase "what is not an encoding is refused" <| fun () ->
            for bad in [ "Zg"; "Zg="; "Z==="; "Zm9v\n"; "-_8="; "Zh==" ] do
                Expect.equal (Base64.decode bad) None bad
            for bad in [ "Zg=="; "Z"; "+/8"; "Zh" ] do
                Expect.equal (Base64.decodeUrl bad) None bad
    ]

let suites : Test list = [ numbers; json; money; csv; sha; base64 ]
