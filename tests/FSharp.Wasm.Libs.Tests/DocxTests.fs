/// The tests of DEFLATE, ZIP and XML of FSharp.Wasm.Data and of the Word reader of FSharp.Wasm.Docx.  The bytes were written by zlib and Python's zipfile.
module FSharp.Wasm.Libs.DocxTests

open System.Text
open Wasmecto
open FSharp.Wasm.Data
open FSharp.Wasm.Edit
open FSharp.Wasm.Docx

let private bytes (hex: string) : byte[] =
    let digit (c: char) = if c <= '9' then int c - int '0' else int c - int 'a' + 10
    Array.init (hex.Length / 2) (fun i -> byte (digit hex.[2 * i] * 16 + digit hex.[2 * i + 1]))

let private stored =
    "011000efff73746f7265642c206173206974206973"

let private fixedCodes =
    "4b4c4a4e842185c4bc1405309d9e98990700"

let private dynamicCodes =
    "85555b6ec34008fce7147b959ea2dfa4b294484e6ad5fde9ed63efdac0f07015c5daf52e030303e6f639dd3ed6757adee63f585375f0f5fd5c1ef3f4d36899f9d548f6ebfdb134de7e7df1\
     7b9f1a1e5990fe2298ee361d7447e98b60d3df466c3660fec462b09eee200a1922b46b713a28cb3663a10f1a847c008a232c1d84ec36561865e478e0c91eaf89750183b1415af1a250deff\
     2135a154c49d1c9a9795b85860aa85ca9698a4b8458aaaaa8adac8bf2544a29338b106e46db2e4f02941afef4432e2a33f3c3a1fd64e62817d59ceba15b9ba34fcaace0f3516c2a8fa2f6f\
     7dd4b9da92f19c8846bc6110a17e3285aed87216009b7170267ed0c73e721d877ccc1c33d4481b30d46ae8f0d480abb299a8a46110d497cc25685672e17250b7649ae270c5f4d3e5942ccb\
     914b401bedaa41ab338e801029e592f3907892a825555fb817e7fc2531544be295ff4fac1929944fb5a423ed28a92739a306aa6f907ab223b93fde"

let private document =
    "504b03041400000008000000215c047249354b0100000a03000011000000776f72642f646f63756d656e742e786d6c8d52cb4ec33010fc15cb483dc64e857a489b541ce004a8a2fc80eb6c\
     124b7ec97693f6ef71d2a4850285cbae573bb333f67ab53e28895a705e189de334a1785dacbaac347caf400714dbda675d8e9b106c4688e70d28e6136341c75e659c622196ae269d71a575\
     8683f742d74a9239a50ba298d0781a93de7f1ba40477c69b2a24dc2862aa4a701846457a4a879392b8f7b433e5b1cf76081bd727b30f5268786e25eab296c91c534c8a15390386305c23f3\
     9671c8b175e0c1b5808b8d64ba878681e04eb4b3c22de6b611167da17659b4dfbfd81bd3356c0373213a12e56868c4b893a9ddc9e258fda221347a618e3737641e75f983c884800a1c680e\
     9f21d3945bc268c6945da2c06a244272255f823cf3e3f91d0ea1a88d861e30d597d71cd142fb3f455fa14bae9731f0febd94399d2f12f4808ec01c9add1dd2a705a5cb1f164ca6bf442e1f\
     bdf800504b03041400000008000000215c5cf1c37d53000000ab0000001c000000776f72642f5f72656c732f646f63756d656e742e786d6c2e72656c73b3094acd492cc9cccf2bcec82c28\
     b6b341e62a78a6d82a252b29845416a4da2a55e827e7e7e6a6e695140345128bd2534b80925011bd8adc1c257d2cba533175bb5694a4e6a5a4a6609a02938199a68fea3600504b03041400\
     000008000000215c56933205eb000000be01000011000000776f72642f636f6d6d656e74732e786d6c858eb96ec33010447f85606f7129052e084986dda570aa54e9186a6509100f2c192b\
     f9fb50442ec001dc0c66afd9d7aeca786bd1a5c8deede2a25a3b3ea5149410d14c6875ac7c409767a327ab532ee922564f43206f30c6d95dec226a80bdb07a76fc3b463edc04d9d9908f7e\
     4c55fe29fc38ce064b543e97509c5d78dffe30b155cd43c78167a3dfd2e4a9e347e7b672d0093b5e43bddf41b303f92c4135a0005e4a40601940054dfa31071c6569d226690354316893ef\
     036144ba22ef9fb44596266483fea85a91f7fa4da96828fa0575cb27fff29dfceb3f04a7fa2e41c3ce9acc74b8f3fcd7c7fe13504b03041400000008000000215cdfadfdee440000009100\
     000019000000776f72642f636f6d6d656e7473457874656e6465642e786d6cb3293734b54acecfcd4dcd2b2976adb0b341e2bb56288078058945899e29b64a8e864a607e4a7e5eaaad92a1\
     923e3ec54e464a48fc80c422a01274230c4046e8a3390000504b010214031400000008000000215c047249354b0100000a030000110000000000000000000000800100000000776f72642f\
     646f63756d656e742e786d6c504b010214031400000008000000215c5cf1c37d53000000ab0000001c000000000000000000000080017a010000776f72642f5f72656c732f646f63756d65\
     6e742e786d6c2e72656c73504b010214031400000008000000215c56933205eb000000be010000110000000000000000000000800107020000776f72642f636f6d6d656e74732e786d6c50\
     4b010214031400000008000000215cdfadfdee4400000091000000190000000000000000000000800121030000776f72642f636f6d6d656e7473457874656e6465642e786d6c504b050600\
     000000040004000f0100009c0300000000"

/// the text `dynamicCodes` was made of
let private words () =
    let words = [| "plan "; "compiler "; "ship "; "the "; "a "; "WebAssembly "; "\n" |]
    let text = StringBuilder()
    let mutable seed = 7
    for _ in 1 .. 400 do
        seed <- (seed * 1103515245 + 12345) &&& 0x7fffffff
        text.Append(words.[(seed >>> 8) % words.Length]) |> ignore
    text.ToString()

let private unpack (hex: string) =
    let data = bytes hex
    match Inflate.inflate 100000 data 0 data.Length with
    | Ok out -> Encoding.UTF8.GetString out
    | Error e -> "ERROR " + e

let private failed (r: Result<'a, string>) =
    match r with
    | Error _ -> true
    | Ok _ -> false

let private read (data: byte[]) =
    match Docx.read data with
    | Ok d -> d
    | Error e -> { Lines = [| "ERROR " + e |]; Remarks = [] }

let private xml (source: string) =
    match Xml.parse source with
    | Ok root -> Xml.name root + ":" + Xml.text root
    | Error e -> "ERROR " + e

let suites : Test list =
    [ testList "Data.Inflate" [
          testCase "stored, fixed and dynamic blocks" <| fun () ->
              Expect.equal (unpack stored) "stored, as it is" "stored"
              Expect.equal (unpack fixedCodes) "abcabcabcabc and abc again" "fixed codes"
              Expect.equal (unpack dynamicCodes) (words ()) "dynamic codes"
          testCase "data that is cut off or damaged is an error, never a crash" <| fun () ->
              let data = bytes dynamicCodes
              let mutable wrong = 0
              for length in 0 .. data.Length - 1 do
                  if not (failed (Inflate.inflate 100000 data 0 length)) then wrong <- wrong + 1
              Expect.equal wrong 0 "every prefix is an error"
              // every byte turned over once: whatever comes of it, it comes back as a value
              let mutable answered = 0
              for i in 0 .. data.Length - 1 do
                  let damaged = Array.init data.Length (fun k -> if k = i then data.[k] ^^^ 0x5Auy else data.[k])
                  match Inflate.inflate 100000 damaged 0 damaged.Length with
                  | Ok _
                  | Error _ -> answered <- answered + 1
              Expect.equal answered data.Length "every damaged stream is answered"
          testCase "no more than it may be" <| fun () ->
              Expect.isTrue (failed (Inflate.inflate 100 (bytes dynamicCodes) 0 (bytes dynamicCodes).Length)) "the limit"
      ]
      testList "Data.Zip" [
          testCase "the members and their content, checked" <| fun () ->
              let data = bytes document
              match Zip.entries data with
              | Error e -> Expect.equal e "" "an archive"
              | Ok entries ->
                  Expect.equal (entries |> List.map (fun e -> e.Name)) [ "word/document.xml"; "word/_rels/document.xml.rels"; "word/comments.xml"; "word/commentsExtended.xml" ] "the members"
                  let first = entries.Head
                  Expect.isFalse (failed (Zip.read 100000 data first)) "read"
                  Expect.isTrue (failed (Zip.read 10 data first)) "too large"
                  Expect.isTrue (failed (Zip.read 100000 data { first with Crc = first.Crc + 1u })) "wrong CRC"
                  Expect.isTrue (failed (Zip.read 100000 data { first with Header = 2147483640 })) "header outside"
          testCase "what is no archive is said to be none" <| fun () ->
              Expect.isTrue (failed (Zip.entries [||])) "empty"
              Expect.isTrue (failed (Zip.entries (Encoding.UTF8.GetBytes "a text that is long enough to hold the end of a directory"))) "text"
      ]
      testList "Data.Xml" [
          testCase "elements, attributes, references, CDATA; what is around is passed over" <| fun () ->
              let source = "<?xml version=\"1.0\"?><!DOCTYPE a [<!ENTITY x \"y\">]><!-- c --><a k='1 &amp; 2'><b>x &lt;y&gt; &#65;&#x42; &x; </b><![CDATA[<raw>]]><c/></a>\n"
              Expect.equal (xml source) "a:x <y> AB &x; <raw>" "text"
              Expect.equal (Xml.parse source |> Result.toOption |> Option.bind (Xml.attribute "k")) (Some "1 & 2") "attribute"
          testCase "what is not well formed is an error" <| fun () ->
              for source in [ ""; "<a>"; "<a></b>"; "<a k=1/>"; "<a/><b/>"; "text<a/>"; "<a><!-- </a>"; "<" ] do
                  Expect.equal (xml source |> fun t -> t.StartsWith "ERROR") true source
              Expect.isTrue ((xml (String.replicate 300 "<a>")).StartsWith "ERROR") "too deep"
      ]
      testList "Data.Dates" [
          testCase "a time of ISO 8601 and back" <| fun () ->
              Expect.equal (Dates.parse "1970-01-01T00:00:00Z") (ValueSome 0L) "the epoch"
              Expect.equal (Dates.parse "2026-03-01T10:30:00.123+01:00" |> ValueOption.map Dates.stamp) (ValueSome "2026-03-01 09:30") "with a zone"
              Expect.equal (Dates.parse "2024-02-29T23:59" |> ValueOption.map Dates.stamp) (ValueSome "2024-02-29 23:59") "a leap day"
              for wrong in [ ""; "2026-03-01"; "2026-13-01T00:00Z"; "2026-03-01T10:30:00X" ] do
                  Expect.equal (Dates.parse wrong) ValueNone wrong
      ]
      testList "Docx" [
          testCase "a document as Markdown: a heading, emphasis, tracked changes, what would be read as a list escaped" <| fun () ->
              let d = read (bytes document)
              Expect.equal (List.ofArray d.Lines) [ "# Plan"; ""; "Ship **in March** & tag it. New."; ""; "2026\\. A year \U0001F600" ] "lines"
          testCase "a comment with its passage, its reply and that it is done" <| fun () ->
              let d = read (bytes document)
              Expect.equal d.Remarks.Length 1 "one thread"
              let r = d.Remarks.Head
              Expect.equal (r.Note.Author, r.Note.Body, r.Done) ("Ann", "Name the day.", true) "the comment"
              Expect.equal (r.Replies |> List.map (fun n -> n.Author, n.Body)) [ "Bob", "3 March?" ] "the reply"
              Expect.equal (Lines.between d.Lines r.From r.To) "in March" "its passage"
              Expect.equal (Dates.stamp r.Note.Created) "2026-03-01 10:30" "its time"
          testCase "what is no document is an error" <| fun () ->
              Expect.isTrue (failed (Docx.read [||])) "empty"
              let data = bytes document
              // bytes turned over here and there: every answer is a value
              let mutable tried = 0
              let mutable answered = 0
              for i in 0 .. 7 .. data.Length - 1 do
                  let damaged = Array.init data.Length (fun k -> if k = i then data.[k] ^^^ 0xFFuy else data.[k])
                  tried <- tried + 1
                  match Docx.read damaged with
                  | Ok _
                  | Error _ -> answered <- answered + 1
              Expect.equal answered tried "every damaged file"
      ] ]
