/// A picture as a PDF holds it: JPEG and PNG, as far as can be with their own packed bytes.
namespace FSharp.Wasm.Documents

open System
open System.Text
open FSharp.Wasm.Data

/// The image of a file: its size in pixels, the entries of its dictionary that say what its bytes are, the bytes, and the coverage of its pixels where it has one.
type internal PdfImage =
    { Width: int
      Height: int
      Colour: string
      Filter: string
      Parms: string
      Data: byte[]
      Alpha: byte[] voption }

module internal PdfImage =

    let private int16At (b: byte[]) (at: int) = (int b.[at] <<< 8) ||| int b.[at + 1]
    let private int32At (b: byte[]) (at: int) = (int16At b at <<< 16) ||| int16At b (at + 2)

    let private device (channels: int) = if channels = 1 then "/DeviceGray" else "/DeviceRGB"

    /// The first frame header of a JPEG says its size and how many colours a pixel has; CMYK is left out, its meaning differs by who wrote it.
    let private jpeg (b: byte[]) : PdfImage voption =
        let rec frame (at: int) =
            if at + 9 >= b.Length || b.[at] <> 0xFFuy then ValueNone
            else
                let marker = int b.[at + 1]
                if marker = 0xFF then frame (at + 1)
                elif marker >= 0xC0 && marker <= 0xCF && marker <> 0xC4 && marker <> 0xC8 && marker <> 0xCC then
                    match int b.[at + 9] with
                    | 1
                    | 3 as channels ->
                        ValueSome
                            { Width = int16At b (at + 7); Height = int16At b (at + 5); Colour = "/ColorSpace " + device channels + " /BitsPerComponent 8"
                              Filter = "/DCTDecode"; Parms = "null"; Data = b; Alpha = ValueNone }
                    | _ -> ValueNone
                elif marker = 0x01 || (marker >= 0xD0 && marker <= 0xD9) then frame (at + 2)
                else frame (at + 2 + int16At b (at + 2))
        frame 2

    let private hexDigits = "0123456789ABCDEF"

    let private hex (b: byte[]) =
        let out = StringBuilder()
        for v in b do out.Append(hexDigits.[int v >>> 4]).Append(hexDigits.[int v &&& 15]) |> ignore
        out.ToString()

    /// Grey, colour and palette pictures keep their packed rows, which PDF reads with the predictors of PNG; with an alpha channel the rows are unpacked and the coverage is told apart.
    let private png (b: byte[]) : PdfImage voption =
        let mutable at = 8
        let mutable header = -1
        let mutable palette : byte[] = [||]
        let packed = ResizeArray<byte>()
        while at + 8 <= b.Length do
            let length = int32At b at
            let kind = String([| for i in 4 .. 7 -> char b.[at + i] |])
            if length < 0 || at + 12 + length > b.Length then at <- b.Length
            else
                let body = at + 8
                match kind with
                | "IHDR" -> header <- body
                | "PLTE" -> palette <- Array.sub b body length
                | "IDAT" -> for i in body .. body + length - 1 do packed.Add b.[i]
                | _ -> ()
                at <- at + 12 + length
        if header < 0 || packed.Count = 0 || b.[header + 12] <> 0uy then ValueNone
        else
            let width, height = int32At b header, int32At b (header + 4)
            let depth, kind = int b.[header + 8], int b.[header + 9]
            let kept (colour: string) (channels: int) =
                ValueSome
                    { Width = width; Height = height; Colour = colour + " /BitsPerComponent " + string depth; Filter = "/FlateDecode"
                      Parms = "<< /Predictor 15 /Colors " + string channels + " /BitsPerComponent " + string depth + " /Columns " + string width + " >>"
                      Data = packed.ToArray(); Alpha = ValueNone }
            if width <= 0 || height <= 0 then ValueNone
            else
                match kind with
                | 0 -> kept "/ColorSpace /DeviceGray" 1
                | 2 -> kept "/ColorSpace /DeviceRGB" 3
                | 3 when palette.Length >= 3 ->
                    kept ("/ColorSpace [/Indexed /DeviceRGB " + string (palette.Length / 3 - 1) + " <" + hex palette + ">]") 1
                | (4 | 6) when depth = 8 ->
                    let channels = if kind = 4 then 2 else 4
                    match Filters.apply "FlateDecode" Map.empty (packed.ToArray()) with
                    | Ok rows when rows.Length >= height * (width * channels + 1) ->
                        let pixels = Filters.unpredict width channels 8 rows
                        let colours = channels - 1
                        let colour : byte[] = Array.zeroCreate (width * height * colours)
                        let alpha : byte[] = Array.zeroCreate (width * height)
                        for i in 0 .. width * height - 1 do
                            for c in 0 .. colours - 1 do colour.[i * colours + c] <- pixels.[i * channels + c]
                            alpha.[i] <- pixels.[i * channels + colours]
                        ValueSome
                            { Width = width; Height = height; Colour = "/ColorSpace " + device colours + " /BitsPerComponent 8"; Filter = ""; Parms = ""
                              Data = colour; Alpha = ValueSome alpha }
                    | _ -> ValueNone
                | _ -> ValueNone

    /// The picture of a file, or nothing for a form that is not taken.
    let read (b: byte[]) : PdfImage voption =
        if b.Length > 24 && b.[0] = 0x89uy && b.[1] = 0x50uy && b.[2] = 0x4Euy && b.[3] = 0x47uy then png b
        elif b.Length > 10 && b.[0] = 0xFFuy && b.[1] = 0xD8uy then jpeg b
        else ValueNone

    /// Bytes as ASCII85, so that a file stays text; lines of 80.
    let private ascii85 (data: byte[]) : string =
        let out = StringBuilder()
        let digits : char[] = Array.zeroCreate 5
        let mutable column = 0
        let put (c: char) =
            out.Append(c) |> ignore
            column <- column + 1
            if column = 80 then
                out.Append('\n') |> ignore
                column <- 0
        let mutable i = 0
        while i < data.Length do
            let count = min 4 (data.Length - i)
            let mutable value = 0u
            for k in 0 .. 3 do value <- value * 256u + (if k < count then uint32 data.[i + k] else 0u)
            if value = 0u && count = 4 then put 'z'
            else
                for k in 4 .. -1 .. 0 do
                    digits.[k] <- char (33 + int (value % 85u))
                    value <- value / 85u
                for k in 0 .. count do put digits.[k]
            i <- i + 4
        out.Append("~>").ToString()

    let private stream (dictionary: string) (data: byte[]) (filter: string) (parms: string) =
        let text = ascii85 data
        let filters = if filter = "" then "/ASCII85Decode" else "[/ASCII85Decode " + filter + "]"
        let parms = if filter = "" || parms = "null" then "" else " /DecodeParms [null " + parms + "]"
        "<< /Type /XObject /Subtype /Image " + dictionary + " /Filter " + filters + parms + " /Length " + string text.Length + " >>\nstream\n" + text + "\nendstream"

    /// The objects of the picture, the first of them numbered `number`: the image, and behind it its coverage where it has one.
    let objects (number: int) (image: PdfImage) : string list =
        let size = "/Width " + string image.Width + " /Height " + string image.Height + " "
        match image.Alpha with
        | ValueNone -> [ stream (size + image.Colour) image.Data image.Filter image.Parms ]
        | ValueSome alpha ->
            [ stream (size + image.Colour + " /SMask " + string (number + 1) + " 0 R") image.Data image.Filter image.Parms
              stream (size + "/ColorSpace /DeviceGray /BitsPerComponent 8") alpha "" "" ]
