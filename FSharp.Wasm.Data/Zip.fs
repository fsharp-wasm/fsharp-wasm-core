namespace FSharp.Wasm.Data

open System.Text

/// A member of a ZIP archive as its central directory describes it.
type ZipEntry =
    { Name: string
      /// 0 stored, 8 deflated
      Method: int
      Encrypted: bool
      Crc: uint32
      Packed: int
      Size: int
      /// where its local header is
      Header: int }

/// A ZIP archive held in memory (the container of DOCX, XLSX, EPUB …).  Read: its central directory, and a member unpacked and checked against its CRC (ZIP64 and encryption are not read).
/// Written: the members stored, not compressed, so the same content is the same bytes in every host.
module Zip =

    let private u16 (d: byte[]) (at: int) = int d.[at] ||| (int d.[at + 1] <<< 8)
    /// negative when it does not fit an int (a ZIP64 marker, or an archive of 2 GB and more)
    let private i32 (d: byte[]) (at: int) = u16 d at ||| (u16 d (at + 2) <<< 16)
    let private signature (d: byte[]) (at: int) (third: byte) (fourth: byte) =
        at >= 0 && at + 4 <= d.Length && d.[at] = 0x50uy && d.[at + 1] = 0x4Buy && d.[at + 2] = third && d.[at + 3] = fourth

    let private table : uint32[] =
        Array.init 256 (fun n ->
            let mutable c = uint32 n
            for _ in 1 .. 8 do c <- if c &&& 1u <> 0u then 0xEDB88320u ^^^ (c >>> 1) else c >>> 1
            c)

    /// CRC-32 as ZIP and PNG use it.
    let crc32 (data: byte[]) : uint32 =
        let mutable c = 0xFFFFFFFFu
        for i in 0 .. data.Length - 1 do
            c <- table.[int ((c ^^^ uint32 data.[i]) &&& 0xFFu)] ^^^ (c >>> 8)
        c ^^^ 0xFFFFFFFFu

    /// The members of an archive, in the order of its directory.
    let entries (data: byte[]) : Result<ZipEntry list, string> =
        // the end of the directory is at the end of the file, before a comment of at most 65535 bytes
        let mutable at = data.Length - 22
        let lowest = max 0 (data.Length - 22 - 65535)
        while at >= lowest && not (signature data at 5uy 6uy) do at <- at - 1
        if at < lowest then Error "not a ZIP archive"
        else
            let count = u16 data (at + 10)
            let mutable next = i32 data (at + 16)
            let found = ResizeArray<ZipEntry>()
            let mutable problem = if count = 0xFFFF || next < 0 then "a ZIP64 archive is not read" else ""
            while problem = "" && found.Count < count do
                if next > data.Length - 46 || not (signature data next 1uy 2uy) then problem <- "the directory of the archive is damaged"
                else
                    let named = u16 data (next + 28)
                    let packed = i32 data (next + 20)
                    let size = i32 data (next + 24)
                    let header = i32 data (next + 42)
                    if next + 46 + named > data.Length then problem <- "the directory of the archive is damaged"
                    elif packed < 0 || size < 0 || header < 0 then problem <- "a ZIP64 archive is not read"
                    else
                        found.Add
                            { Name = Encoding.UTF8.GetString(data, next + 46, named)
                              Method = u16 data (next + 10)
                              Encrypted = u16 data (next + 8) &&& 1 = 1
                              Crc = uint32 (i32 data (next + 16))
                              Packed = packed
                              Size = size
                              Header = header }
                        next <- next + 46 + named + u16 data (next + 30) + u16 data (next + 32)
            if problem = "" then Ok(List.ofSeq found) else Error problem

    /// The content of a member, at most `limit` bytes of it.
    let read (limit: int) (data: byte[]) (entry: ZipEntry) : Result<byte[], string> =
        let fail (why: string) = Error(entry.Name + ": " + why)
        if entry.Encrypted then fail "is encrypted"
        elif entry.Size > limit then fail "is too large"
        elif entry.Header > data.Length - 30 || not (signature data entry.Header 3uy 4uy) then fail "is not where the directory says"
        else
            let start = entry.Header + 30 + u16 data (entry.Header + 26) + u16 data (entry.Header + 28)
            if start > data.Length || entry.Packed > data.Length - start then fail "is cut off"
            else
                let content =
                    match entry.Method with
                    | 0 ->
                        let out = Array.zeroCreate<byte> entry.Packed
                        Array.blit data start out 0 entry.Packed
                        Ok out
                    | 8 -> Inflate.inflate entry.Size data start entry.Packed
                    | other -> Error("is packed with method " + string other)
                match content with
                | Error e -> fail e
                | Ok bytes when bytes.Length <> entry.Size || crc32 bytes <> entry.Crc -> fail "does not check against its CRC"
                | Ok bytes -> Ok bytes

    let private put16 (out: ResizeArray<byte>) (v: int) =
        out.Add(byte (v &&& 0xFF))
        out.Add(byte ((v >>> 8) &&& 0xFF))

    let private put32 (out: ResizeArray<byte>) (v: uint32) =
        put16 out (int (v &&& 0xFFFFu))
        put16 out (int (v >>> 16))

    let private append (out: ResizeArray<byte>) (bytes: byte[]) =
        for b in bytes do out.Add b

    /// An archive of the members (name, content), in their order, dated 1980-01-01.
    let write (members: (string * byte[]) list) : byte[] =
        let out = ResizeArray<byte>()
        let central = ResizeArray<byte>()
        let mutable count = 0
        for name, content in members do
            let named = Encoding.UTF8.GetBytes(name: string)
            let crc = crc32 content
            let header = out.Count
            /// what the local header and the directory say alike
            let describe (into: ResizeArray<byte>) =
                put16 into 20           // version needed
                put16 into 0x0800       // names are UTF-8
                put16 into 0            // stored
                put16 into 0            // time
                put16 into 0x21         // date
                put32 into crc
                put32 into (uint32 content.Length)
                put32 into (uint32 content.Length)
                put16 into named.Length
                put16 into 0            // extra
            put32 out 0x04034b50u
            describe out
            append out named
            append out content
            put32 central 0x02014b50u
            put16 central 20
            describe central
            put16 central 0             // comment
            put16 central 0             // disk
            put16 central 0             // internal attributes
            put32 central 0u            // external attributes
            put32 central (uint32 header)
            append central named
            count <- count + 1
        let start = out.Count
        append out (central.ToArray())
        put32 out 0x06054b50u
        put16 out 0
        put16 out 0
        put16 out count
        put16 out count
        put32 out (uint32 central.Count)
        put32 out (uint32 start)
        put16 out 0
        out.ToArray()
