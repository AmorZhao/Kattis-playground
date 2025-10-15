namespace helpers

open System.IO

type FastScanner(reader: StreamReader) =
    let mutable buffer = Array.zeroCreate<byte> 1
    let mutable len = 0
    let mutable pos = 0

    let isSpace (b: byte) = b = 32uy || b = 10uy || b = 13uy || b = 9uy

    do
        buffer <- Array.zeroCreate 1_000_000
        len <- reader.BaseStream.Read(buffer, 0, buffer.Length)
        pos <- 0

    member private this.ReadByte() =
        if pos >= len then
            len <- reader.BaseStream.Read(buffer, 0, buffer.Length)
            pos <- 0
        if len = 0 then -1
        else
            let b = buffer.[pos]
            pos <- pos + 1
            int b

    member this.NextInt() =
        let mutable c = this.ReadByte()
        while c <> -1 && isSpace (byte c) do
            c <- this.ReadByte()
        if c = -1 then failwith "EOF"
        let mutable sign = 1
        if c = int '-' then
            sign <- -1
            c <- this.ReadByte()
        let mutable res = 0
        while c <> -1 && not (isSpace (byte c)) do
            res <- res * 10 + (c - int '0')
            c <- this.ReadByte()
        res * sign
        