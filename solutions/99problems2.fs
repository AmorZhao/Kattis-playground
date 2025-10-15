module NinetyNineProblems2

open System
open System.IO
open System.Collections.Generic
open helpers

let spec_console = Console.OpenStandardInput()
let fastScanner = FastScanner(new StreamReader(spec_console))

let inline readInt() = fastScanner.NextInt()

let solve () =    
    let n = readInt()
    let q = readInt()
    let difficulties = [| for _ in 1..n -> readInt() |]
    let sorted = difficulties |> Array.sort
    let counts = SortedDictionary<int, int>()
    for d in sorted do
        if counts.ContainsKey d then counts.[d] <- counts.[d] + 1
        else counts.[d] <- 1

    let upperBound (arr: int[]) (x: int) =
        let mutable lo, hi = 0, arr.Length
        while lo < hi do
            let mid = (lo + hi) / 2
            if arr.[mid] > x then hi <- mid
            else lo <- mid + 1
        lo

    let lowerBound (arr: int[]) (x: int) =
        let mutable lo, hi = 0, arr.Length
        while lo < hi do
            let mid = (lo + hi) / 2
            if arr.[mid] <= x then lo <- mid + 1
            else hi <- mid
        lo - 1

    let sb = System.Text.StringBuilder()
    for _ in 1..q do
        let t = readInt ()
        let x = readInt ()
        
        if t = 1 then
            let pos = upperBound sorted x
            let mutable res = -1
            let mutable found = false
            let mutable i = pos
            while i < sorted.Length && not found do
                let k = sorted.[i]
                if counts.ContainsKey k && counts.[k] > 0 then
                    res <- k
                    found <- true
                    counts.[k] <- counts.[k] - 1
                    if counts.[k] = 0 then counts.Remove k |> ignore
                i <- i + 1
            sb.AppendLine(string res) |> ignore
        else
            let pos = lowerBound sorted x
            let mutable res = -1
            let mutable found = false
            let mutable i = pos
            while i >= 0 && not found do
                let k = sorted.[i]
                if counts.ContainsKey k && counts.[k] > 0 then
                    res <- k
                    found <- true
                    counts.[k] <- counts.[k] - 1
                    if counts.[k] = 0 then counts.Remove k |> ignore
                i <- i - 1
            sb.AppendLine(string res) |> ignore

    stdout.Write(sb.ToString())
