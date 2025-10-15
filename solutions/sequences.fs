module sequences
    
let MOD = 1_000_000_007L

let solve (s: string) =
    let mutable ways = 1L
    let mutable onesSum = 0L
    let mutable invSum = 0L

    for c in s do
        match c with
        | '0' ->
            invSum <- (invSum + onesSum) % MOD
        | '1' ->
            onesSum <- (onesSum + ways) % MOD
        | '?' ->
            let newWays = (ways * 2L) % MOD
            let newInv = (2L * invSum + onesSum) % MOD
            let newOnes = (2L * onesSum + ways) % MOD
            ways <- newWays
            invSum <- newInv
            onesSum <- newOnes
        | _ -> ()

    printfn $"%d{invSum % MOD}"