namespace AoC.Lib

module Parse =
    let split (c: char) (x: string) =
        x.Trim().Split(c) |> Array.toList

module Debug =
    let log x =
        printfn "%A" x
        x
