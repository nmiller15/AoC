namespace AoC.Lib

module Parse =
    open System.Text.RegularExpressions

    let split (c: char) (x: string) =
        x.Trim().Split(c) |> Array.toList

    let (|Regex|_|) regex str =
        let m = System.Text.RegularExpressions.Regex(regex).Match(str)
        if m.Success then Some m else None

    let groupToStr (m: Match) (i: int) =
        string m.Groups[i]

    let groupToInt (m: Match) (i: int) =
        int (string m.Groups[i])

module Debug =
    let log x =
        printfn "%A" x
        x
