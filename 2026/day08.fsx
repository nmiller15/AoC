// Advent of Code 2026 - Day 8
#load "../AoC.Lib/Input.fs"
#load "../AoC.Lib/Library.fs"

open AoC.Lib

type PassPasswordWordParameters = { Seed: string; Start: int64; Length: int }

let parse (input: string) =
    let lines = input |> fun x -> x.Split('\n')

    {
        Seed =
            lines[0].Split(':')[1]
            |> fun x -> x.TrimStart()
        Start = int64 (lines[1].Split(':')[1])
        Length = int (lines[2].Split(':')[1])
    }

let isqrt (n: int64) : int64 =
    if n < 2L then
        n
    else
        let rec loop x =
            let next = (x + n / x) / 2L
            if next >= x then x else loop next

        let initial = int64 (sqrt (float n)) + 1L
        loop initial

let getPrevIndex (seedLen: int64) (index: int64) : int64 =
    let d = index - seedLen
    let stepN = (isqrt (8L * d - 1L) + 1L) / 2L

    seedLen - index
    + (stepN * (stepN + 3L)) / 2L


let generatePassword parameters =
    let resolveChar (seed: string) (startIndex: int64) : char =
        let seedLen = int64 seed.Length

        let rec trace idx =
            if idx <= seedLen then
                seed[int (idx - 1L)]
            else
                trace (getPrevIndex seedLen idx)

        trace startIndex

    [| 0L .. int64 (parameters.Length - 1) |]
    |> Array.map (fun offset -> resolveChar parameters.Seed (int64 parameters.Start + offset))
    |> System.String

// Your code here
let part1 =
    Input.read "Inputs/day08.txt"
    |> parse
    |> generatePassword

let part2 =
    Input.read "Inputs/day08.txt"
    |> parse
    |> fun x -> { x with Start = x.Start + 100_000_000_000_000L }
    |> generatePassword
