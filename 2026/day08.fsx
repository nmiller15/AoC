// Advent of Code 2026 - Day 8
#load "../AoC.Lib/Input.fs"
#load "../AoC.Lib/Library.fs"

open AoC.Lib

type PassPasswordWordParameters = { Seed: string; Start: int; Length: int }

let parse (input: string) =
    let lines = input |> fun x -> x.Split('\n')

    {
        Seed =
            lines[0].Split(':')[1]
            |> fun x -> x.TrimStart()
        Start = int (lines[1].Split(':')[1])
        Length = int (lines[2].Split(':')[1])
    }

let generatePassword parameters =
    let rec step i v =
        Debug.log v |> ignore

        if
            v |> String.length
            >= parameters.Start + parameters.Length - 1
        then
            v.Substring(parameters.Start - 1, parameters.Length)
        else
            v.Substring(i, i + 1)
            |> fun x ->
                x
                |> Seq.rev
                |> Seq.toArray
                |> System.String
            |> fun x -> step (i + 1) $"{v}{x}"

    step 0 parameters.Seed

// Your code here
let part1 =
    Input.read "Inputs/day08.txt"
    |> parse
    |> generatePassword

