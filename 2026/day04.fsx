// Advent of Code 2026 - Day 4
#load "../AoC.Lib/Input.fs"

open AoC.Lib
open System

// Test input
// 3, 2, 5, 4, 1, 1 = 16

let input = Input.readLines "Inputs/day04.txt"
let testInput = Input.readLines "Inputs/day04example.txt"

let findShortestPatternLength (s: string) =
    let matches length =
        let rec check i (slots: Map<int, char>) =
            if i = s.Length then
                true
            else
                let c = s[i]

                if c = '?' then
                    check (i + 1) slots
                else
                    let position = i % length

                    match Map.tryFind position slots with
                    | Some existing when existing <> c -> false
                    | Some _ -> check (i + 1) slots
                    | None -> check (i + 1) (Map.add position c slots)

        check 0 Map.empty

    let rec tryLength length =
        if length > s.Length then
            0
        elif matches length then
            length
        else
            tryLength (length + 1)

    tryLength 1

let testPart1 =
    testInput
    |> List.sumBy findShortestPatternLength

let part1 =
    input
    |> List.sumBy findShortestPatternLength

let part2 =
    input
    |> String.concat ""
    |> findShortestPatternLength
