// Advent of Code 2026 - Day 1
#load "../AoC.Lib/Input.fs"
open AoC.Lib

let parse (num: string) =
    int num

let count (counts: Map<int, int>) (num: int) =
    match counts.ContainsKey num with
    | true -> Map.add num (counts[num] + 1) counts
    | false -> Map.add num 1 counts

let solve path sortBy =
    Input.readLines path
    |> List.map parse
    |> List.fold count Map.empty
    |> Map.toList
    |> sortBy (fun x -> snd x)
    |> List.take 3
    |> List.map (fun x -> fst x)
    |> List.fold (fun acc n -> acc * n) 1

let part1 = solve "Inputs/day01.txt" List.sortByDescending
let part2 = solve "Inputs/day01.txt" List.sortBy

printfn "Part 1: %d" part1
printfn "Part 2: %d" part2
