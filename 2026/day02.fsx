// Advent of Code 2026 - Day 2
#load "../AoC.Lib/Input.fs"

open AoC.Lib
open System

let pattern = "roygbv"

let index c =
    match c with
    | 'r' -> 1
    | 'o' -> 2
    | 'y' -> 3
    | 'g' -> 4
    | 'b' -> 5
    | 'v' -> 6
    | _ -> failwith "Invalid instruction"

let calculate total (curr, next) =
    let currIndex = index curr
    let nextIndex = index next

    let distance =
        match (nextIndex - currIndex) with
        | 0 -> 6
        | x when x > 0 -> x
        | x when x < 0 -> x + 6
        | _ -> failwith "Can't get here"

    total + distance

let log c =
    printfn "%c" c
    c

let inputList =
    (Input.read "Inputs/day02.txt").Trim()
    |> Seq.toList
    |> fun x -> 'r' :: x

let part1 =
    inputList
    |> List.pairwise
    |> List.fold calculate 0

printfn "Part 1: %d" part1

