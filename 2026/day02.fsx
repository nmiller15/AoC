// Advent of Code 2026 - Day 2
#load "../AoC.Lib/Input.fs"

open AoC.Lib

let index c =
    match c with
    | 'r' -> 1
    | 'o' -> 2
    | 'y' -> 3
    | 'g' -> 4
    | 'b' -> 5
    | 'v' -> 6
    | _ -> failwith "Invalid instruction"


let count c list =
    list
    |> List.filter (fun x -> x = c)
    |> List.length


let addCharacters c n list =
    list
    |> List.append (List.init n (fun _ -> c))


let extractChars c source target =
    addCharacters c (count c source) target


let sortForMaxDistance list =
    let extract c =
        extractChars c list

    List.Empty
    |> extract 'r'
    |> extract 'v'
    |> extract 'b'
    |> extract 'g'
    |> extract 'y'
    |> extract 'o'
    |> List.rev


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


let inputList =
    (Input.read "Inputs/day02.txt").Trim()
    |> Seq.toList
    |> fun x -> 'r' :: x


// Answers ========================================

let part1 =
    inputList
    |> List.pairwise
    |> List.fold calculate 0

printfn "Part 1: %d" part1


let part2 =
    inputList
    |> sortForMaxDistance
    |> List.pairwise
    |> List.fold calculate 0

printfn "Part 2: %d" part2
