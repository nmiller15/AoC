// Advent of Code 2026 - Day 7
#load "../AoC.Lib/Input.fs"
#load "../AoC.Lib/Library.fs"

open AoC.Lib

type LinearEquation = { Coeffs: Map<string, float>; X: float; Y: float }

type Clue =
    | At of id: string * x: float * y: float
    | Offset of id: string * dx: float * dy: float * fromId: string
    | Between of id: string * firstId: string * secondId: string

let toInstructionInt m i =
    Parse.groupToStr m i
    |> fun x -> x.Trim('+') |> int

let toClue line =
    match line with
    | Parse.Regex "(\w+) is at (\d+),(\d+)" m -> At(Parse.groupToStr m 1, Parse.groupToInt m 2, Parse.groupToInt m 3)
    | Parse.Regex "(\w+) is (\S\d+),(\S\d+) from (\w+)" m ->
        Offset(Parse.groupToStr m 1, toInstructionInt m 2, toInstructionInt m 3, Parse.groupToStr m 4)
    | Parse.Regex "(\w+) is between (\w+) and (\w+)" m ->
        Between(Parse.groupToStr m 1, Parse.groupToStr m 2, Parse.groupToStr m 3)
    | _ -> failwith "Invalid input"

let toEquation clue =
    match clue with
    | At(id, x, y) ->
        { Coeffs = Map.ofList [ id, 1.0 ]; X = x; Y = y }
    | Offset(id, dx, dy, fromId) ->
        { Coeffs = Map.ofList [ id, 1.0; fromId, -1.0 ]; X = dx; Y = dy }
    | Between(id, firstId, secondId) ->
        { Coeffs = Map.ofList [ id, 2.0; firstId, -1.0; secondId, -1.0 ]
          X = 0.0
          Y = 0.0 }

let subtract factor row pivot =
    let coeffs =
        pivot.Coeffs
        |> Map.fold (fun coeffs id value ->
            let result = (Map.tryFind id coeffs |> Option.defaultValue 0.0) - factor * value
            if abs result < 1e-9 then Map.remove id coeffs else Map.add id result coeffs) row.Coeffs

    { Coeffs = coeffs; X = row.X - factor * pivot.X; Y = row.Y - factor * pivot.Y }

let solveForId (equations: LinearEquation list) targetId : (float * float) option =
    // Eliminate other locations first, so a pivot containing only the target
    // proves that its coordinates do not depend on any free locations.
    let order id = if id = targetId then 1, id else 0, id
    let mutable pivots = Map.empty

    for equation in equations do
        let mutable row = equation
        let mutable doneRow = false

        while not doneRow && not (Map.isEmpty row.Coeffs) do
            let id, coefficient = row.Coeffs |> Map.toList |> List.minBy (fst >> order)

            match Map.tryFind id pivots with
            | Some pivot -> row <- subtract coefficient row pivot
            | None ->
                let normalized =
                    { Coeffs = row.Coeffs |> Map.map (fun _ x -> x / coefficient)
                      X = row.X / coefficient
                      Y = row.Y / coefficient }

                pivots <- Map.add id normalized pivots
                doneRow <- true

        if not doneRow && (abs row.X > 1e-6 || abs row.Y > 1e-6) then
            failwith "Contradictory location clues"

    match Map.tryFind targetId pivots with
    | Some row when row.Coeffs.Count = 1 -> Some(row.X, row.Y)
    | _ -> None

let equations =
    Input.readLines "Inputs/day07.txt"
    |> List.map (toClue >> toEquation)

let solveFor id = solveForId equations id

let part1 = solveFor "SHOVEL"
let part2 = solveFor "X"
