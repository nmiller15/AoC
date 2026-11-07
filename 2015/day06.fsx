// Advent of Code 2015 - Day 6
#load "../AoC.Lib/Input.fs"

open AoC.Lib
open System

type Light = { X: int; Y: int }

type Directive =
    | TurnOn of Light * Light
    | TurnOff of Light * Light
    | Toggle of Light * Light
    | Nothing

let parseLight (lightStr: string) =
    let light =
        lightStr.Split(",")
        |> Array.map int
        |> Array.toList

    { X = light.[0]; Y = light.[1] }

let parseLine (str: string) =
    let parts = str.Split(' ')

    match parts with
    | [| "turn"; "on"; start; "through"; finish |] -> TurnOn(parseLight start, parseLight finish)
    | [| "turn"; "off"; start; "through"; finish |] -> TurnOff(parseLight start, parseLight finish)
    | [| "toggle"; start; "through"; finish |] -> Toggle(parseLight start, parseLight finish)
    | _ -> Nothing

let apply (lights: int[,]) (directive: Directive) =
    match directive with
    | TurnOn(start, finish) ->
        for x in start.X .. finish.X do
            for y in start.Y .. finish.Y do
                lights.[x, y] <- lights.[x, y] + 1

        lights
    | TurnOff(start, finish) ->
        for x in start.X .. finish.X do
            for y in start.Y .. finish.Y do
                lights.[x, y] <- lights.[x, y] - 1 |> max 0

        lights
    | Toggle(start, finish) ->
        for x in start.X .. finish.X do
            for y in start.Y .. finish.Y do
                lights.[x, y] <- lights.[x, y] + 2

        lights
    | Nothing -> lights

let countBrightness (lights: int[,]) =
    lights |> Seq.cast<int> |> Seq.sum

let main =
    let lights = Array2D.create 1000 1000 0

    let part2 =
        Input.readLines "Inputs/day06.txt"
        |> List.map parseLine
        |> List.fold apply lights
        |> countBrightness

    printfn "Part 2: %d" part2

    ()

main
