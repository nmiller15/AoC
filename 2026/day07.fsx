// Advent of Code 2026 - Day 7
#load "../AoC.Lib/Input.fs"
#load "../AoC.Lib/Library.fs"

open AoC.Lib

let getId line =
    line |> Parse.split ' ' |> List.head

let toInstructionInt m (i: int) =
    Parse.groupToStr m i
    |> fun (x: string) -> x.TrimStart '+' |> int

let between p1 p2 =
    List.sortDescending [ p1; p2 ]
    |> fun x -> x[0] - ((x[0] - x[1]) / 2)

let rec follow id (map: Map<string, string>) =
    let line = map[id]

    match line with
    | Parse.Regex "(\w+) is at (\d+),(\d+)" m -> Parse.groupToInt m 2, Parse.groupToInt m 3
    | Parse.Regex "(\w+) is (\S\d+),(\S\d+) from (\w+)" m ->
        let fromPoint = follow (Parse.groupToStr m 4) map
        let x, y = toInstructionInt m 2, toInstructionInt m 3
        ((fst fromPoint) + x, (snd fromPoint) + y)
    | Parse.Regex "(\w+) is between (\w+) and (\w+)" m ->
        let point1, point2 =
            follow (Parse.groupToStr m 2) map, follow (Parse.groupToStr m 3) map

        (between (fst point1) (fst point2)), (between (snd point1) (snd point2))
    | _ -> failwith "Invalid input"

let input =
    Input.readLines "Inputs/day07.txt"
    |> List.map (fun l -> getId l, l)
    |> Map.ofList
    |> follow "SHOVEL"

