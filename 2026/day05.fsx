// Advent of Code 2026 - Day 5
#load "../AoC.Lib/Input.fs"

open AoC.Lib
open System.Text.RegularExpressions
open System

type tree<'a> = Node of 'a * list<tree<'a>>

let parseTreeDepth3 (str: string) =
    let buttons = (str.Trim()).Split ' ' |> Array.toList

    let rec buildTree (str: string) (depth: int) =
        if depth = 3 then
            Node(str, List.empty)
        else
            Node(
                str,
                buttons
                |> List.map (fun b -> buildTree b (depth + 1))
            )

    Node(
        String.Empty,
        buttons
        |> List.map (fun b -> buildTree b 1)
    )

let (|ParseRegex|_|) regex str =
    let m = Regex(regex).Match(str)
    if m.Success then Some m else None

let apply (prev: int) (btn: string) =
    match btn with
    | ParseRegex "\[(\d)\]" m ->
        String.concat "" [ (string prev); (m.Groups[1].Value) ]
        |> int
    | ParseRegex "\[\*(\d)\]" m ->
        m.Groups[1].Value
        |> int
        |> fun x -> x * prev
    | ParseRegex "\[\/(\d)\]" m ->
        m.Groups[1].Value
        |> int
        |> fun x -> prev / x
    | ParseRegex "\[(\d)->(\d)\]" m ->
        prev
        |> string
        |> fun x ->
            x.Replace(m.Groups[1].Value, m.Groups[2].Value)
            |> int
    | ParseRegex "\[oct\]" _ -> Convert.ToString(prev, 8) |> int
    | ParseRegex "\[bksp\]" _ ->
        prev
        |> string
        |> fun x ->
            x.Substring(0, x.Length - 1)
            |> fun x -> if x.Length = 0 then 0 else (int x)
    | "" -> prev
    | _ -> failwith "invalid button"


let findSumOfAllPossibleThreeButtonResults node =
    let rec calc (stack: (int * tree<string>) list) (set: int Set) =
        let value, node = List.head stack
        let (Node(btn, trees)) = node

        let newValue = apply value btn

        if List.isEmpty trees && stack.Tail.IsEmpty then
            set.Add newValue
        else if List.isEmpty trees then
            calc stack.Tail (set.Add newValue)
        else
            let newStack =
                trees
                |> List.map (fun x -> (newValue, x))
                |> fun x -> stack.Tail @ x

            calc newStack set

    calc [ (0, node) ] Set.empty
    |> Set.toList
    |> List.sum

let findSumOfAllPossibleResults (buttons: string list) : int =
    let isTooLong n =
        (string n).Length > 4

    let children n =
        buttons |> List.map (fun x -> (n, x))

    let rec calculate (stack: (int * string) list) (set: int Set) =
        let (node, stack') = ((List.head stack), (List.tail stack))
        let (current, btn) = node
        let n = apply current btn

        if List.isEmpty stack' then
            if isTooLong n then set else (Set.add n set)
        else if isTooLong n || Set.contains n set then
            calculate stack' set
        else
            calculate (children n @ stack') (Set.add n set)

    calculate (children 0) Set.empty
    |> Set.toList
    |> List.sum

let testInput =
    Input.read "Inputs/day05example.txt"
    |> parseTreeDepth3
    |> findSumOfAllPossibleThreeButtonResults

let part1 =
    Input.read "Inputs/day05.txt"
    |> parseTreeDepth3
    |> findSumOfAllPossibleThreeButtonResults

let testInput2 =
    Input.read "Inputs/day05example.txt"
    |> fun x ->
        printfn "%A" x
        x
    |> fun (x: string) -> x.Trim().Split(' ')
    |> Array.toList
    |> findSumOfAllPossibleResults

let part2 =
    Input.read "Inputs/day05.txt"
    |> fun (x: string) -> x.Trim().Split(' ')
    |> Array.toList
    |> findSumOfAllPossibleResults
