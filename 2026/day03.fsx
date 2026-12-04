// Advent of Code 2026 - Day 3
#load "../AoC.Lib/Input.fs"
open AoC.Lib

let isTree c = c = '#'

let outOfBounds x y length grid = 
    let x' = x + length
    let y' = y + length

    let length1 = Array2D.length1 grid - 1
    let length2 = Array2D.length2 grid - 1

    if x' > length1 || y' > length2 ||
       x' > length2 || y' > length1 then
        true
    else
        false

let isSquare x y length (grid:char array2d) = 
    // printfn "isSquare %i %i %i {grid}" x y length
    if outOfBounds x y length grid then
       false
    else
        let ul = grid[x, y]
        let ur = grid[x + length, y]
        let bl = grid[x, y + length]
        let br = grid[x + length, y + length]

        isTree ul && isTree ur && isTree bl && isTree br

let allCombinations arr = 
    let rec loop (remainingItems: int array) (currentArray: (int*int)array) =
        if Array.isEmpty remainingItems then
            currentArray
        else
            let pairs = 
                Array.tail remainingItems
                |> Array.map (fun x -> ((Array.head remainingItems), x))

            loop (Array.tail remainingItems) (Array.concat [currentArray; pairs ])

    loop arr Array.empty

let getRowTreePairs row : (int * int)[] =
    row
    |> Array.indexed 
    |> Array.filter (fun x -> isTree(snd x))
    |> Array.map (fun x -> (fst x))
    |> allCombinations

let distance pair = 
    abs ((fst pair) - (snd pair))

let toNumberOfSquares pairsWithIndex grid = 
    let x = fst pairsWithIndex
    let pairs = snd pairsWithIndex

    // printfn "%A" pairsWithIndex

    pairs
    |> Array.map (fun pair -> isSquare x (fst pair) (distance pair) grid)
    |> Array.filter id
    |> Array.length

let grid = 
   Input.readLines "Inputs/day03example.txt"
   |> List.toArray
   |> Array.map Seq.toArray
   |> array2D

let part1 = 
    [0..(Array2D.length1 grid - 1)]
    |> List.map (fun i -> (i, getRowTreePairs grid[i, *]))
    |> List.map (fun pairsWithIndex -> toNumberOfSquares pairsWithIndex grid)
    |> List.sum

// part 2 ================================================================================


let getTreeCoords (i:int) (j:int) (v:char) =
    match v with
    | '#' -> Some (i, j)
    | _ -> None

let flatten (arr: (int * int)option array2d)= 
    arr |> Seq.cast<(string * string)option> |> Seq.choose id |> Seq.cast<int * int> |> Seq.toArray

let createPair ((x1, y1) as p1) ((x2, y2) as p2) =
    let d1 = x1 + y1
    let d2 = x2 + y2
    if d1 < d2 || (d1 = d2 && p1 <= p2) then (p1, p2)
    else (p2, p1)

let allPairs arr =
    let rec loop (remaining: (int * int) array) (current: ((int * int) * (int * int)) array) = 
        if Array.isEmpty remaining then
            current
        else
            let pairs = 
                Array.tail remaining
                |> Array.map (createPair (Array.head remaining))

            loop (Array.tail remaining) (Array.append current pairs)

    loop arr Array.empty

let getDistances p1 p2 = 
    (fst p2 - fst p1), (snd p2 - snd p1)

let toRotatedSquare (p1: (int * int)) (p2: (int * int)) (allTrees: (int* int) array) = 
    let (dx, dy) = getDistances p1 p2
    let p3 = (fst p2 + (-dy)), (snd p2 + dx)
    let p4 = (fst p3 + (-dx)), (snd p3 + (-dy))

    match Array.contains p3 allTrees && Array.contains p4 allTrees with
    | true -> Some (List.sort [p1; p2; p3; p4])
    | false -> None


let lines = 
   Input.readLines "Inputs/day03.txt"

let trees = [|
    for i, line in Seq.indexed lines do
        for j, ch in Seq.indexed line do
            if ch = '#' then yield (j, i)
|]

let part2 = 
    trees
    |> allPairs
    |> Array.distinct
    |> Array.map (fun pair -> toRotatedSquare (fst pair) (snd pair) trees)
    |> Array.choose id
    |> Array.distinct
    |> Array.length
