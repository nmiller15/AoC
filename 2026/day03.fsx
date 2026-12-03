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
    printfn "isSquare %i %i %i {grid}" x y length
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

    printfn "%A" pairsWithIndex

    pairs
    |> Array.map (fun pair -> isSquare x (fst pair) (distance pair) grid)
    |> Array.filter id
    |> Array.length


let grid = 
   Input.readLines "Inputs/day03.txt"
   |> List.toArray
   |> Array.map Seq.toArray
   |> array2D

let part1 = 
    [0..(Array2D.length1 grid - 1)]
    |> List.map (fun i -> (i, getRowTreePairs grid[i, *]))
    |> List.map (fun pairsWithIndex -> toNumberOfSquares pairsWithIndex grid)
    |> List.sum
