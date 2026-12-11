// Advent of Code 2026 - Day 6
#load "../AoC.Lib/Input.fs"
#load "../AoC.Lib/Library.fs"

open AoC.Lib

let toTuples inList =
    let id = List.head inList

    List.last inList
    |> Parse.split ','
    |> List.map (fun c -> (id, c))

let addToMap (map: Map<string, string list>) (key: string) (value: string list) =
    if map.ContainsKey key then
        let value' = map.Item key @ value |> List.distinct
        map.Add(key, value')
    else
        map.Add(key, value)

let toCompletedConnections inTuples =
    let rec fold (map: Map<string, string list>) (tuples: (string * string) list) =
        let (key, value) = List.head tuples
        let map' = addToMap map key [ value ]
        let map'' = addToMap map' value [ key ]

        let remainingTuples = List.tail tuples

        if List.isEmpty remainingTuples then
            map''
        else
            fold map'' remainingTuples

    fold Map.empty inTuples

let findCenter pointMap =
    let pointList = Map.toList pointMap

    let dtc =
        Map.keys pointMap
        |> Seq.length
        |> float
        |> sqrt
        |> int
        |> fun x -> x / 2

    let corner =
        pointList
        |> List.find (fun x -> snd x |> List.length = 2)

    let rec findDiagPoint visited point iter =
        printfn "findDaigPoint %A %A %A" visited point iter

        if iter = dtc then
            point
        else
            let searchPoints =
                point
                |> snd
                |> List.filter (fun x -> Set.contains x visited |> not)

            let visited' =
                searchPoints
                |> List.fold (fun visited x -> Set.add x visited) visited

            let visited'' = Set.add (fst point) visited'

            let point' =
                pointList
                |> List.find (fun p ->
                    p <> point
                    && (searchPoints
                        |> List.forall (fun searchPoint -> p |> snd |> List.contains searchPoint)))

            findDiagPoint visited'' point' (iter + 1)

    fst (findDiagPoint Set.empty corner 0)


let squareLength points =
    points
    |> List.length
    |> float
    |> sqrt
    |> int

let buildGrid (points: list<string * list<string>>) : (string * list<string>)[,] =
    let l = squareLength points
    let grid = Array2D.create l l ("", List.empty)
    let mutable placed = Set.empty

    let degree point =
        point |> snd |> List.length

    let pointById id =
        points
        |> List.find (fun x -> fst x = id)

    let idIsNotPlaced id =
        placed
        |> Set.exists (fun x -> (fst x) = id)
        |> not

    let place (node: string * list<string>) (x: int, y: int) =
        grid[x, y] <- node
        placed <- Set.add node placed

    let corner =
        points
        |> List.sortBy degree
        |> List.head

    place corner (0, 0)
    place (pointById ((snd corner)[0])) (0, 1)
    place (pointById ((snd corner)[1])) (1, 0)

    let mutable col = 1

    while degree grid[0, col] = 3 do
        let nextNode =
            grid[0, col]
            |> snd
            |> List.find (fun id ->
                idIsNotPlaced id
                && degree (pointById id) <= 3)
            |> pointById

        col <- col + 1
        place nextNode (0, col)

    let width = col + 1
    let mutable row = 0

    while placed.Count < (points |> List.length) do
        row <- row + 1

        if row > 1 then
            let leftNode =
                grid[row - 1, 0]
                |> snd
                |> List.find (fun id ->
                    idIsNotPlaced id
                    && degree (pointById id) <= 3)
                |> pointById

            place leftNode (row, 0)

        for c in [ 1 .. width - 1 ] do
            let above = grid[row - 1, c]
            let left = grid[row, c - 1]

            let nextNode =
                Set.intersect (Set.ofList (snd above)) (Set.ofList (snd left))
                |> Set.toList
                |> List.find (fun id -> idIsNotPlaced id)
                |> pointById

            place nextNode (row, c)

    grid

let checkPointsWithAnchors anchor1 anchor2 anchor3 targetId (grid: (string * string list)[,]) =
    let checkGrid (grid': (string * string list)[,]) =
        let coordMap =
            [
                for r in 0 .. grid'.GetLength(0) - 1 do
                    for c in 0 .. grid'.GetLength(1) - 1 do
                        yield fst grid'[r, c], (r, c)
            ]
            |> Map.ofList

        let r1, c1 = coordMap["1"]
        let rowOffset, colOffset = fst anchor1 - r1, snd anchor1 - c1
        let translate id =
            let r, c = coordMap[id]
            r + rowOffset, c + colOffset

        if translate "2" = anchor2 && translate "3" = anchor3 then
            Some(translate targetId)
        else
            None

    let rotate90 (grid': 'T[,]) =
        let rows = grid'.GetLength(0)
        let cols = grid'.GetLength(1)
        Array2D.init cols rows (fun r c -> grid'[rows - 1 - c, r])

    let flipHorizontal (grid': 'T[,]) =
        let rows = grid'.GetLength(0)
        let cols = grid'.GetLength(1)
        Array2D.init rows cols (fun r c -> grid'[r, cols - 1 - c])

    let rec rotateAndFlip (grid': (string * string list)[,]) rotation flip =
        match checkGrid grid' with
        | Some coordinates -> coordinates
        | None when rotation < 4 -> rotateAndFlip (rotate90 grid') (rotation + 1) flip
        | None when flip = 1 -> rotateAndFlip (flipHorizontal grid) 1 2
        | None -> failwith "No matching grid orientation"

    rotateAndFlip grid 1 1

let checkPoints = checkPointsWithAnchors (47, 30) (29, 59) (56, 35) "2026"

// let part1example =
//     Input.readLines "Inputs/day06example.txt"
//     |> List.map (Parse.split '-')
//     |> List.collect toTuples
//     |> toCompletedConnections
//     |> findCenter
//
// let part1 =
//     Input.readLines "Inputs/day06.txt"
//     |> List.map (Parse.split '-')
//     |> List.collect toTuples
//     |> toCompletedConnections
//     |> findCenter

let part2 =
    Input.readLines "Inputs/day06.txt"
    |> List.map (Parse.split '-')
    |> List.collect toTuples
    |> toCompletedConnections
    |> Map.toList
    |> buildGrid
    |> checkPoints
