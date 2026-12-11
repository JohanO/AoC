module Year2026.Day10

open System
open System.Collections.Generic

type Cell =
    | Path
    | Crystal
    | Robot
    | Shelter
    | Walked

type Region = Cell array2d

type Direction =
    | Up
    | Down
    | Left
    | Right

let parse (input: string) =
    input.Split([| '\n'; '\r' |])
    |> Array.fold (fun (group: Region list) line ->
        if String.IsNullOrWhiteSpace line then
            Array2D.init 0 0 (fun _ _ -> Path) :: group
        else
            let row =
                line.ToCharArray()
                |> Array.map (fun c ->
                    match c with
                    | '.' -> Path
                    | '#' -> Crystal
                    | '@' -> Robot
                    | 'S' -> Shelter
                    | _ -> failwith "Invalid character in input")
            match group with
            | [] -> [ Array2D.init 1 row.Length (fun _ j -> row.[j]) ]
            | current :: rest ->
                let updated = Array2D.init (current.GetLength(0) + 1) row.Length (fun i j -> if i < current.GetLength(0) then current.[i, j] else row.[j])
                updated :: rest) []

let showRegion (region: Region) =
    for x in 0 .. region.GetLength(0) - 1 do
        for y in 0 .. region.GetLength(1) - 1 do
            match region.[x, y] with
            | Path -> "."
            | Crystal -> "#"
            | Robot -> "@"
            | Shelter -> "S" 
            | Walked -> "+"
            |> printf "%s"
        printfn ""

let getMoves (region: Region) (x: int, y: int) =
    [ (x - 1, y); (x + 1, y); (x, y - 1); (x, y + 1) ]
    |> List.filter (fun (x, y) -> region.[x, y] = Path || region.[x, y] = Shelter)

let countWalked (region: Region) =
    region
    |> Seq.cast<Cell>
    |> Seq.filter ((=) Walked)
    |> Seq.length
    |> int64

let walkRobot (region: Region) (x: int, y: int) =
    let rec search stack =
        match stack with
        | [] -> failwith "No route to shelter found"
        | (region: Region, (x, y)) :: rest ->
            if region.[x, y] = Shelter then
                countWalked region
            else
                let marked = Array2D.copy region
                marked.[x, y] <- Walked
                let next = [ for move in getMoves marked (x, y) -> marked, move ]
                search (next @ rest)
    search [ (region, (x, y)) ]

let walkRobots (region: Region) =
    [ for x in 0 .. region.GetLength(0) - 1 do
        for y in 0 .. region.GetLength(1) - 1 do
            if region.[x, y] = Robot then yield (x, y) ]
    |> List.map (walkRobot region)
    |> List.sum

let part1 (input: string) : int64 = 
    parse input
    |> List.map walkRobots
    |> List.fold (*) 1L
    
let neighbours (x: int, y: int) =
    [ (x - 1, y); (x + 1, y); (x, y - 1); (x, y + 1) ]

// Steps from every cell to its shelter (one breadth-first search from all shelters).
let shelterDistances (region: Region) =
    let dist = Array2D.create (region.GetLength 0) (region.GetLength 1) Int32.MaxValue
    let queue = Queue<int * int>()
    region |> Array2D.iteri (fun x y cell ->
        if cell = Shelter then
            dist.[x, y] <- 0
            queue.Enqueue((x, y)))
    while queue.Count > 0 do
        let (x, y) = queue.Dequeue()
        for (i, j) in neighbours (x, y) do
            if region.[i, j] <> Crystal && dist.[i, j] = Int32.MaxValue then
                dist.[i, j] <- dist.[x, y] + 1
                queue.Enqueue((i, j))
    dist

// Move one robot; it stays put if a crystal is in the way.
let step (region: Region) direction (x, y) =
    let (i, j) =
        match direction with
        | Up -> (x - 1, y)
        | Down -> (x + 1, y)
        | Left -> (x, y - 1)
        | Right -> (x, y + 1)
    if region.[i, j] = Crystal then (x, y) else (i, j)

let broadcast (region: Region) =
    let dist = shelterDistances region
    let stepsLeft robots = robots |> List.map (fun (x, y) -> dist.[x, y]) |> List.max
    let start =
        [ for x in 0 .. region.GetLength(0) - 1 do
            for y in 0 .. region.GetLength(1) - 1 do
                if region.[x, y] = Robot then yield (x, y) ]
    let best = Dictionary<(int * int) list, int>()                 // fewest instructions to each state
    let queue = PriorityQueue<(int * int) list * int, int>()       // priority = total
    best.[start] <- 0
    queue.Enqueue((start, 0), stepsLeft start)
    let rec search () =
        let (robots, used) = queue.Dequeue()
        if stepsLeft robots = 0 then
            int64 used                                             // all in shelters
        elif used > best.[robots] then
            search ()                                              // stale entry, a shorter way was found
        else
            for direction in [ Up; Down; Left; Right ] do
                let next = robots |> List.map (step region direction)
                match best.TryGetValue next with
                | true, known when known <= used + 1 -> ()         // already reached at least as fast
                | _ ->
                    best.[next] <- used + 1
                    queue.Enqueue((next, used + 1), used + 1 + stepsLeft next)
            search ()
    search ()

let part2 (input: string) : int64 = 
    parse input
    |> List.map broadcast
    |> List.fold (*) 1L
