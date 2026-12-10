module Year2026.Day09

open System
open System.Collections.Generic

type Trace =
    | Obstruction
    | Damaged
    | Vertical
    | Horizontal
    | CornerUpperLeft
    | CornerUpperRight
    | CornerLowerLeft
    | CornerLowerRight

type Board = Trace array2d

type Dir =
    | Up
    | Down
    | Left
    | Right

let parseInput (input: string) : Board =
    input.Split([| '\n'; '\r' |], StringSplitOptions.RemoveEmptyEntries)
    |> Array.map (fun line ->
        line.ToCharArray()
        |> Array.map (fun c ->
            match c with
            | '#' -> Obstruction
            | '.' -> Damaged
            | '|' -> Vertical
            | '-' -> Horizontal
            | 'F' -> CornerUpperLeft
            | '7' -> CornerUpperRight
            | 'L' -> CornerLowerLeft
            | 'J' -> CornerLowerRight
            | _ -> failwith "Invalid character in input"))
    |> array2D

// (up, down, left, right)
let openings =
    function
    | Vertical -> (true, true, false, false)
    | Horizontal -> (false, false, true, true)
    | CornerUpperLeft -> (false, true, false, true) // F
    | CornerUpperRight -> (false, true, true, false) // 7
    | CornerLowerLeft -> (true, false, false, true) // L
    | CornerLowerRight -> (true, false, true, false) // J
    | _ -> (false, false, false, false)

let opensUp t = let (u, _, _, _) = openings t in u
let opensDown t = let (_, d, _, _) = openings t in d
let opensLeft t = let (_, _, l, _) = openings t in l
let opensRight t = let (_, _, _, r) = openings t in r

let shapes =
    [|
        Vertical
        Horizontal
        CornerUpperLeft
        CornerUpperRight
        CornerLowerLeft
        CornerLowerRight
    |]

let delta =
    function
    | Up -> (-1, 0)
    | Down -> (1, 0)
    | Left -> (0, -1)
    | Right -> (0, 1)

let opposite =
    function
    | Up -> Down
    | Down -> Up
    | Left -> Right
    | Right -> Left

// What a neighbour tells us about the edge between us:
//   Some true  = it connects toward us, so we must connect to it
//   Some false = it can't connect to us (edge, obstruction, or a trace pointing away)
//   None       = it's damaged, so no constraint yet
let constraintFrom (neighbour: Trace option) (pointsToUs: Trace -> bool) =
    match neighbour with
    | None
    | Some Obstruction -> Some false
    | Some Damaged -> None
    | Some t -> Some(pointsToUs t)

let allows (c: bool option) (opens: bool) =
    match c with
    | None -> true
    | Some b -> b = opens

let at (board: Board) x y =
    if x < 0 || y < 0 || x >= board.GetLength(0) || y >= board.GetLength(1) then
        None
    else
        Some board.[x, y]

let candidates (board: Board) x y =
    let up = constraintFrom (at board (x - 1) y) opensDown
    let dn = constraintFrom (at board (x + 1) y) opensUp
    let lt = constraintFrom (at board x (y - 1)) opensRight
    let rt = constraintFrom (at board x (y + 1)) opensLeft

    let fits t =
        let (u, d, l, r) = openings t
        allows up u && allows dn d && allows lt l && allows rt r

    shapes |> Array.filter fits

let step (board: Board) =
    board
    |> Array2D.mapi (fun x y t ->
        match t with
        | Damaged ->
            match candidates board x y with
            | [| only |] -> only
            | _ -> Damaged
        | other -> other)

let rec deduce (board: Board) : Board =
    let next = step board
    if next = board then next else deduce next

let cells (board: Board) =
    [
        for x in 0 .. board.GetLength(0) - 1 do
            for y in 0 .. board.GetLength(1) - 1 do
                (x, y)
    ]

let showBoard (board: Board) : unit =
    for x in 0 .. board.GetLength(0) - 1 do
        for y in 0 .. board.GetLength(1) - 1 do
            match board.[x, y] with
            | Obstruction -> '#'
            | Damaged -> '.'
            | Vertical -> '|'
            | Horizontal -> '-'
            | CornerUpperLeft -> 'F'
            | CornerUpperRight -> '7'
            | CornerLowerLeft -> 'L'
            | CornerLowerRight -> 'J'
            |> printf "%c"

        printfn ""

let basePrintTime =
    function
    | Damaged -> 0L
    | Vertical -> 2L
    | Horizontal -> 3L
    | CornerUpperLeft -> 5L
    | CornerUpperRight -> 7L
    | CornerLowerLeft -> 11L
    | CornerLowerRight -> 13L
    | Obstruction -> 0L

let printTime (x: int) (y: int) t =
    match t with
    | Damaged -> 0L
    | Obstruction -> 0L
    | _ -> basePrintTime t * (1L + (int64 x) + (int64 y) * 1000L)

let score (board: Board) =
    board
    |> Array2D.mapi (fun x y t -> printTime x y t)
    |> Seq.cast<int64>
    |> Seq.sum

let part1 (input: string) : int64 =
    parseInput input
    |> deduce
    |> score

let dirs t =
    let (u, d, l, r) = openings t

    [
        if u then
            Up
        if d then
            Down
        if l then
            Left
        if r then
            Right
    ]

let consistent (board: Board) (x, y) =
    match board.[x, y] with
    | Obstruction -> true
    | Damaged -> candidates board x y |> Array.isEmpty |> not
    | t ->
        dirs t
        |> List.forall (fun d ->
            let (dx, dy) = delta d

            match at board (x + dx) (y + dy) with
            | Some Damaged -> true
            | Some n -> dirs n |> List.contains (opposite d)
            | None -> false)

let hasSmallLoop (board: Board) =
    let total = board |> Seq.cast<Trace> |> Seq.filter ((<>) Obstruction) |> Seq.length
    let visited = HashSet<int * int>()

    // Some n = closed loop of n tiles, None = path ends at a damaged tile
    let loopLength (sx, sy) =
        let rec go (x, y) d n =
            visited.Add((x, y)) |> ignore
            let (dx, dy) = delta d
            let next = (x + dx, y + dy)

            if next = (sx, sy) then
                Some n
            elif visited.Contains next then
                None
            else
                match at board (fst next) (snd next) with
                | Some Damaged
                | Some Obstruction
                | None -> None
                | Some t ->
                    let d' = dirs t |> List.find (fun d' -> d' <> opposite d)
                    go next d' (n + 1)

        go (sx, sy) (dirs board.[sx, sy] |> List.head) 1

    cells board
    |> List.exists (fun (x, y) ->
        match board.[x, y] with
        | Damaged
        | Obstruction -> false
        | _ when visited.Contains((x, y)) -> false
        | _ ->
            match loopLength (x, y) with
            | Some n -> n < total
            | None -> false)

let isValid (board: Board) =
    cells board |> List.forall (consistent board) && not (hasSmallLoop board)

let rec solve (board: Board) : Board option =
    let board = deduce board

    if not (isValid board) then
        None
    else
        let todo =
            cells board
            |> List.filter (fun (x, y) -> board.[x, y] = Damaged)
            |> List.map (fun (x, y) -> (x, y, candidates board x y))

        match todo with
        | [] -> Some board // all filled, consistent, no small loops → one big loop
        | _ ->
            let (x, y, cs) = todo |> List.minBy (fun (_, _, cs) -> cs.Length)

            cs
            |> Array.tryPick (fun c ->
                let next = Array2D.copy board
                next.[x, y] <- c
                solve next)

let part2 (input: string) : int64 = 
    parseInput input
    |> solve
    |> Option.get
    |> score
