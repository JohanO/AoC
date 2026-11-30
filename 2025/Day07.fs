module Year2025.Day07

open System
open AoC

type Cell =
    | Empty
    | StartPoint
    | Splitter

let parse (input: string) =
    Input.lines input
    |> Array.map (fun line ->
        line.ToCharArray()
        |> Array.map (fun c ->
            match c with
            | 'S' -> StartPoint
            | '^' -> Splitter
            | _ -> Empty))

let findStartPoint (grid: Cell array array) =
    grid.[0]
    |> Array.indexed
    |> Array.find (fun (_, cell) -> cell = StartPoint)
    |> fst

let splitBeams beamsCount (row: Cell array) =
    let mutable count = snd beamsCount

    let newBeams =
        beamsCount
        |> fst
        |> List.collect (fun i ->
            match row.[i] with
            | Splitter ->
                count <- count + 1
                [ i - 1; i + 1 ]
            | _ -> [ i ])
        |> List.distinct

    (newBeams, count)

let part1 (input: string) =
    let grid = parse input
    grid |> Array.fold splitBeams ([ findStartPoint grid ], 0) |> snd

let timelines (beams: int64 array) (row: Cell array) =
    for i in 0 .. Array.length row - 1 do
        if row[i] = Splitter then
            beams.[i - 1] <- beams.[i - 1] + beams.[i]
            beams.[i + 1] <- beams.[i + 1] + beams.[i]
            beams.[i] <- 0L

    beams

let part2 (input: string) =
    let grid = parse input
    let beams = Array.create (Array.length grid.[0]) 0L
    beams.[findStartPoint grid] <- 1

    grid |> Array.fold timelines beams |> Array.sum
