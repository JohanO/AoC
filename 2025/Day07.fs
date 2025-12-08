module Year2025.Day07

open System
open System.IO

type Cell =
    | Empty
    | StartPoint
    | Splitter

let input =
    File.ReadAllLines("input.txt")
    |> Array.map (fun line ->
        line.ToCharArray()
        |> Array.map (fun c ->
            match c with
            | 'S' -> StartPoint
            | '^' -> Splitter
            | _   -> Empty
        )
    )

let findStartPoint =
    input.[0]
    |> Array.indexed
    |> Array.find (fun (_, cell) -> cell = StartPoint)
    |> fst

let splitBeams beamsCount (row : Cell array) =
    let mutable count = snd beamsCount
    let newBeams =
        beamsCount |> fst
        |> List.collect (fun i ->
            match row.[i] with
            | Splitter -> count <- count + 1; [ i - 1; i + 1 ]
            | _        -> [ i ])
        |> List.distinct
    (newBeams, count)

let part1 () =
    input
    |> Array.fold splitBeams ([findStartPoint], 0)
    |> snd
    |> printfn "Part 1: %d"

let timelines (beams : int64 array) (row : Cell array) =
    for i in 0 .. Array.length row - 1 do
        if row[i] = Splitter then
           beams.[i-1] <- beams.[i-1] + beams.[i]
           beams.[i+1] <- beams.[i+1] + beams.[i]
           beams.[i] <- 0L
    beams

let part2 () =
    let beams = Array.create (Array.length input.[0]) 0L
    beams.[findStartPoint] <- 1

    input
    |> Array.fold timelines beams
    |> Array.sum
    |> printfn "Part 2: %d"