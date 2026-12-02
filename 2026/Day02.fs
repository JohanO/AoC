module Year2026.Day02

open System
open AoC

type Waypoint =
    | Red
    | Orange
    | Yellow
    | Green
    | Blue
    | Violet

let parse (input: string) =
    input
    |> Seq.map (fun s ->
        match s with
        | 'r' -> Red
        | 'o' -> Orange
        | 'y' -> Yellow
        | 'g' -> Green
        | 'b' -> Blue
        | 'v' -> Violet
        | _ -> failwithf "Unknown waypoint: %c" s)

let nextWaypoint from =
    match from with
    | Red -> Orange
    | Orange -> Yellow
    | Yellow -> Green
    | Green -> Blue
    | Blue -> Violet
    | Violet -> Red

let move start finish =
    let rec loop current target count =
        if current = target then
            count
        else
            loop (nextWaypoint current) target (count + 1)

    loop (nextWaypoint start) finish 1 |> int64

let part1 (input: string) : int64 =
    parse input
    |> Seq.fold (fun (total, last) waypoint -> (total + move last waypoint, waypoint)) (0L, Red)
    |> fst


let weight waypoint =
    match waypoint with
    | Red -> 1L
    | Orange -> 6L
    | Yellow -> 5L
    | Green -> 4L
    | Blue -> 3L
    | Violet -> 2L


let part2 (input: string) : int64 =
    parse input
    |> Seq.sortBy weight
    |> Seq.fold (fun (total, last) waypoint -> (total + move last waypoint, waypoint)) (0L, Red)
    |> fst
