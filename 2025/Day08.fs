module Year2025.Day08

open System
open AoC

type Box = { X: int; Y: int; Z: int }

module Box =
    let Empty = { X = 0; Y = 0; Z = 0 }

type Distance = { From: Box; To: Box; Distance: float }

module Distance =
    let Empty =
        {
            From = Box.Empty
            To = Box.Empty
            Distance = 0.0
        }

let parse (input: string) =
    Input.lines input
    |> Array.map (fun line ->
        let parts = line.Split(',', StringSplitOptions.RemoveEmptyEntries)

        {
            X = int parts.[0]
            Y = int parts.[1]
            Z = int parts.[2]
        })

let distance a b =
    (b.X - a.X |> float) ** 2.0
    + (b.Y - a.Y |> float) ** 2.0
    + (b.Z - a.Z |> float) ** 2.0
    |> sqrt

let allDistances (input: Box array) (boxIndex, box) =
    [|
        for i in boxIndex + 1 .. input.Length - 1 do
            let otherBox = input.[i]
            let dist = distance box otherBox

            yield
                {
                    From = box
                    To = otherBox
                    Distance = dist
                }
    |]

let makeCircuits (circuits: Box list array) (dist: Distance) =
    let fromIndex =
        circuits |> Array.tryFindIndex (fun lst -> lst |> List.contains dist.From)

    let toIndex =
        circuits |> Array.tryFindIndex (fun lst -> lst |> List.contains dist.To)

    match fromIndex, toIndex with
    | Some fi, Some ti when fi <> ti ->
        circuits.[fi] <- circuits.[fi] @ circuits.[ti] |> List.distinct
        circuits.[ti] <- []
        circuits
    | Some fi, Some ti when fi = ti -> circuits
    | Some i, None ->
        circuits.[i] <- circuits.[i] @ [ dist.To ] |> List.distinct
        circuits
    | None, Some i ->
        circuits.[i] <- circuits.[i] @ [ dist.From ] |> List.distinct
        circuits
    | None, None -> Array.append circuits [| [ dist.From; dist.To ] |]

let part1 (input: string) =
    let boxes = parse input

    boxes
    |> Array.indexed
    |> Array.collect (allDistances boxes)
    |> Array.sortBy (fun d -> d.Distance)
    |> Array.take 11
    |> Array.fold makeCircuits [||]
    |> Array.map (fun lst -> lst.Length)
    |> Array.sortDescending
    |> Array.take 3
    |> Array.fold (fun acc len -> acc * len) 1

let makeAllCircuits boxCount (circuits: Box list array, last: Distance) (dist: Distance) =
    match circuits |> Array.tryFind (fun lst -> lst.Length = boxCount) with
    | Some _ -> (circuits, last)
    | None -> (makeCircuits circuits dist, dist)

let part2 (input: string) =
    let boxes = parse input

    boxes
    |> Array.indexed
    |> Array.collect (allDistances boxes)
    |> Array.sortBy (fun d -> d.Distance)
    |> Array.fold (makeAllCircuits boxes.Length) ([||], Distance.Empty)
    |> snd
    |> (fun d -> d.From.X * d.To.X)
