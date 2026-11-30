module Year2015.Day02

open System
open AoC

type Parcel = { L: int64; W: int64; H: int64 }

let parse (input: string) : Parcel list =
    input.Split([| '\n' |], StringSplitOptions.RemoveEmptyEntries)
    |> Seq.map (fun line ->
        let parts = line.Split('x') |> Array.map Int64.Parse
        {
            L = parts.[0]
            W = parts.[1]
            H = parts.[2]
        })
    |> Seq.toList
       
let smallestSide (p: Parcel) : int64 =
    [| p.L * p.W; p.W * p.H; p.H * p.L |] |> Array.min

let smallestPerimeter (p: Parcel) : int64 =
    let sides = [| p.L; p.W; p.H |] |> Array.sort
    2L * (sides.[0] + sides.[1])

let volume (p: Parcel) : int64 = p.L * p.W * p.H

let part1 (input: string) : int64 =
    parse input
    |> Seq.map (fun p -> 2L * (p.L * p.W + p.W * p.H + p.H * p.L) + smallestSide p)
    |> Seq.sum

let part2 (input: string) : int64 =
    parse input |> Seq.map (fun p -> smallestPerimeter p + volume p) |> Seq.sum
