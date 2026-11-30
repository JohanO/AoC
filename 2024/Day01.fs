module Year2024.Day01

open System
open AoC

let parse (input: string) =
    Input.lines input
    |> Seq.map (fun s -> s.Split(' ', StringSplitOptions.RemoveEmptyEntries) |> Array.map int64)
    |> Seq.map (fun a -> a.[0], a.[1])
    |> Seq.toList

let distance (x1: int64) x2 =
    abs (x1 - x2)

let firstPart input =
    let left = input |> Seq.map fst |> Seq.sort
    let right = input |> Seq.map snd |> Seq.sort
    Seq.map2 distance left right 
    |> Seq.sum



let count x list =
    list |> Seq.filter (fun y -> y = x) |> Seq.length |> int64

let secondPart input =
    let left = input |> Seq.map fst
    let right = input |> Seq.map snd
    left |> Seq.map (fun x -> (count x right) * x) |> Seq.sum

let part1 (input: string) = input |> parse |> firstPart
let part2 (input: string) = input |> parse |> secondPart
