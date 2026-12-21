module Year2015.Day10

open System
open AoC

let toNumbers input = 
    input |> Seq.map (fun c -> int c - int '0') |> List.ofSeq

let rec expand result numbers =
    match numbers with 
    | [] -> result |> List.rev
    | _ ->
        let digit = List.head numbers
        let digits = List.takeWhile (fun c -> c = digit) numbers |> List.length
        let rest = List.skipWhile (fun c -> c = digit) numbers 
        expand (digit :: digits :: result) rest

let rec expandN n numbers =
    if n = 0 then numbers
    else expandN (n - 1) (expand [] numbers)

let part1 (input: string) : int64 = 
    toNumbers input
    |> expandN 40
    |> List.length |> int64

let part2 (input: string) : int64 =
    toNumbers input
    |> expandN 50
    |> List.length |> int64

