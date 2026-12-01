module Year2026.Day01

open System
open AoC

let parse (input: string) : int64 list =
    input.Split([| '\n' |], StringSplitOptions.RemoveEmptyEntries)
    |> Seq.map Int64.Parse
    |> Seq.toList

let part1 (input: string) : int64 =
    parse input
    |> List.groupBy (fun x -> x)
    |> List.map (fun (x, group) -> (x, List.length group))
    |> List.sortByDescending (fun (x, count) -> count)
    |> List.take 3
    |> List.fold (fun acc (x, count) -> acc * x) 1L

let part2 (input: string) : int64 =
    parse input
    |> List.groupBy (fun x -> x)
    |> List.map (fun (x, group) -> (x, List.length group))
    |> List.sortBy (fun (x, count) -> count)
    |> List.take 3
    |> List.fold (fun acc (x, count) -> acc * x) 1L
