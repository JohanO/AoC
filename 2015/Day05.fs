module Year2015.Day05

open System
open AoC

let parse (input: string) : string[] = 
    input.Split([|'\n'|], StringSplitOptions.RemoveEmptyEntries)

let vowels = Set.ofList ['a'; 'e'; 'i'; 'o'; 'u']

let threeVovels str =
   Seq.sumBy (fun c -> if Set.contains c vowels then 1 else 0) str >= 3

let doubleLetter str =
   Seq.pairwise str
   |> Seq.exists (fun (a, b) -> a = b)

let forbiddenSubstrings = ["ab"; "cd"; "pq"; "xy"]

let noDirtyWords (str: string) =
    forbiddenSubstrings
    |> List.exists (fun s -> str.Contains(s))
    |> not

let part1 (input: string) : int64 = 
    parse input
    |> Array.filter (fun str -> threeVovels str && doubleLetter str && noDirtyWords str)
    |> Array.length
    |> int64

// Part 2

let hasPair (str: string) =
    let rec loop (s: string) =
        if (s.Length < 2) then false
        else
            if s.Substring(2).Contains(s.Substring(0, 2)) then true
            else loop (s.Substring(1))
    loop str

let hasRepeatWithOneBetween (str: string) =
    let rec loop (s: string) =
        if (s.Length < 3) then false
        else
            if s.[0] = s.[2] then true
            else loop (s.Substring(1))
    loop str

let part2 (input: string) : int64 = 
    parse input
    |> Array.filter (fun str -> hasPair str && hasRepeatWithOneBetween str)
    |> Array.length
    |> int64
