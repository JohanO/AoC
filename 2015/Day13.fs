module Year2015.Day13

open System
open AoC

let parse (input: string) : Map<string, Map<string, int>> =
    let parseLine (line: string) : (string * string * int) =
        let parts = line.Split([| ' ' |], StringSplitOptions.RemoveEmptyEntries)
        let person1 = parts.[0]
        let person2 = parts.[10].TrimEnd('.')
        let happinessChange =
            match parts.[2] with
            | "gain" -> int parts.[3]
            | "lose" -> -int parts.[3]
            | _ -> failwith "Invalid input"
        (person1, person2, happinessChange)

    let mapLine map line =
        let (person1, person2, happinessChange) = parseLine line
        if Map.containsKey person1 map then
            Map.change person1 (fun innerMap -> Some (Map.add person2 happinessChange innerMap.Value)) map
        else
            Map.add person1 (Map.ofList [(person2, happinessChange)]) map

    input.Split('\n', StringSplitOptions.RemoveEmptyEntries)
    |> Array.fold mapLine Map.empty<string, Map<string, int>>

let rec permutations (list: 'a list) : 'a list list =
    match list with
    | [] -> [[]]
    | _ ->
        list 
        |> List.collect (fun x ->
            let remaining = List.filter ((<>) x) list
            permutations remaining |> List.map (fun perm -> x :: perm))

let happiness a b persons =
    let happinessAtoB = Map.find a persons |> Map.tryFind b
    let happinessBtoA = Map.find b persons |> Map.tryFind a
    match happinessAtoB, happinessBtoA with
    | Some ha, Some hb -> ha + hb
    | _ -> 0

let maxHappiness (persons: Map<string, Map<string, int>>) : int64 =
    persons.Keys |> Seq.toList |> permutations |> Seq.map (fun seating ->
        seating
        |> List.pairwise
        |> List.append [(List.last seating, List.head seating)]
        |> List.sumBy (fun (a, b) -> happiness a b persons)
    ) |> Seq.max |> int64

let part1 (input: string) : int64 = 
    parse input |> maxHappiness

let part2 (input: string) : int64 = 
    parse input
    |> Map.add "Me" (Map.empty<string, int>)    
    |> maxHappiness
