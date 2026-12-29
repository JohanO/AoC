module Year2015.Day16

open System
open AoC

type Sue =
    {
        Number: int
        Properties: Map<string, int>
    }

let knownProperties =
    Map.ofList
        [
            "children", 3
            "cats", 7
            "samoyeds", 2
            "pomeranians", 3
            "akitas", 0
            "vizslas", 0
            "goldfish", 5
            "trees", 3
            "cars", 2
            "perfumes", 1
        ]

let parseSue (line: string) : Sue =
    let parts = line.Split([| ' '; ':'; ',' |], StringSplitOptions.RemoveEmptyEntries)

    {
        Number = int parts.[1]
        Properties =
            Map.empty<string, int>
            |> Map.add parts.[2] (int parts.[3])
            |> Map.add parts.[4] (int parts.[5])
            |> Map.add parts.[6] (int parts.[7])
    }

let parse (input: string) : Sue list =
    input.Split('\n', StringSplitOptions.RemoveEmptyEntries)
    |> Array.map parseSue
    |> Array.toList

let matchesProperties (sue: Sue) : bool =
    sue.Properties
    |> Map.forall (fun key value ->
        match knownProperties.TryFind key with
        | Some knownValue -> value = knownValue
        | None -> true)

let part1 (input: string) : int64 =
    parse input |> List.find matchesProperties |> _.Number

let knownPropertiesPart2 =
    Map.ofList
        [
            "children", (fun x -> x = 3)
            "cats", (fun x -> x > 7)
            "samoyeds", (fun x -> x = 2)
            "pomeranians", (fun x -> x < 3)
            "akitas", (fun x -> x = 0)
            "vizslas", (fun x -> x = 0)
            "goldfish", (fun x -> x < 5)
            "trees", (fun x -> x > 3)
            "cars", (fun x -> x = 2)
            "perfumes", (fun x -> x = 1)
        ]

let matchesPropertiesPart2 (sue: Sue) : bool =
    sue.Properties
    |> Map.forall (fun key value ->
        match knownPropertiesPart2.TryFind key with
        | Some predicate -> predicate value
        | None -> true)

let part2 (input: string) : int64 =
    parse input |> List.find matchesPropertiesPart2 |> _.Number
