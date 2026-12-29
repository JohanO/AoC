module Year2015.Day15

open System
open AoC

type Ingredient =
    {
        Name: string
        Capacity: int
        Durability: int
        Flavor: int
        Texture: int
        Calories: int
    }

let parse (input: string) : Ingredient list =
    input.Split('\n', StringSplitOptions.RemoveEmptyEntries)
    |> Array.map (fun line ->
        let parts = line.Split([| ' '; ',' |], StringSplitOptions.RemoveEmptyEntries)

        {
            Name = parts.[0]
            Capacity = int parts.[2]
            Durability = int parts.[4]
            Flavor = int parts.[6]
            Texture = int parts.[8]
            Calories = int parts.[10]
        })
    |> Array.toList

let score (parts: (Ingredient * int) list) : int =
    let totalCapacity, totalDurability, totalFlavor, totalTexture =
        parts
        |> List.fold
            (fun (capacity, durability, flavor, texture) (ingredient, amount) ->
                (capacity + ingredient.Capacity * amount,
                 durability + ingredient.Durability * amount,
                 flavor + ingredient.Flavor * amount,
                 texture + ingredient.Texture * amount))
            (0, 0, 0, 0)

    [ totalCapacity; totalDurability; totalFlavor; totalTexture ]
    |> List.map (max 0)
    |> List.fold (*) 1

let rec combos n total =
    if n = 1 then
        [ [ total ] ]
    else
        [ 0 .. total ]
        |> List.collect (fun i ->
            combos (n - 1) (total - i)
            |> List.map (fun rest -> i :: rest))

let part1 (input: string) : int64 =
    let ingredients = parse input
    combos ingredients.Length 100
    |> List.map (List.zip ingredients)
    |> List.map score
    |> List.max
    |> int64

let calories (parts: (Ingredient * int) list) : int =
    parts
    |> List.map (fun (ingredient, amount) -> ingredient.Calories * amount)
    |> List.sum

let part2 (input: string) : int64 = 
    let ingredients = parse input
    combos ingredients.Length 100
    |> List.map (List.zip ingredients)
    |> List.filter (fun parts -> calories parts = 500)
    |> List.map score
    |> List.max
    |> int64
