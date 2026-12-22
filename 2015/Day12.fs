module Year2015.Day12

open System
open System.Text.Json

let part1 (input: string) : int64 = 
    input
    |> Seq.filter (fun c -> Char.IsDigit(c) || c = '-' || c = ',')
    |> Seq.map (fun c -> if c = ',' then ' ' else c)
    |> Seq.toArray
    |> String
    |> fun s -> s.Split(' ', StringSplitOptions.RemoveEmptyEntries)
    |> Array.map Int64.Parse
    |> Array.sum
    
let rec sumJsonElement (element: JsonElement) : int64 =
    match element.ValueKind with
    | JsonValueKind.Object ->
        if element.EnumerateObject() |> Seq.exists (fun p -> p.Value.ValueKind = JsonValueKind.String && p.Value.GetString() = "red") then
            0L
        else
            element.EnumerateObject()
            |> Seq.map (fun p -> sumJsonElement p.Value)
            |> Seq.sum
    | JsonValueKind.Array ->
        element.EnumerateArray()
        |> Seq.map sumJsonElement
        |> Seq.sum
    | JsonValueKind.Number ->
        element.GetInt64()
    | _ -> 0L

let part2 (input: string) : int64 = 
    JsonDocument.Parse(input).RootElement
    |> sumJsonElement
