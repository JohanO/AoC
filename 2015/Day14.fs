module Year2015.Day14

open System
open AoC

type Reindeer =
    {
        Name: string
        Speed: int
        FlyTime: int
        RestTime: int
    }

let parse (input: string) : Reindeer list =
    input.Split("\n", StringSplitOptions.RemoveEmptyEntries)
    |> Array.map (fun line ->
        let parts = line.Split(' ')
        {
            Name = parts.[0]
            Speed = int parts.[3]
            FlyTime = int parts.[6]
            RestTime = int parts.[13]
        })
    |> Array.toList

let distanceAfter (time: int) (reindeer: Reindeer) : int =
    let cycleTime = reindeer.FlyTime + reindeer.RestTime
    let fullCycles = time / cycleTime
    let remainingTime = time % cycleTime
    let flyingTime = fullCycles * reindeer.FlyTime + min remainingTime reindeer.FlyTime
    flyingTime * reindeer.Speed

let part1 (input: string) : int64 = 
    parse input
    |> List.map (distanceAfter 2503)
    |> List.max
    |> int64

let scoreAfter (time: int) (reindeer: Reindeer list) : Map<string, int> =
    let leadersAt (t: int) : string list =
        let distances = reindeer |> List.map (fun r -> r.Name, distanceAfter t r)
        let best = distances |> List.map snd |> List.max
        distances |> List.filter (fun (_, d) -> d = best) |> List.map fst

    [ 1 .. time ]
    |> List.collect leadersAt
    |> List.countBy id
    |> Map.ofList

let part2 (input: string) : int64 = 
    parse input
    |> scoreAfter 2503
    |> Map.toList
    |> List.maxBy snd
    |> snd
    |> int64
