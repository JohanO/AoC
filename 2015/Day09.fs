module Year2015.Day09

open System
open AoC

type DistanceMap = Map<string, (string * int) list>

let parse (input: string) : DistanceMap =
    let addDistance city1 city2 distance map =
        let updateCity city otherCity map =
            match Map.tryFind city map with
            | Some neighbors -> Map.add city ((otherCity, distance) :: neighbors) map
            | None -> Map.add city [(otherCity, distance)] map

        map
        |> updateCity city1 city2
        |> updateCity city2 city1

    input.Split("\n", StringSplitOptions.RemoveEmptyEntries)
    |> Array.fold (fun map line ->
        let parts = line.Split([| " to "; " = " |], StringSplitOptions.None)
        addDistance parts.[0] parts.[1] (int parts.[2]) map) Map.empty<string, (string * int) list>

let findPaths (distanceMap: DistanceMap) : int list =
    let rec visit city visited =
        if Set.count visited = Map.count distanceMap then
            [0] // Return 0 distance when all cities are visited
        else
            match Map.tryFind city distanceMap with
            | Some neighbors ->
                neighbors
                |> List.filter (fun (neighbor, _) -> not (Set.contains neighbor visited))
                |> List.collect (fun (neighbor, distance) ->
                    let newVisited = Set.add neighbor visited
                    visit neighbor newVisited |> List.map (fun d -> d + distance))
            | None -> []
    distanceMap
    |> Map.keys
    |> Seq.collect (fun city -> visit city (Set.singleton city))
    |> Seq.toList

let part1 (input: string) : int64 = 
    parse input
    |> findPaths
    |> List.min
    |> int64

let part2 (input: string) : int64 = 
    parse input
    |> findPaths
    |> List.max
    |> int64
