module Year2026.Day06

open System
open AoC

type Light = { Id: int; Connections: int list }

let parseInput (input: string) : Light list =

    input.Split('\n', StringSplitOptions.RemoveEmptyEntries)
    |> Array.collect (fun line ->
        let parts = line.Split('-')
        let id = int parts.[0]

        parts.[1].Split(',')
        |> Array.map int
        |> Array.collect (fun c -> [| (id, c); (c, id) |]))
    |> Array.distinct
    |> Array.groupBy fst
    |> Array.map (fun (id, connections) ->
        {
            Id = id
            Connections = connections |> Array.map snd |> List.ofArray
        })
    |> Array.toList

let peel (lights: Light list) : Light list =
    let removeDangling (lights: Light list) (light: Light) =
        light.Connections
        |> List.filter (fun l -> List.exists (fun dl -> dl.Id = l) lights)

    let innerLights = List.filter (fun l -> l.Connections.Length = 4) lights

    List.map
        (fun l ->
            { l with
                Connections = removeDangling innerLights l
            })
        innerLights

let rec findMiddle (lights: Light list) : int64 =
    if lights.Length = 1 then
        lights.Head.Id |> int64
    else
        findMiddle (peel lights)

let part1 (input: string) : int64 = parseInput input |> findMiddle


let transforms =
    [ (fun (x, y) -> (x, y))
      (fun (x, y) -> (-x, y))
      (fun (x, y) -> (x, -y))
      (fun (x, y) -> (-x, -y))
      (fun (x, y) -> (y, x))
      (fun (x, y) -> (-y, x))
      (fun (x, y) -> (y, -x))
      (fun (x, y) -> (-y, -x)) ]


let part2 (input: string) : int64 =
    let neighbours =
        parseInput input
        |> List.map (fun l -> l.Id, l.Connections)
        |> Map.ofList

    let buildGrid (neighbours: Map<int, int list>) : int list list =
        let degree id = neighbours[id].Length
        let corner = neighbours |> Map.findKey (fun _ conns -> conns.Length = 2)
        
        let rec walkEdge prev current =
            if degree current = 2 then
                [current]
            else
                let next = neighbours[current] |> List.find (fun n -> n <> prev && degree n < 4)
                current :: walkEdge current next

        let firstRow = corner :: walkEdge corner (List.head neighbours[corner])

        let rowBelow above current =
            let placed = Set.ofList (above @ current)
            current
            |> List.choose (fun id -> neighbours[id] |> List.tryFind (fun n -> not (placed.Contains n)))

        let rec allRows above current =
            match rowBelow above current with
            | [] -> [current]
            | next -> current :: allRows current next

        allRows [] firstRow

    let positions =
        buildGrid neighbours
        |> List.mapi (fun y row -> row |> List.mapi (fun x id -> (id, (x, y))))
        |> List.concat
        |> Map.ofList

    let target1 = 47, 30
    let target2 = 29, 59
    let target3 = 56, 35

    let tid = 2026
    let offset2 = (fst positions[2] - fst positions[1], snd positions[2] - snd positions[1])
    let offset3 = (fst positions[3] - fst positions[1], snd positions[3] - snd positions[1])
    let offsetT = (fst positions[tid] - fst positions[1], snd positions[tid] - snd positions[1])
    let targetOffset2 = (fst target2 - fst target1, snd target2 - snd target1)
    let targetOffset3 = (fst target3 - fst target1, snd target3 - snd target1)

    offsetT 
    |> (transforms |> List.find (fun t ->(t offset2 = targetOffset2) && (t offset3 = targetOffset3)))
    |> (fun (x, y) -> (fst target1 + x, snd target1 + y))
    |> printfn "Target position: (%A)"
 
    0L