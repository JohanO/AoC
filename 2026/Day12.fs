module Year2026.Day12

open System
open AoC

type Cell =
    | Empty
    | Wall

type Room =
    {
        Name: char
        Recursive: char array2d
        Mundane: Cell array2d
    }

type Door =
    | N
    | E
    | S
    | W

/// Distances between the 4 middle doors of one block. A missing pair means unreachable.
type Table = Map<Door * Door, int64>

let charToCell =
    function
    | '#' -> Wall
    | '.' -> Empty
    | c -> failwithf "Invalid cell character: %c" c

let parse (input: string) : Map<char, Room> =
    input.Split("\n\n\n", StringSplitOptions.RemoveEmptyEntries)
    |> Array.map (fun chunk ->
        match chunk.Trim().Split("\n\n") with
        | [| name; recursive; mundane |] ->
            {
                Name = name.[6]
                Recursive = Input.grid id recursive
                Mundane = Input.grid charToCell mundane
            }
        | _ -> failwith "Invalid room format")
    |> Array.map (fun room -> room.Name, room)
    |> Map.ofArray

/// Shortest distance from any of starts to every reachable node.
/// neighbours node = list of (nextNode, edgeCost); costs must be >= 0.
let dijkstra (neighbours: 'n -> ('n * int64) list) (starts: 'n list) : Map<'n, int64> =
    let rec loop (waiting: Set<int64 * 'n>) (best: Map<'n, int64>) =
        if Set.isEmpty waiting then
            best
        else
            let (dist, node) as smallest = Set.minElement waiting // step 1: its dist is final
            let waiting = Set.remove smallest waiting
            // step 2: relax every edge out of node
            let waiting, best =
                neighbours node
                |> List.fold
                    (fun (waiting, best) (next, cost) ->
                        let candidate = dist + cost

                        match Map.tryFind next best with
                        | Some old when old <= candidate -> waiting, best // no improvement
                        | Some old ->
                            Set.add (candidate, next) (Set.remove (old, next) waiting), Map.add next candidate best // shorter: replace
                        | None -> Set.add (candidate, next) waiting, Map.add next candidate best) // first time seen
                    (waiting, best)

            loop waiting best

    loop (starts |> List.map (fun s -> 0L, s) |> Set.ofList) (starts |> List.map (fun s -> s, 0L) |> Map.ofList)

/// Position of a door's cell in a size x size grid: the middle of that side.
let doorPos size door =
    let mid = size / 2

    match door with
    | N -> 0, mid
    | E -> mid, size - 1
    | S -> size - 1, mid
    | W -> mid, 0

let doors = [ N; E; S; W ]

/// Runs one search from each door and keeps the distances to the other doors.
let buildTable (neighbours: 'n -> ('n * int64) list) (doorNode: Door -> 'n) : Table =
    [
        for a in doors do
            let dist = dijkstra neighbours [ doorNode a ]

            for b in doors do
                match Map.tryFind (doorNode b) dist with
                | Some d when a <> b -> yield (a, b), d
                | _ -> ()
    ]
    |> Map.ofList

let mundaneTable (room: Room) : Table =
    let grid = room.Mundane
    let size = grid.GetLength 0

    let neighbours (r, c) =
        [ r - 1, c; r + 1, c; r, c - 1; r, c + 1 ]
        |> List.filter (fun (r, c) -> r >= 0 && r < size && c >= 0 && c < size && grid.[r, c] <> Wall)
        |> List.map (fun pos -> pos, 1L)

    buildTable neighbours (doorPos size)

/// Graph of a template filled with child blocks. A node is (row, col, door) of a child.
let blockNeighbours (tables: Map<char, Table>) (template: char array2d) (r, c, door) =
    let size = template.GetLength 0
    let table = tables.[template.[r, c]]
    // through the child, using its table
    let inside =
        [
            for other in doors do
                match Map.tryFind (door, other) table with
                | Some d -> yield (r, c, other), d
                | None -> ()
        ]
    // one step out through this door, into the facing door of the neighbouring child
    let outside =
        match door with
        | N when r > 0 -> [ ((r - 1, c, S), 1L) ]
        | S when r < size - 1 -> [ ((r + 1, c, N), 1L) ]
        | W when c > 0 -> [ ((r, c - 1, E), 1L) ]
        | E when c < size - 1 -> [ ((r, c + 1, W), 1L) ]
        | _ -> [] // door on the outer edge of the block

    inside @ outside

/// Level k from level k-1: every room's template filled with level k-1 children.
let nextLevel (rooms: Map<char, Room>) (tables: Map<char, Table>) : Map<char, Table> =
    rooms
    |> Map.map (fun _ room ->
        let template = room.Recursive
        let size = template.GetLength 0
        // the block's middle door on a side = that same door of the middle child on that side
        let doorNode door =
            let r, c = doorPos size door in r, c, door

        buildTable (blockNeighbours tables template) doorNode)

/// Fewest steps across T's template filled with blocks after the given number of expansions.
let solve (expansions: int) (rooms: Map<char, Room>) : int64 =
    let tables =
        [ 1..expansions ]
        |> List.fold (fun tables _ -> nextLevel rooms tables) (rooms |> Map.map (fun _ r -> mundaneTable r))

    let template = rooms.['T'].Recursive
    let size = template.GetLength 0

    let dist =
        dijkstra (blockNeighbours tables template) [ for r in 0 .. size - 1 -> r, 0, W ]

    [
        for r in 0 .. size - 1 do
            match Map.tryFind (r, size - 1, E) dist with
            | Some d -> yield d
            | None -> ()
    ]
    |> List.min

let part1 (input: string) : int64 = parse input |> solve 8

let part2 (input: string) : int64 = raise (NotImplementedException())
