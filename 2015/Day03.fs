module Year2015.Day03

open System
open AoC

type House = { X: int; Y: int }

type Direction =
    | North
    | South
    | East
    | West

let parseDirection (c: char) : Direction =
    match c with
    | '^' -> North
    | 'v' -> South
    | '>' -> East
    | '<' -> West
    | _ -> failwithf "Invalid direction: %c" c

let visitHouse (visited: Set<House>, current: House) (dir: Direction) : Set<House> * House =
    let next =
        match dir with
        | North -> { current with Y = current.Y + 1 }
        | South -> { current with Y = current.Y - 1 }
        | East -> { current with X = current.X + 1 }
        | West -> { current with X = current.X - 1 }

    (visited.Add next, next)

let part1 (input: string) : int64 =
    Seq.map parseDirection input
    |> Seq.fold visitHouse (Set.singleton { X = 0; Y = 0 }, { X = 0; Y = 0 })
    |> fst
    |> Set.count
    |> int64


let isEven (i: int, c: Direction) = if i % 2 = 0 then Some c else None
let isOdd (i: int, c: Direction) = if i % 2 <> 0 then Some c else None


let part2 (input: string) : int64 =
    let directions = Seq.map parseDirection input |> Seq.indexed

    let santa =
        Seq.choose isEven directions
        |> Seq.fold visitHouse (Set.singleton { X = 0; Y = 0 }, { X = 0; Y = 0 })
        |> fst

    let roboSanta =
        Seq.choose isOdd directions
        |> Seq.fold visitHouse (Set.singleton { X = 0; Y = 0 }, { X = 0; Y = 0 })
        |> fst

    Set.union santa roboSanta |> Set.count |> int64
