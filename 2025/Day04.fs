module Year2025.Day04

open System
open AoC

type Cell =
    | Empty
    | Filled

let parse (input: string) =
    Input.lines input
    |> Array.map (fun line -> line.ToCharArray() |> Array.map (fun c -> if c = '@' then Filled else Empty))

let directions =
    [| (1, 0); (1, 1); (0, 1); (-1, 1); (-1, 0); (-1, -1); (0, -1); (1, -1) |]

let isFilled (grid: Cell array array) x y =
    if x < 0 || y < 0 || x >= grid.Length || y >= grid.[0].Length then
        false
    else
        grid.[x].[y] = Filled

let check (grid: Cell array array) x y =
    if grid.[x].[y] = Empty then
        false
    else
        directions
        |> Array.filter (fun (dx, dy) -> isFilled grid (x + dx) (y + dy))
        |> Array.length
            <
            4

let part1 (input: string) =
    let grid = parse input

    grid
    |> Array.mapi (fun x row -> row |> Array.mapi (fun y _ -> if check grid x y then 1 else 0) |> Array.sum)
    |> Array.sum

let remove (grid: Cell array array) x y = grid.[x].[y] <- Empty

let countRemove input =
    input
    |> Array.mapi (fun x row ->
        row
        |> Array.mapi (fun y _ ->
            if check input x y then
                (remove input x y
                 1)
            else
                0)
        |> Array.sum)
    |> Array.sum

let part2 (input: string) =
    parse input
    |> List.unfold (fun input ->
        match countRemove input with
        | 0 -> None
        | x -> Some(x, input))
    |> List.sum
