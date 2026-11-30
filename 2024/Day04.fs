module Year2024.Day04

open AoC

let parse (input: string) =
    Input.lines input |> Array.map Seq.toArray

let isChar (grid: char array array) x y c =
    if x < 0 || y < 0 || x >= grid.Length || y >= grid.[0].Length then
        false
    elif grid.[x].[y] = c then
        true
    else
        false

let directions =
    [| (1, 0); (1, 1); (0, 1); (-1, 1); (-1, 0); (-1, -1); (0, -1); (1, -1) |]

let check (grid: char array array) x y =
    if grid.[x].[y] <> 'X' then
        0
    else
        directions
        |> Array.map (fun (dx, dy) ->
            if
                isChar grid (x + dx) (y + dy) 'M'
                && isChar grid (x + 2 * dx) (y + 2 * dy) 'A'
                && isChar grid (x + 3 * dx) (y + 3 * dy) 'S'
            then
                1
            else
                0)
        |> Array.sum

let firstPart input =
    input
    |> Array.mapi (fun x a -> a |> Array.mapi (fun y _ -> check input x y) |> Array.sum)
    |> Array.sum



let cross (grid: char array array) x y =
    if grid.[x].[y] <> 'A' then
        0
    elif
        ((isChar grid (x - 1) (y - 1) 'M' && isChar grid (x + 1) (y + 1) 'S')
         || (isChar grid (x - 1) (y - 1) 'S' && isChar grid (x + 1) (y + 1) 'M'))
        && ((isChar grid (x - 1) (y + 1) 'M' && isChar grid (x + 1) (y - 1) 'S')
            || (isChar grid (x - 1) (y + 1) 'S' && isChar grid (x + 1) (y - 1) 'M'))
    then
        1
    else
        0

let secondPart input =
    input
    |> Array.mapi (fun x a -> a |> Array.mapi (fun y _ -> cross input x y) |> Array.sum)
    |> Array.sum

let part1 (input: string) = input |> parse |> firstPart
let part2 (input: string) = input |> parse |> secondPart
