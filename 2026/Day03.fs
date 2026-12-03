module Year2026.Day03

open System
open AoC

type Position =
    | Tree
    | Open

let parse (input: string) : Position[][] =
    input.Split("\n")
    |> Array.map (fun line ->
        line.ToCharArray()
        |> Array.map (fun c ->
            match c with
            | '#' -> Tree
            | '.' -> Open
            | _ -> failwithf "Unexpected character: %c" c))

let countTrees (grid: Position[][]) (x: int) (y: int) : int64 =
    let width = grid.[0].Length
    let height = grid.Length

    let rec checkSquares side count =
        if x + side >= width || y + side >= height then
            count
        else if
            grid.[y].[x + side] = Tree
            && grid.[y + side].[x] = Tree
            && grid.[y + side].[x + side] = Tree
        then
            checkSquares (side + 1) (count + 1L)
        else
            checkSquares (side + 1) count

    checkSquares 1 0L

let part1 (input: string) : int64 =
    let grid = parse input

    grid
    |> Array.indexed
    |> Array.sumBy (fun (y, row) ->
        row
        |> Array.indexed
        |> Array.sumBy (fun (x, pos) -> if pos = Tree then countTrees grid x y else 0L))


let rotation side =
    let rec rotate (curX, curY) lst =
        if curX <= 0 then
            lst
        else
            (curX, curY) :: rotate (curX - 1, curY + 1) lst

    rotate (side, 0) []

let hasTree (grid: Position[][]) (x: int) (y: int) : bool =
    let width = grid.[0].Length
    let height = grid.Length
    x >= 0 && x < width && y >= 0 && y < height && grid.[y].[x] = Tree

let countRotatedTrees (grid: Position[][]) (x: int) (y: int) : int64 =
    let width = grid.[0].Length
    let height = grid.Length

    let checkRotatedSquare (offsetX, offsetY) =
        [ (x + offsetX, y + offsetY); (x + offsetX - offsetY, y + offsetY + offsetX); (x - offsetY, y + offsetX) ]
        |> List.forall (fun (x, y) -> hasTree grid x y)

    let rec checkSquares side count =
        if y + side > height then
            count
        else
            let rotationCount =
                rotation side
                |> List.sumBy (fun (x, y) -> if checkRotatedSquare (x, y) then 1L else 0L)

            checkSquares (side + 1) (count + rotationCount)

    checkSquares 1 0L

let part2 (input: string) : int64 =
    let grid = parse input

    grid
    |> Array.indexed
    |> Array.sumBy (fun (y, row) ->
        row
        |> Array.indexed
        |> Array.sumBy (fun (x, pos) -> if pos = Tree then countRotatedTrees grid x y else 0L))
