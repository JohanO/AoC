/// Helpers for reading puzzle input inside solutions.
module AoC.Input

/// Gives LF line endings and no trailing newlines. Other whitespace is kept, since it can matter.
let normalize (raw: string) = raw.Replace("\r\n", "\n").TrimEnd('\n')

/// One string per line.
let lines (input: string) = input.Split('\n')

/// Rectangular grid of cells, one row per line, each char mapped with f.
/// Indexed as grid.[row, col]: GetLength 0 is the height, GetLength 1 the width.
let grid (f: char -> 'a) (input: string) : 'a array2d =
    let rows = lines input
    let width = rows.[0].Length
    match rows |> Array.tryFindIndex (fun r -> r.Length <> width) with
    | Some i -> failwithf "Input.grid: line %d has length %d, expected %d" i rows.[i].Length width
    | None -> Array2D.init rows.Length width (fun r c -> f rows.[r].[c])

let showGrid (f: 'a -> char) (grid: 'a array2d) =
    for r in 0 .. grid.GetLength(0) - 1 do
        for c in 0 .. grid.GetLength(1) - 1 do
            f grid.[r, c] |> printf "%c"
        printf "\n"
    printf "\n"
    grid
