module Year2026.Day07

open System
open AoC

type Operation =
    | At of int * int
    | Relative of int * int * string
    | Between of string * string

let parseInput (input: string) =
    input.Split("\n", StringSplitOptions.RemoveEmptyEntries)
    |> Array.map (fun line ->
        let parts = line.Split([|' ';','|], StringSplitOptions.RemoveEmptyEntries)
        match parts with
        | [| name; "is";"at"; x; y |] -> name, At(int x, int y)
        | [| name; "is"; dx; dy; "from"; target |] -> name, Relative(int dx, int dy, target)
        | [| name; "is"; "between"; name1; "and"; name2 |] -> name, Between(name1, name2)
        | _ -> failwithf "Invalid operation: %s" line)
    |> Map.ofArray

let rec resolvePosition  (name: string) (instructions: Map<string, Operation>) : int * int =
    match instructions.[name] with
    | At(x, y) -> (x, y)
    | Relative(dx, dy, target) ->
        let (tx, ty) = resolvePosition target instructions
        (tx + dx, ty + dy)
    | Between(name1, name2) ->
        let (x1, y1) = resolvePosition name1 instructions
        let (x2, y2) = resolvePosition name2 instructions
        ((x1 + x2) / 2, (y1 + y2) / 2)

let part1 (input: string) : int64 = 
    parseInput input
    |> resolvePosition "SHOVEL"
    |> printfn "SHOVEL position: %A"

    0L


type Row = { Coeffs: Map<string, float>; Rhs: float * float }

let parseInput2 (input: string) : Row list =
    input.Split("\n", StringSplitOptions.RemoveEmptyEntries)
    |> Array.map (fun line ->
        let parts = line.Split([|' ';','|], StringSplitOptions.RemoveEmptyEntries)
        match parts with
        | [| name; "is";"at"; x; y |] -> { Coeffs = Map.ofList [name, 1.0]; Rhs = (float x, float y) }
        | [| name; "is"; dx; dy; "from"; target |] -> { Coeffs = Map.ofList [name, 1.0; target, -1.0]; Rhs = (float dx, float dy) }
        | [| name; "is"; "between"; name1; "and"; name2 |] -> { Coeffs = Map.ofList [name, 1.0; name1, -0.5; name2, -0.5]; Rhs = (0.0, 0.0) }
        | _ -> failwithf "Invalid operation: %s" line)
    |> Array.toList

let subtractScaled (row: Row) (factor: float) (pivot: Row) : Row =
    let coeffs = 
        pivot.Coeffs
        |> Map.fold (fun acc v c ->
            let nc = (Map.tryFind v acc |> Option.defaultValue 0.0) - factor * c
            if abs nc < 1e-10 then Map.remove v acc else Map.add v nc acc)
            row.Coeffs
    let (rx, ry), (px, py) = row.Rhs, pivot.Rhs
    { Coeffs = coeffs; Rhs = (rx - factor * px, ry - factor * py) }
    
// Multiply a whole row by a number (used to make the pivot coefficient 1)
let scale (row: Row) (factor: float) : Row =
    let (rx, ry) = row.Rhs
    { Coeffs = row.Coeffs |> Map.map (fun _ c -> c * factor)
      Rhs = (rx * factor, ry * factor) }

// Step 1: remove every variable that already has a pivot
let substitute (pivots: Map<string, Row>) (row: Row) : Row =
    row.Coeffs
    |> Map.fold (fun r v _ ->
        match Map.tryFind v pivots, Map.tryFind v r.Coeffs with
        | Some pivot, Some c -> subtractScaled r c pivot
        | _ -> r) row

// Add one row to the set of pivots
let addRow (pivots: Map<string, Row>) (row: Row) : Map<string, Row> =
    let row = substitute pivots row
    if Map.isEmpty row.Coeffs then
        pivots                                   // redundant row: nothing new
    else
        // Step 2: pick any remaining variable, make its coefficient 1
        let (v, c) = row.Coeffs |> Map.toSeq |> Seq.head
        let newPivot = scale row (1.0 / c)
        // Step 3: remove v from all existing pivot rows
        let cleaned =
            pivots |> Map.map (fun _ p ->
                match Map.tryFind v p.Coeffs with
                | Some c -> subtractScaled p c newPivot
                | None -> p)
        Map.add v newPivot cleaned

let part2 (input: string) : int64 =
    let pivots = parseInput2 input |> List.fold addRow Map.empty
    let (x, y) = pivots.["X"].Rhs
    printfn "X position: %d,%d" (int (round x)) (int (round y))

    0L