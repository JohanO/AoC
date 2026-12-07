module Year2026.Day04

open System
open AoC

type Color =
    | Red
    | Orange
    | Yellow
    | Green
    | Blue
    | Violet

type Bar = Color option

type Barcode = Bar array
type Instruction = Bar array

let parse (input: string) : Barcode[] =
    input.Split("\n")
    |> Array.map (fun line ->
        line.ToCharArray()
        |> Array.map (fun c ->
            match c with
            | 'r' -> Some Red
            | 'o' -> Some Orange
            | 'y' -> Some Yellow
            | 'g' -> Some Green
            | 'b' -> Some Blue
            | 'v' -> Some Violet
            | _ -> None))

let matchInstruction (barcode: Barcode) (instruction: Instruction) : Instruction option =
    let matchColor (color: Bar) (inst: Bar) : Bar option =
        match color, inst with
        | Some c, Some i when c = i -> Some inst
        | Some _, Some _ -> None
        | None, Some _ -> Some inst
        | Some _, None -> Some color
        | None, None -> Some None

    let matchChunk (chunk: Barcode) (instruction: Instruction) : Instruction option =
        Array.indexed chunk
        |> Array.fold
            (fun acc (i, b) ->
                match acc with
                | None -> None
                | Some instr ->
                    match matchColor b instruction.[i] with
                    | Some inst -> Some(Array.append instr [| inst |])
                    | None -> None)
            (Some [||])


    Array.chunkBySize (instruction.Length) barcode
    |> Array.fold
        (fun acc chunk ->
            match acc with
            | None -> None
            | Some instr -> matchChunk chunk instr)
        (Some instruction)


let rec findInstructionLength il (barcode: Barcode) =
    let instruction = Array.init (int il) (fun i -> barcode.[i])

    match matchInstruction barcode instruction with
    | Some _ -> il
    | None -> findInstructionLength (il + 1L) barcode

let part1 (input: string) : int64 =
    parse input |> Array.map (findInstructionLength 1L) |> Array.sum

let part2 (input: string) : int64 =
    parse input
    |> Array.fold (fun acc barcode -> Array.append acc barcode) [||]
    |> findInstructionLength 1L
