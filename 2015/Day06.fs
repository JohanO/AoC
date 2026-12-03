module Year2015.Day06

open System
open AoC

type Operation =
    | TurnOn
    | TurnOff
    | Toggle

type Instruction =
    {
        Operation: Operation
        Start: int * int
        End: int * int
    }

let parse (input: string) : Instruction[] = 
    input.Split([|'\n'|], StringSplitOptions.RemoveEmptyEntries)
    |> Array.map (fun line ->
        let parts = line.Split(' ')
        match parts.[0] with
        | "turn" ->
            let op = if parts.[1] = "on" then TurnOn else TurnOff
            let start = parts.[2].Split(',') |> Array.map int |> fun arr -> (arr.[0], arr.[1])
            let endPos = parts.[4].Split(',') |> Array.map int |> fun arr -> (arr.[0], arr.[1])
            { Operation = op; Start = start; End = endPos }
        | "toggle" ->
            let start = parts.[1].Split(',') |> Array.map int |> fun arr -> (arr.[0], arr.[1])
            let endPos = parts.[3].Split(',') |> Array.map int |> fun arr -> (arr.[0], arr.[1])
            { Operation = Toggle; Start = start; End = endPos }
        | _ -> failwith "Invalid instruction format"
    )

let part1 (input: string) : int64 = 
    let lights = Array2D.create 1000 1000 false

    let setLights (start: int * int) (endPos: int * int) value =
        for x in fst start .. fst endPos do
            for y in snd start .. snd endPos do
                lights.[x, y] <- value lights.[x, y]

    let executeInstruction (instr: Instruction) =
        match instr.Operation with
        | TurnOn -> setLights instr.Start instr.End (fun _ -> true)
        | TurnOff -> setLights instr.Start instr.End (fun _ -> false)
        | Toggle -> setLights instr.Start instr.End (fun v -> not v)

    parse input |> Array.iter executeInstruction
    
    lights |> Seq.cast<bool> |> Seq.sumBy (fun b -> if b then 1L else 0L)



let part2 (input: string) : int64 =
    let lights = Array2D.create 1000 1000 0

    let setLights (start: int * int) (endPos: int * int) value =
        for x in fst start .. fst endPos do
            for y in snd start .. snd endPos do
                lights.[x, y] <- value lights.[x, y]

    let executeInstruction (instr: Instruction) =
        match instr.Operation with
        | TurnOn -> setLights instr.Start instr.End (fun v -> v + 1)
        | TurnOff -> setLights instr.Start instr.End (fun v -> max 0 (v - 1))
        | Toggle -> setLights instr.Start instr.End (fun v -> v + 2)
    
    parse input |> Array.iter executeInstruction
    lights |> Seq.cast<int> |> Seq.sumBy int64
