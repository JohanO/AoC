module Year2026.Day05

open System
open AoC

type Operation =
    | Append of int
    | Multiply of int
    | Divide of int
    | Replace of string*string
    | Octal
    | Backspace

let parse (input: string) : Operation[] =
    input.Split(" ", StringSplitOptions.RemoveEmptyEntries)
    |> Array.map (fun btn ->
        match btn.Substring(1, btn.Length - 2) with
        | "bksp" -> Backspace
        | "oct" -> Octal
        | s when s.StartsWith("*") -> s.Substring(1) |> int |> Multiply
        | s when s.StartsWith("/") -> s.Substring(1) |> int |> Divide
        | s when s.Contains("->") -> let parts = s.Split("->") in Replace (parts.[0], parts.[1])
        | s when Int32.TryParse(s) |> fst -> s |> int |> Append
        | _ -> failwithf "Invalid operation: %s" btn)

let execute value operation  =
    match operation with
    | Append n -> value * 10L + int64 n
    | Multiply n -> value * int64 n
    | Divide n -> value / int64 n
    | Replace (o, n) -> value.ToString().Replace(o.ToString(), n.ToString()) |> int64
    | Octal -> Convert.ToString(value, 8) |> int64
    | Backspace -> value / 10L

let part1 (input: string) : int64 =
    let btns = parse input
    seq {
        for i in [0 .. btns.Length - 1] do
            yield [ btns[i] ]
            for j in [0 .. btns.Length - 1] do
                yield [ btns[i]; btns[j] ]
                for k in [0 .. btns.Length - 1] do
                    yield [ btns[i]; btns[j]; btns[k] ]
    }
    |> Seq.map (Seq.fold execute 0L)
    |> Seq.distinct
    |> Seq.sum


let validOperation value operation =
    let newValue = execute value operation
    if newValue > 0L && newValue <= 9999L && newValue <> value then
        Some newValue
    else
        None

let part2 (input: string) : int64 =
    let btns = parse input
    let rec explore todo visited =
        match todo with
        | [] -> visited
        | value :: rest when Set.contains value visited -> explore rest visited
        | value :: rest ->
            let newValues = btns |> Array.choose (validOperation value) |> Array.toList
            explore (newValues @ rest) (Set.add value visited)
    explore [0L] Set.empty |> Seq.sum