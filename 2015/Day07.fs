module Year2015.Day07

open System
open AoC

type ValueRef =
    | Name of string
    | Value of uint16

type Operation =
    | Source of uint16
    | Not of string
    | RShift of string * int
    | LShift of string * int
    | And of ValueRef * ValueRef
    | Or of ValueRef * ValueRef
    | PassThrough of string

let parseValueRef (s: string) : ValueRef =
    match UInt16.TryParse(s) with
    | true, value -> Value value
    | false, _ -> Name s

let parse (input: string) : Map<string, Operation> =
    input.Split([| '\n' |], StringSplitOptions.RemoveEmptyEntries)
    |> Array.map (fun line ->
        match line.Split(' ', StringSplitOptions.RemoveEmptyEntries) with
        | [| src; "->"; dest |] ->
            match UInt16.TryParse(src) with
            | true, value -> dest, Source(value)
            | false, _ -> dest, PassThrough(src)
        | [| "NOT"; src; "->"; dest |] -> dest, Not(src)
        | [| src1; "AND"; src2; "->"; dest |] -> dest, And(parseValueRef src1, parseValueRef src2)
        | [| src1; "OR"; src2; "->"; dest |] -> dest, Or(parseValueRef src1, parseValueRef src2)
        | [| src; "LSHIFT"; shift; "->"; dest |] -> dest, LShift(src, int shift)
        | [| src; "RSHIFT"; shift; "->"; dest |] -> dest, RShift(src, int shift)
        | _ -> failwith "Invalid instruction format")
    |> Map.ofArray

let findValue name (values: Map<string, uint16>) (operations: Map<string, Operation>)  =

    let updateValue src name f values =
        let value = Map.find src values
        Map.add name (f value) values

    let updateValue2 src1 src2 name f values =
        let value1 = Map.find src1 values
        let value2 = Map.find src2 values
        Map.add name (f value1 value2) values

    let rec eval name (values: Map<string, uint16>) =
        match values.ContainsKey(name) with
        | true -> values
        | false ->
            match Map.find name operations with
            | Source(value) -> values |> Map.add name value
            | PassThrough(src) -> values |> eval src |> updateValue src name id
            | Not(src) -> values |> eval src |> updateValue src name (~~~)
            | LShift(src, shift) -> values |> eval src |> updateValue src name (fun v -> v <<< shift)
            | RShift(src, shift) -> values |> eval src |> updateValue src name (fun v -> v >>> shift)
            | And(Name src1, Name src2) -> values |> eval src1 |> eval src2 |> updateValue2 src1 src2 name (fun v1 v2 -> v1 &&& v2)
            | And(Name src1, Value v2) -> values |> eval src1 |> updateValue src1 name (fun v1 -> v1 &&& v2)
            | And(Value v1, Name src2) -> values |> eval src2 |> updateValue src2 name (fun v2 -> v1 &&& v2)
            | And(Value v1, Value v2) -> values |> Map.add name (v1 &&& v2)
            | Or(Name src1, Name src2) -> values |> eval src1 |> eval src2 |> updateValue2 src1 src2 name (fun v1 v2 -> v1 ||| v2)
            | Or(Name src1, Value v2) -> values |> eval src1 |> updateValue src1 name (fun v1 -> v1 ||| v2)
            | Or(Value v1, Name src2) -> values |> eval src2 |> updateValue src2 name (fun v2 -> v1 ||| v2)
            | Or(Value v1, Value v2) -> values |> Map.add name (v1 ||| v2)
    
    eval name values

let part1 (input: string) : int64 =
    parse input
    |> findValue "a" Map.empty<string, uint16>
    |> Map.find "a" |> int64

let part2 (input: string) : int64 = 
    parse input
    |> findValue "a" (Map.ofArray [| ("b", 16076us) |])
    |> Map.find "a" |> int64
