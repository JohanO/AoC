module Year2015.Day08

open System
open AoC

let parse (input: string) : (string * string) list =
    input.Split([|'\n'|], StringSplitOptions.RemoveEmptyEntries)
    |> Array.map (fun s -> s, s)
    |> Array.toList

let ignoreDoubleQuotes (s: string, c: string) =  s, c.TrimStart('"').TrimEnd('"')

let ignoreEscapses (s:string, c: string) =
    s, c.Replace("\\\\", "a").Replace("\\\"", "a")

let ignoreHexEscapes (s:string, c: string) =
    s, c.Length - (c.Length - c.Replace("\\x", "X").Length) * 3

let part1 (input: string) : int64 = 
    parse input
    |> List.map (ignoreDoubleQuotes >> ignoreEscapses >> ignoreHexEscapes)
    |> List.sumBy (fun (s, l) -> s.Length - l)
    |> int64


let expandDoubleQuotes (s: string, c: string) =  s, c.Replace("\"", "aa")

let expandEscapses (s:string, c: string) =
    s, c.Replace("\\", "aa")

let expandHexEscapes (s:string, c: string) =
    s, c.Replace("\\x", "xx")

let part2 (input: string) : int64 = 
    parse input
    |> List.map (expandDoubleQuotes >> expandEscapses >> expandHexEscapes)
    |> List.sumBy (fun (o, e) -> e.Length - o.Length + 2)
    |> int64
