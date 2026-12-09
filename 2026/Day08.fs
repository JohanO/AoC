module Year2026.Day08

open System
open AoC

type Input = {
    Seed: string
    PasswordStart: int
    PasswordLength: int
}

let parseInput (input: string) : Input =
    let lines = input.Split([|'\n'; '\r'|], StringSplitOptions.RemoveEmptyEntries)
    let seedLine = lines.[0]
    let passwordStartLine = lines.[1]
    let passwordLengthLine = lines.[2]
    let seed = seedLine.Substring(seedLine.IndexOf(":") + 1).Trim()
    let passwordStart = Int32.Parse(passwordStartLine.Substring(passwordStartLine.IndexOf(":") + 1).Trim())
    let passwordLength = Int32.Parse(passwordLengthLine.Substring(passwordLengthLine.IndexOf(":") + 1).Trim())
    { Seed = seed; PasswordStart = passwordStart; PasswordLength = passwordLength }

let rec unfoldPassword (seed: string) (n: int) (length: int) : string =
    if seed.Length >= length then
        seed
    else
        let revPart = seed.Substring(n - 1, n) |> Seq.rev |> Seq.toArray |> String
        unfoldPassword (seed + revPart) (n + 1) length

let part1 (input: string) : int64 = 
    let i = parseInput input
    let fullPassword = unfoldPassword i.Seed 1 (i.PasswordStart + i.PasswordLength)
    fullPassword.Substring(i.PasswordStart - 1, i.PasswordLength)
    |> printfn "%s"

    0L


let findN len0 (zpos: int64) : int64 =
    ceil((-1.0 + sqrt(1.0 + 8.0 * (float (zpos - len0 + 1L)))) / 2.0) |> int64


let rec findChar (seed: string) (opos: int64) : char =
    let len0 = seed.Length |> int64
    if opos <= len0 then
        seed.[int (opos - 1L)]
    else
        let n = findN len0 (opos - 1L)
        let j = opos - len0 - n * (n - 1L) / 2L   // 1-based position inside step n's block, 1..n
        findChar seed (2L * n - j)

let part2 (input: string) : int64 = 
    let i = parseInput input

    let offset = 100000000000000L
    [ (int64 i.PasswordStart + offset) .. (int64 i.PasswordStart + int64 i.PasswordLength - 1L + offset) ]
    |> List.map (findChar i.Seed)
    |> List.toArray
    |> String
    |> printfn "%s"

    0L
