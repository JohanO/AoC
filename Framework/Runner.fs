/// Runs solutions against their input files.
module AoC.Runner

open System
open System.Diagnostics
open System.IO
open AoC.Workspace

type InputSource =
    | Real
    | Example
    | CustomFile of string

let private readInput puzzle source =
    let file =
        match source with
        | Real ->
            if AocClient.hasSession () then
                AocClient.fetchInput puzzle

            inputPath puzzle
        | Example -> examplePath puzzle
        | CustomFile f -> Path.GetFullPath(f, root)

    let content =
        if File.Exists file then
            Input.normalize (File.ReadAllText file)
        else
            ""

    if content = "" then
        let hint =
            match source with
            | Real -> " Paste your input into that file, or set up a session cookie to download it."
            | _ -> ""

        failwith $"Missing or empty input file: {file}.{hint}"

    printfn "Input: %s" (relative file)
    content

let private runPart (input: string) (number: int, solve: string -> obj) =
    let timer = Stopwatch.StartNew()

    try
        let answer = solve input
        let elapsed = sprintf "(%.1f ms)" timer.Elapsed.TotalMilliseconds

        match answer with
        // A unit result: the solution has printed its own answer.
        | null -> printfn "Part %d done %s" number elapsed
        | value ->
            let text = string value
            let separator = if text.Contains '\n' then "\n" else " "
            printfn "Part %d:%s%s  %s" number separator text elapsed

        true
    with
    | :? NotImplementedException ->
        printfn "Part %d: not implemented yet" number
        true
    | ex ->
        eprintfn "Part %d failed: %O" number ex
        false

/// Runs one puzzle. Returns false if any part failed.
let run puzzle source (onlyPart: int option) =
    match Solutions.all.TryFind puzzle with
    | None ->
        failwith
            $"There is no solution for {puzzle.Year} day {puzzle.Day}. Create one with: new {puzzle.Year} {puzzle.Day}"
    | Some solution ->
        printfn "== %d day %d ==" puzzle.Year puzzle.Day

        let parts =
            solution.Parts
            |> List.filter (fun (number, _) -> onlyPart |> Option.forall ((=) number))

        if parts.IsEmpty then
            failwith "Found no matching part. Parts must be functions named part1 or part2 that take one string."

        let input = readInput puzzle source
        // Every part is run, even if an earlier one fails.
        let results = parts |> List.map (runPart input)
        List.forall id results

/// The solution whose file was edited most recently, normally the one you are working on.
let currentPuzzle () =
    if Solutions.all.IsEmpty then
        failwith "There are no solutions yet. Create one with: new <year> <day>"

    Solutions.all.Keys
    |> Seq.maxBy (fun p ->
        let file = sourcePath p

        let edited =
            if File.Exists file then
                File.GetLastWriteTimeUtc file
            else
                DateTime.MinValue

        edited, p)
