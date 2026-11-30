/// Creates the files for a new puzzle.
module AoC.Scaffold

open System.IO
open AoC.Workspace

let private marker = "<!-- New solutions are added above this line -->"

let private template puzzle =
    [
        sprintf "module Year%d.Day%02d" puzzle.Year puzzle.Day
        ""
        "open System"
        "open AoC"
        ""
        "let part1 (input: string) : int64 = raise (NotImplementedException())"
        ""
        "let part2 (input: string) : int64 = raise (NotImplementedException())"
        ""
    ]
    |> String.concat "\r\n"

let private createFile (file: string) (content: string) =
    if not (File.Exists file) then
        Directory.CreateDirectory(Path.GetDirectoryName file) |> ignore
        File.WriteAllText(file, content)
        printfn "Created %s" (relative file)

/// F# compiles files in the order listed in the project, so each new file is added there.
let private addToProject puzzle =
    let projectFile = path [ "AoC.fsproj" ]
    let project = File.ReadAllText projectFile
    let entry = sprintf "<Compile Include=\"%d\\Day%02d.fs\" />" puzzle.Year puzzle.Day

    if not (project.Contains entry) then
        if not (project.Contains marker) then
            failwith $"AoC.fsproj is missing the line '{marker}'."

        let newline = if project.Contains "\r\n" then "\r\n" else "\n"
        File.WriteAllText(projectFile, project.Replace(marker, entry + newline + "    " + marker))
        printfn "Added the file to AoC.fsproj"

/// Existing files are never overwritten.
let create puzzle =
    if not (isValid puzzle) then
        failwith $"{puzzle.Year} day {puzzle.Day} is not an Advent of Code puzzle."

    let source = sourcePath puzzle

    if File.Exists source then
        printfn "%s already exists and was left unchanged" (relative source)

    createFile source (template puzzle)
    addToProject puzzle
    createFile (examplePath puzzle) ""

    if AocClient.hasSession () && isUnlocked puzzle then
        // A failed download should not stop you from working on the puzzle.
        try
            AocClient.fetchInput puzzle
        with ex ->
            eprintfn "Could not download the input: %s" ex.Message

    createFile (inputPath puzzle) ""
