/// Puzzle identity, calendar rules and the location of files in the repository.
module AoC.Workspace

open System
open System.IO

type Puzzle = { Year: int; Day: int }

let firstYear = 2015

/// Advent of Code has 12 puzzles per year from 2025, and 25 before that.
let dayCount year = if year >= 2025 then 12 else 25

let isValid p =
    p.Year >= firstYear && p.Day >= 1 && p.Day <= dayCount p.Year

/// Puzzles unlock at midnight US Eastern time (UTC-5).
let unlockTime p =
    DateTimeOffset(p.Year, 12, p.Day, 0, 0, 0, TimeSpan.FromHours -5.0)

let isUnlocked p = DateTimeOffset.UtcNow >= unlockTime p

/// The most recent year with at least one unlocked puzzle.
let latestYear () =
    let year = DateTime.UtcNow.Year

    if isUnlocked { Year = year; Day = 1 } then
        year
    else
        year - 1

/// The repository root, found by searching upwards from the build output.
/// This makes the runner independent of the current working directory.
let root =
    let rec find (dir: DirectoryInfo) =
        if isNull dir then
            failwith "Could not find AoC.fsproj above the program directory."
        elif File.Exists(Path.Combine(dir.FullName, "AoC.fsproj")) then
            dir.FullName
        else
            find dir.Parent

    find (DirectoryInfo AppContext.BaseDirectory)

let path (parts: string list) =
    Path.Combine(Array.ofList (root :: parts))

let relative (file: string) = Path.GetRelativePath(root, file)

let inputPath p =
    path [ "inputs"; string p.Year; $"day%02d{p.Day}.txt" ]

let examplePath p =
    path [ "inputs"; string p.Year; $"day%02d{p.Day}.example.txt" ]

let sourcePath p =
    path [ string p.Year; $"Day%02d{p.Day}.fs" ]
