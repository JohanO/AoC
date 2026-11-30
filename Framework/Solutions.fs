/// Finds solutions by convention, so there is no list of solutions to maintain.
/// A solution is a module named YearYYYY.DayDD with functions `part1` and/or `part2`
/// that each take the puzzle input as a string. A part either returns its answer,
/// or returns unit and prints the answer itself.
module AoC.Solutions

open System
open System.Reflection
open System.Text.RegularExpressions
open AoC.Workspace

type Solution =
    {
        Puzzle: Puzzle
        Parts: (int * (string -> obj)) list
    }

let private tryPart (moduleType: Type) (number: int) =
    let found =
        moduleType.GetMethod($"part{number}", BindingFlags.Public ||| BindingFlags.Static, [| typeof<string> |])

    match found with
    | null -> None
    | m ->
        let solve (input: string) =
            m.Invoke(null, BindingFlags.DoNotWrapExceptions, null, [| box input |], null)

        Some(number, solve)

let all: Map<Puzzle, Solution> =
    Assembly.GetExecutingAssembly().GetTypes()
    |> Seq.choose (fun t ->
        let m = Regex.Match(string t.FullName, @"^Year(\d{4})\.Day(\d{2})$")

        if m.Success then
            let puzzle =
                {
                    Year = int m.Groups[1].Value
                    Day = int m.Groups[2].Value
                }

            Some(
                puzzle,
                {
                    Puzzle = puzzle
                    Parts = List.choose (tryPart t) [ 1; 2 ]
                }
            )
        else
            None)
    |> Map.ofSeq
