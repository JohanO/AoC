/// Tracks which stars you have. This is separate from the code, because a puzzle
/// can be solved even if its solution has been lost.
module AoC.Progress

open System
open System.IO
open System.Text
open AoC.Workspace

let private progressFile = path [ "progress.txt" ]
let private readmeFile = path [ "README.md" ]
let private startMarker = "<!-- progress:start -->"
let private endMarker = "<!-- progress:end -->"

let private header =
    [
        "# Stars per puzzle. One line per year, one character per day, starting with day 1:"
        "#   2 = both stars, 1 = first star only, . = not solved"
        "# Edit by hand, or use the 'stars' and 'sync' commands."
    ]

let load () : Map<Puzzle, int> =
    if not (File.Exists progressFile) then
        Map.empty
    else
        File.ReadAllLines progressFile
        |> Seq.map (fun line -> line.Trim())
        |> Seq.filter (fun line -> line <> "" && not (line.StartsWith '#'))
        |> Seq.collect (fun line ->
            match line.Split(' ', StringSplitOptions.RemoveEmptyEntries) with
            | [| year; days |] when days.Length <= dayCount (int year) ->
                days
                |> Seq.mapi (fun i c ->
                    let stars =
                        match c with
                        | '2' -> 2
                        | '1' -> 1
                        | '.' -> 0
                        | _ -> failwith $"progress.txt: unexpected character '{c}' in year {year}."

                    { Year = int year; Day = i + 1 }, stars)
            | _ -> failwith $"progress.txt: could not read the line '{line}'.")
        |> Map.ofSeq

let private starsFor puzzle (progress: Map<Puzzle, int>) =
    progress |> Map.tryFind puzzle |> Option.defaultValue 0

/// Every year with a calendar, plus any year that has stars or code.
let private yearsToShow (progress: Map<Puzzle, int>) =
    [
        yield! [ firstYear .. latestYear () ]
        for puzzle in progress.Keys -> puzzle.Year
        for puzzle in Solutions.all.Keys -> puzzle.Year
    ]
    |> List.distinct
    |> List.sort

let private totals progress year =
    let earned =
        List.sum
            [
                for day in 1 .. dayCount year -> starsFor { Year = year; Day = day } progress
            ]

    earned, 2 * dayCount year

let private readmeTable progress =
    let text = StringBuilder()
    let line (s: string) = text.Append(s).Append('\n') |> ignore

    let row (cells: string list) =
        line ("| " + String.Join(" | ", cells) + " |")

    let years = yearsToShow progress |> List.rev
    let maxDay = years |> List.map dayCount |> List.max

    line "★★ both stars, ★☆ first star, · not solved. A linked cell has its code in this repo."
    line ""
    row ("Day" :: List.map string years)
    line ("|---:|" + String.replicate years.Length ":---:|")

    for day in 1..maxDay do
        let cell year =
            let puzzle = { Year = year; Day = day }

            if day > dayCount year then
                ""
            else
                let mark =
                    match starsFor puzzle progress with
                    | 2 -> "★★"
                    | 1 -> "★☆"
                    | _ -> "·"

                if Solutions.all.ContainsKey puzzle then
                    $"[{mark}]({year}/Day%02d{day}.fs)"
                else
                    mark

        row (string day :: List.map cell years)

    let sums = years |> List.map (totals progress)
    row ("**Stars**" :: [ for earned, possible in sums -> $"{earned}/{possible}" ])
    line ""
    line $"**Total: {List.sumBy fst sums} of {List.sumBy snd sums} stars**"
    text.ToString()

/// Regenerates the table between the markers in README.md.
let updateReadme progress =
    let original = File.ReadAllText readmeFile
    let readme = original.Replace("\r\n", "\n")
    let start = readme.IndexOf startMarker
    let stop = readme.IndexOf endMarker

    if start < 0 || stop < start then
        failwith $"README.md must contain {startMarker} followed by {endMarker}."

    let updated =
        readme.Substring(0, start + startMarker.Length)
        + "\n"
        + readmeTable progress
        + readme.Substring stop

    // Compared without line endings, so a CRLF checkout doesn't count as a change.
    if updated <> readme then
        File.WriteAllText(readmeFile, updated)

let private save (progress: Map<Puzzle, int>) =
    let yearLines =
        progress.Keys
        |> Seq.map (fun p -> p.Year)
        |> Seq.distinct
        |> Seq.sort
        |> Seq.map (fun year ->
            let days =
                [|
                    for day in 1 .. dayCount year ->
                        match starsFor { Year = year; Day = day } progress with
                        | 0 -> '.'
                        | stars -> char (int '0' + stars)
                |]

            $"{year} {String days}")

    File.WriteAllLines(progressFile, Seq.append header yearLines)
    updateReadme progress

let setStars (changes: (Puzzle * int) list) =
    changes
    |> List.fold (fun progress (puzzle, stars) -> Map.add puzzle stars progress) (load ())
    |> save

/// Prints the overview. A '+' after the stars means the code is in the repo.
let print progress =
    let years = yearsToShow progress
    let maxDay = years |> List.map dayCount |> List.max
    printf "      "

    for day in 1..maxDay do
        printf "%2d  " day

    printfn " Stars"

    for year in years do
        printf "%d  " year

        for day in 1..maxDay do
            let puzzle = { Year = year; Day = day }

            if day > dayCount year then
                printf "    "
            else
                let text, color =
                    match starsFor puzzle progress with
                    | 2 -> "★★", ConsoleColor.Yellow
                    | 1 -> "★☆", ConsoleColor.DarkYellow
                    | _ -> " ·", ConsoleColor.DarkGray

                Console.ForegroundColor <- color
                printf "%s" text
                Console.ResetColor()
                printf "%s " (if Solutions.all.ContainsKey puzzle then "+" else " ")

        let earned, possible = totals progress year
        printfn " %d/%d" earned possible

    let sums = years |> List.map (totals progress)
    printfn ""
    printfn "Total: %d of %d stars. '+' means the code is in the repo." (List.sumBy fst sums) (List.sumBy snd sums)
