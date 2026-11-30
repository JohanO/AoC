open System
open System.IO
open AoC
open AoC.Workspace

let private usage =
    """
  <year> <day> [options]       Run a puzzle
  (nothing) [options]          Run the solution you edited most recently
      --example                Use inputs/<year>/dayDD.example.txt
      --file <path>            Use another input file (path relative to the repo)
      --part <1|2>             Run only one part
  all [year]                   Run every solution that has an input file
  new <year> <day>             Create a solution (in December, 'new' alone means today's)
  status                       Show solved puzzles and refresh README.md
  stars <year> <day> <0|1|2>   Record your stars for a puzzle
  sync [year]                  Read your stars from adventofcode.com (needs session cookie)
  fetch <year> <day>           Download a puzzle input (needs session cookie)
  interactive                  Type commands at a prompt
  help                         Show this text
"""

let private number (text: string) =
    match Int32.TryParse text with
    | true, n -> n
    | _ -> failwith $"Expected a number, got '{text}'. Use 'help' to see the commands."

let private puzzle year day =
    let p = { Year = number year; Day = number day }

    if not (isValid p) then
        failwith $"{p.Year} day {p.Day} is not an Advent of Code puzzle."

    p

let private todaysPuzzle () =
    // Puzzles follow US Eastern time (UTC-5).
    let now = DateTimeOffset.UtcNow.ToOffset(TimeSpan.FromHours -5.0)
    let today = { Year = now.Year; Day = now.Day }

    if now.Month <> 12 || not (isValid today) then
        failwith "There is no new puzzle today. Use: new <year> <day>"

    today

let rec private parseRunOptions source part args =
    match args with
    | [] -> source, part
    | "--example" :: rest -> parseRunOptions Runner.Example part rest
    | "--file" :: file :: rest -> parseRunOptions (Runner.CustomFile file) part rest
    | "--part" :: n :: rest -> parseRunOptions source (Some(number n)) rest
    | unknown :: _ -> failwith $"Unknown option '{unknown}'. Use 'help' to see the commands."

let private run puzzle options =
    let source, part = parseRunOptions Runner.Real None options
    if Runner.run puzzle source part then 0 else 1

/// Only uses inputs already on disk, so it never sends a burst of downloads.
let private runAll year =
    let results =
        [
            for p in Solutions.all.Keys do
                if year |> Option.forall ((=) p.Year) then
                    let file = FileInfo(inputPath p)

                    if file.Exists && file.Length > 0L then
                        yield Runner.run p Runner.Real None
                    else
                        printfn "== %d day %d == skipped, no input file" p.Year p.Day
        ]

    if List.forall id results then 0 else 1

let private sync years =
    for year in years do
        let days = AocClient.fetchStars year
        Progress.setStars [ for day, stars in days -> { Year = year; Day = day }, stars ]
        printfn "%d: %d stars" year (List.sumBy snd days)
        // Be gentle with the server when reading several years.
        Threading.Thread.Sleep 1000

let private execute args =
    match args with
    | [] -> run (Runner.currentPuzzle ()) []
    | [ "help" ]
    | [ "--help" ] ->
        printfn "%s" usage
        0
    | (option: string) :: _ when option.StartsWith "--" -> run (Runner.currentPuzzle ()) args
    | [ "all" ] -> runAll None
    | [ "all"; year ] -> runAll (Some(number year))
    | "new" :: rest ->
        let p =
            match rest with
            | [] -> todaysPuzzle ()
            | [ year; day ] -> puzzle year day
            | _ -> failwith "Use: new <year> <day>"

        Scaffold.create p
        0
    | [ "status" ] ->
        let progress = Progress.load ()
        Progress.print progress
        Progress.updateReadme progress
        0
    | [ "stars"; year; day; count ] ->
        let stars = number count

        if stars < 0 || stars > 2 then
            failwith "Stars must be 0, 1 or 2."

        Progress.setStars [ puzzle year day, stars ]
        0
    | [ "sync" ] ->
        sync [ firstYear .. latestYear () ]
        0
    | [ "sync"; year ] ->
        sync [ number year ]
        0
    | [ "fetch"; year; day ] ->
        let p = puzzle year day
        AocClient.fetchInput p
        printfn "Input is in %s" (relative (inputPath p))
        0
    | year :: day :: options -> run (puzzle year day) options
    | _ -> failwith "Unknown command. Use 'help' to see the commands."

let private executeSafely args =
    try
        execute args
    with ex ->
        eprintfn "%s" ex.Message
        1

/// A prompt, so any command can be run from Visual Studio without editing launch settings.
/// New or changed code needs a rebuild: close the prompt and start again.
let private interactive () =
    printfn "%s" usage
    printfn "Type a command, for example '2025 8'. An empty line exits."

    let rec loop () =
        printf "\naoc> "

        match Console.ReadLine() with
        | null -> ()
        | line when String.IsNullOrWhiteSpace line -> ()
        | line ->
            line.Split(' ', StringSplitOptions.RemoveEmptyEntries)
            |> Array.toList
            |> executeSafely
            |> ignore

            loop ()

    loop ()
    0

[<EntryPoint>]
let main argv =
    Console.OutputEncoding <- Text.Encoding.UTF8

    match List.ofArray argv with
    | [ "interactive" ] -> interactive ()
    | args -> executeSafely args
