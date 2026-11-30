/// The only code that talks to adventofcode.com. Requests are made only when needed,
/// and downloaded inputs are kept on disk so each one is fetched once.
module AoC.AocClient

open System
open System.IO
open System.Net
open System.Net.Http
open System.Text.RegularExpressions
open AoC.Workspace

let private sessionFile =
    Path.Combine(Environment.GetFolderPath Environment.SpecialFolder.UserProfile, ".aoc-session")

/// The session cookie is a password. It is read from outside the repository so it can't be committed.
let private trySession () =
    match Environment.GetEnvironmentVariable "AOC_SESSION" with
    | value when not (String.IsNullOrWhiteSpace value) -> Some(value.Trim())
    | _ when File.Exists sessionFile -> Some((File.ReadAllText sessionFile).Trim())
    | _ -> None

let hasSession () = (trySession ()).IsSome

let private sessionHelp =
    "No session cookie found. Log in on adventofcode.com, copy the value of the 'session' cookie "
    + "(browser developer tools > Application or Storage > Cookies), and save it to "
    + sessionFile
    + " or in the AOC_SESSION environment variable."

let private get (url: string) =
    let session =
        match trySession () with
        | Some s -> s
        | None -> failwith sessionHelp

    use handler = new HttpClientHandler(UseCookies = false, AllowAutoRedirect = false)
    use client = new HttpClient(handler)

    use request =
        new HttpRequestMessage(HttpMethod.Get, "https://adventofcode.com" + url)

    request.Headers.Add("Cookie", $"session={session}")

    // The site asks automated tools to identify themselves. Set AOC_USER_AGENT to add contact details.
    let userAgent =
        match Environment.GetEnvironmentVariable "AOC_USER_AGENT" with
        | value when not (String.IsNullOrWhiteSpace value) -> value
        | _ -> "aoc-fsharp-runner/1.0"

    request.Headers.TryAddWithoutValidation("User-Agent", userAgent) |> ignore

    use response = client.Send request

    if response.StatusCode <> HttpStatusCode.OK then
        failwith $"adventofcode.com answered {int response.StatusCode} for {url}. Has the session cookie expired?"

    response.Content.ReadAsStringAsync().Result

/// Downloads the puzzle input, unless there already is a non-empty input file.
let fetchInput puzzle =
    let file = inputPath puzzle

    if not (File.Exists file) || FileInfo(file).Length = 0L then
        if not (isUnlocked puzzle) then
            let unlocks = (unlockTime puzzle).ToLocalTime().ToString("yyyy-MM-dd HH:mm")
            failwith $"{puzzle.Year} day {puzzle.Day} unlocks {unlocks} local time."

        let body = get $"/{puzzle.Year}/day/{puzzle.Day}/input"
        Directory.CreateDirectory(Path.GetDirectoryName file) |> ignore
        File.WriteAllText(file, body)
        printfn "Downloaded %s" (relative file)

/// Reads (day, stars) for one year from your calendar page.
let fetchStars (year: int) =
    let html = get $"/{year}"

    if not (html.Contains "/auth/logout") then
        failwith "The calendar page is not logged in. Has the session cookie expired?"

    let days =
        [
            for m in Regex.Matches(html, "aria-label=\"Day (\\d+)(?:, (one star|two stars))?\"") do
                let stars =
                    match m.Groups[2].Value with
                    | "two stars" -> 2
                    | "one star" -> 1
                    | _ -> 0

                yield int m.Groups[1].Value, stars
        ]

    if days.IsEmpty then
        failwith $"Found no days on the {year} calendar page. The page layout may have changed."

    days |> List.filter (fun (day, _) -> isValid { Year = year; Day = day })
