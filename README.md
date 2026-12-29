# AoC

My [Advent of Code](https://adventofcode.com) solutions in F#.

## Running

Open `AoC.slnx` in Visual Studio, pick a launch profile next to the Start button and press F5
(or Ctrl+F5 to run without the debugger).

| Profile | What it does |
|---|---|
| Current puzzle | Runs the solution file you edited (saved) most recently |
| Current puzzle (example input) | Same, with the example input |
| Interactive | Prompt where you can type any command below, for example `2024 3` |
| Status | Shows which puzzles are solved and refreshes the table below |

From a terminal, put the command after `dotnet run --`, for example `dotnet run -- 2025 8 --example`.

| Command | What it does |
|---|---|
| `<year> <day>` | Run a puzzle |
| *(nothing)* | Run the solution file edited most recently |
| `--example`, `--file <path>`, `--part <1\|2>` | Options for the two commands above |
| `all [year]` | Run every solution that has an input file |
| `new <year> <day>` | Create a solution. In December, `new` alone means today's puzzle |
| `status` | Show the overview and refresh this README |
| `stars <year> <day> <0\|1\|2>` | Record your stars for a puzzle |
| `sync [year]` | Read your stars from adventofcode.com |
| `fetch <year> <day>` | Download a puzzle input |

For timing, use the Release configuration (`dotnet run -c Release -- 2025 8`).

## Solutions

`new` creates `<year>/Day<dd>.fs`, adds it to `AoC.fsproj` and creates its input files.
The runner finds solutions by name, so there is nothing to register. A solution is a module named
`Year<yyyy>.Day<dd>` with `part1` and `part2` functions that take the input as a string:

```fsharp
let part1 (input: string) : int64 = ...
```

Change the return type to whatever the answer is. A part can also return `unit` and print for itself.
The input has LF line endings and no trailing newline. `Input.lines input` splits it into lines.
Don't read files in a solution, and don't compute from the input in top-level values.

## Formatting

The code is formatted with [Fantomas](https://fsprojects.github.io/fantomas/), using its default style.
It is a local .NET tool, with the version pinned in `dotnet-tools.json`.

```powershell
dotnet tool restore        # once after cloning
dotnet fantomas .          # format all files
dotnet fantomas --check .  # list unformatted files without changing them
```

Visual Studio doesn't run Fantomas by itself. To format the open file from Visual Studio, add an entry
under **Tools > External Tools**:

| Field | Value |
|---|---|
| Title | Fantomas: format file |
| Command | `dotnet` |
| Arguments | `fantomas "$(ItemPath)"` |
| Initial directory | `$(SolutionDir)` |

Select **Use Output window**, and save the file before running it.

## Puzzle inputs

| File | Content |
|---|---|
| `inputs/<year>/day<dd>.txt` | Your puzzle input |
| `inputs/<year>/day<dd>.example.txt` | The example from the puzzle text |

`inputs/` is ignored by git, because Advent of Code
[asks you not to publish](https://adventofcode.com/about#faq_copying) inputs or puzzle texts.
This means you need your own backup, or you can download the inputs again.

You can paste inputs into those files yourself. To have them downloaded automatically, log in on
adventofcode.com, copy the value of the `session` cookie (browser developer tools, under cookies) and
save it in `%USERPROFILE%\.aoc-session` or in the `AOC_SESSION` environment variable.
The cookie works like a password, so keep it out of the repository.

A missing input is then downloaded when first needed and never downloaded again.
The site's [automation guidelines](https://www.reddit.com/r/adventofcode/wiki/faqs/automation) ask
tools to include contact details in the User-Agent. Set `AOC_USER_AGENT` to do that.

## Progress

Stars are stored in [`progress.txt`](progress.txt), separately from the code, so puzzles whose code
has been lost still count. Update it with `stars`, `sync` or by hand followed by `status`.
Don't edit the table below by hand.

<!-- progress:start -->
★★ both stars, ★☆ first star, · not solved. A linked cell has its code in this repo.

| Day | 2026 | 2025 | 2024 | 2023 | 2022 | 2021 | 2020 | 2019 | 2018 | 2017 | 2016 | 2015 |
|---:|:---:|:---:|:---:|:---:|:---:|:---:|:---:|:---:|:---:|:---:|:---:|:---:|
| 1 | [★★](2026/Day01.fs) | [★★](2025/Day01.fs) | [★★](2024/Day01.fs) | · | · | ★★ | ★★ | ★★ | · | · | · | [★★](2015/Day01.fs) |
| 2 | [★★](2026/Day02.fs) | [★★](2025/Day02.fs) | [★★](2024/Day02.fs) | · | · | ★★ | ★★ | ★★ | · | · | · | [★★](2015/Day02.fs) |
| 3 | [★★](2026/Day03.fs) | [★★](2025/Day03.fs) | [★★](2024/Day03.fs) | · | · | ★★ | ★★ | ★★ | · | · | · | [★★](2015/Day03.fs) |
| 4 | [★★](2026/Day04.fs) | [★★](2025/Day04.fs) | [★★](2024/Day04.fs) | · | · | · | ★★ | ★★ | · | · | · | [★★](2015/Day04.fs) |
| 5 | [★★](2026/Day05.fs) | [★★](2025/Day05.fs) | [★★](2024/Day05.fs) | · | · | · | ★★ | ★★ | · | · | · | [★★](2015/Day05.fs) |
| 6 | [★★](2026/Day06.fs) | [★★](2025/Day06.fs) | [★★](2024/Day06.fs) | · | · | · | ★★ | ★★ | · | · | · | [★★](2015/Day06.fs) |
| 7 | [★★](2026/Day07.fs) | [★★](2025/Day07.fs) | [★★](2024/Day07.fs) | · | · | · | ★★ | ★★ | · | · | · | [★★](2015/Day07.fs) |
| 8 | [★★](2026/Day08.fs) | [★★](2025/Day08.fs) | [★★](2024/Day08.fs) | · | · | · | ★★ | ★★ | · | · | · | [★★](2015/Day08.fs) |
| 9 | [★★](2026/Day09.fs) | · | [★★](2024/Day09.fs) | · | · | · | ★★ | ★★ | · | · | · | [★★](2015/Day09.fs) |
| 10 | [★★](2026/Day10.fs) | · | [★★](2024/Day10.fs) | · | · | · | ★★ | · | · | · | · | [★★](2015/Day10.fs) |
| 11 | [★★](2026/Day11.fs) | · | [★☆](2024/Day11.fs) | · | · | · | ★★ | · | · | · | · | [★★](2015/Day11.fs) |
| 12 | [★★](2026/Day12.fs) | · | · | · | · | · | ★★ | · | · | · | · | [★★](2015/Day12.fs) |
| 13 |  |  | · | · | · | · | ★★ | · | · | · | · | [★★](2015/Day13.fs) |
| 14 |  |  | · | · | · | · | ★★ | · | · | · | · | [★★](2015/Day14.fs) |
| 15 |  |  | · | · | · | · | · | · | · | · | · | [★★](2015/Day15.fs) |
| 16 |  |  | · | · | · | · | · | · | · | · | · | [★★](2015/Day16.fs) |
| 17 |  |  | · | · | · | · | · | · | · | · | · | · |
| 18 |  |  | · | · | · | · | · | · | · | · | · | · |
| 19 |  |  | · | · | · | · | · | · | · | · | · | · |
| 20 |  |  | · | · | · | · | · | · | · | · | · | · |
| 21 |  |  | · | · | · | · | · | · | · | · | · | · |
| 22 |  |  | · | · | · | · | · | · | · | · | · | · |
| 23 |  |  | · | · | · | · | · | · | · | · | · | · |
| 24 |  |  | · | · | · | · | · | · | · | · | · | · |
| 25 |  |  | · | · | · | · | · | · | · | · | · | · |
| **Stars** | 24/24 | 16/24 | 21/50 | 0/50 | 0/50 | 6/50 | 28/50 | 18/50 | 0/50 | 0/50 | 0/50 | 32/50 |

**Total: 145 of 548 stars**
<!-- progress:end -->
