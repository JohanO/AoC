module Year2026.Day11

open System
open AoC

type Condition =
    | LessThan of int64
    | GreaterThan of int64

type Operation =
    | Add of int64
    | Subtract of int64

type Statement =
    {
        Op: Operation
        Cond: Condition option
    }

let parseInput(input: string) : Statement list =
    input.Split([| '\n'; '\r' |], StringSplitOptions.RemoveEmptyEntries)
    |> Array.map(fun line ->
        match line.Split(' ', StringSplitOptions.RemoveEmptyEntries) with
        | [| "acc"; "="; "acc"; "+"; v |] -> { Op = Add (int64 v); Cond = None }
        | [| "acc"; "="; v; "-"; "acc" |] -> { Op = Subtract (int64 v); Cond = None }
        | [| "acc"; "="; "acc"; "+"; v; "if"; "acc"; "<"; c |] -> { Op = Add (int64 v); Cond = Some (LessThan (int64 c)) }
        | [| "acc"; "="; "acc"; "+"; v; "if"; "acc"; ">"; c |] -> { Op = Add (int64 v); Cond = Some (GreaterThan (int64 c)) }
        | [| "acc"; "="; v; "-"; "acc"; "if"; "acc"; "<"; c |] -> { Op = Subtract (int64 v); Cond = Some (LessThan (int64 c)) }
        | [| "acc"; "="; v; "-"; "acc"; "if"; "acc"; ">"; c |] -> { Op = Subtract (int64 v); Cond = Some (GreaterThan (int64 c)) }
        | _ -> failwithf "Invalid statement: %s" line)
    |> Array.toList

let exec acc statement =
    match statement with
    | { Op = Add v; Cond = None } -> acc + v
    | { Op = Subtract v; Cond = None } -> v - acc
    | { Op = Add v; Cond = Some (LessThan c) } -> if acc < c then acc + v else acc
    | { Op = Add v; Cond = Some (GreaterThan c) } -> if acc > c then acc + v else acc
    | { Op = Subtract v; Cond = Some (LessThan c) } -> if acc < c then v - acc else acc
    | { Op = Subtract v; Cond = Some (GreaterThan c) } -> if acc > c then v - acc else acc

let part1 (input: string) : int64 = 
    parseInput input
    |> List.fold exec 2026L    


// A piece of the number line after running part of the program:
// every acc value in Lo..Hi is reached by exactly `Count` different starting locations.
type Piece = { Lo: int64; Hi: int64; Count: int64 }

// Run one operation on a whole piece.
// acc + v shifts both ends; v - acc mirrors the range, so the ends swap.
let applyOp op piece =
    match op with
    | Add v -> { piece with Lo = piece.Lo + v; Hi = piece.Hi + v }
    | Subtract v -> { piece with Lo = v - piece.Hi; Hi = v - piece.Lo }

// Pieces can overlap after a conditional (two different input ranges landing on the same outputs).
// Turn them into non-overlapping pieces whose counts add up where they overlap.
// Each piece becomes two events: "+Count starts at Lo" and "-Count starts after Hi".
// Sweeping the events left to right, the running total is the count of the current stretch.
let merge (pieces: Piece list) =
    let events =
        pieces
        |> List.collect (fun p -> [ (p.Lo, p.Count); (p.Hi + 1L, -p.Count) ])
        |> List.groupBy fst                                  // several events can share a position
        |> List.map (fun (pos, es) -> pos, List.sumBy snd es)
        |> List.sortBy fst
    let rec sweep events count start acc =
        match events with
        | [] -> List.rev acc
        | (pos, delta) :: rest ->
            // Close the stretch start..pos-1 if anything lives there
            let acc =
                if count > 0L && pos > start then { Lo = start; Hi = pos - 1L; Count = count } :: acc
                else acc
            sweep rest (count + delta) pos acc
    sweep events 0L 0L []

// One instruction, forward, on every piece. Same shape as your revExec with yield:
// the part of the piece where the condition holds gets the operation, the rest passes through unchanged.
let stepForward pieces statement =
    pieces
    |> List.collect (fun p ->
        match statement.Cond with
        | None -> [ applyOp statement.Op p ]
        | Some (LessThan c) ->
            [ if p.Lo < c then applyOp statement.Op { p with Hi = min p.Hi (c - 1L) }  // part below c: runs
              if p.Hi >= c then { p with Lo = max p.Lo c } ]                           // part at/above c: skipped
        | Some (GreaterThan c) ->
            [ if p.Hi > c then applyOp statement.Op { p with Lo = max p.Lo (c + 1L) }  // part above c: runs
              if p.Lo <= c then { p with Hi = min p.Hi c } ])                          // part at/below c: skipped
    |> merge

let countLocations target prog =
    // Start with "every location", each reached once. Must be far beyond any number in the input.
    let big = 1_000_000_000_000_000_000L
    prog
    |> List.fold stepForward [ { Lo = -big; Hi = big; Count = 1L } ]
    |> List.filter (fun p -> p.Lo <= target && target <= p.Hi)
    |> List.sumBy (fun p -> p.Count)

let part2 (input: string) : int64 =
    parseInput input |> countLocations 2026L
