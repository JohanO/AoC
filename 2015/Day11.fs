module Year2015.Day11

let parse input = input |> Seq.toArray

let base26Inc (s: char array) : char array =
    let rec inc (s: char array) (i: int) : char array =
        if i < 0 then
            Array.append [| 'a' |] s
        else
            let c = s.[i]

            if c = 'z' then
                s.[i] <- 'a'
                inc s (i - 1)
            else
                s.[i] <- char (int c + 1)
                s

    inc s (Array.length s - 1)

let isValid (s: char array) : bool =

    let hasStraight (s: char array) : bool =
        let rec checkStraight (i: int) : bool =
            if i > Array.length s - 3 then
                false
            else
                let c1 = s.[i]
                let c2 = s.[i + 1]
                let c3 = s.[i + 2]

                if int c2 = int c1 + 1 && int c3 = int c2 + 1 then
                    true
                else
                    checkStraight (i + 1)

        checkStraight 0

    let hasAllowedChars (s: char array) : bool =
        not (Array.exists (fun c -> c = 'i' || c = 'o' || c = 'l') s)

    let hasTwoPairs (s: char array) : bool =
        let rec checkPairs (i: int) (count: int) : bool =
            if count >= 2 then
                true
            elif i > Array.length s - 2 then
                false
            else if s.[i] = s.[i + 1] then
                checkPairs (i + 2) (count + 1)
            else
                checkPairs (i + 1) count

        checkPairs 0 0

    hasStraight s && hasAllowedChars s && hasTwoPairs s

let rec findNext s =
    if isValid s then s else findNext (base26Inc s)

let part1 (input: string) : int64 =
    parse input |> base26Inc |> findNext |> (fun s -> new string (s) |> printf "%s")

    0L

let part2 (input: string) : int64 =
    parse input
    |> base26Inc
    |> findNext
    |> base26Inc
    |> findNext
    |> (fun s -> new string (s) |> printf "%s")

    0L
