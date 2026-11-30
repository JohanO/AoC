module Year2015.Day01

let nextFloor current c =
    if c = '(' then current + 1 else current - 1

let part1 (input: string) = input |> Seq.fold nextFloor 0

let part2 (input: string) =
    input
    |> Seq.fold
        (fun (floor, position) c ->
            let newFloor = nextFloor floor c

            if floor = 0 && newFloor = -1 then
                printfn "Part 2: %d" (position + 1)

            (newFloor, position + 1))
        (0, 0)
    |> ignore
