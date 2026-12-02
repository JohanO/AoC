module Year2015.Day04

open System
open AoC

let md5 (key: string) (number: int64) : string =
    use md5 = Security.Cryptography.MD5.Create()
    $"%s{key}%d{number}"
    |> System.Text.Encoding.ASCII.GetBytes
    |> md5.ComputeHash
    |> BitConverter.ToString

let part1 (input: string) : int64 = 
    seq { 0L .. Int64.MaxValue }
    |> Seq.find (fun i -> (md5 input i).StartsWith("00-00-0")) 


let part2 (input: string) : int64 = 
    seq { 0L .. Int64.MaxValue }
    |> Seq.find (fun i -> (md5 input i).StartsWith("00-00-00"))
