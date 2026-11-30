/// Helpers for reading puzzle input inside solutions.
module AoC.Input

/// Gives LF line endings and no trailing newlines. Other whitespace is kept, since it can matter.
let normalize (raw: string) = raw.Replace("\r\n", "\n").TrimEnd('\n')

/// One string per line.
let lines (input: string) = input.Split('\n')
