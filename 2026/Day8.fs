module Day8
open FSharpPlus
open XParsec.FSharpPlus

type Start = Start of int

type Length = Length of int

type Input = {
  Seed: string
  Start: int64
  Length: int64
}

let parser: StringParser<Input> = applicative {
  let! seed = Parser.pstring "Seed: " *> Parser.manyChars Parser.asciiLetter <* Parser.newline
  and! start = Parser.pstring "Password start: " *> Parser.pint64 <* Parser.newline
  and! length = Parser.pstring "Password length: " *> Parser.pint64 <* Parser.newline

  return {
    Seed = seed
    Start = start
    Length = length
  }
}

let getIteration offset = (-1.0 + sqrt(8.0 * float offset + 1.0)) / 2.0 |> ceil |> int64

let rec source (inputLength: int64) (n: int64) =
  if n <= inputLength then n
  else
    let offset = n - inputLength
    let iteration = getIteration offset
    let lastIteration = iteration - 1L
    let lastIterationSize = lastIteration * (lastIteration + 1L) / 2L
    source inputLength (2L * iteration + lastIterationSize - offset)

let solve input =
  let seedChars = input.Seed |> String.toArray

  [input.Start .. input.Start + input.Length - 1L]
  |> map (source (input.Seed |> length |> int64))
  |> map (fun i -> seedChars[int i - 1])
  |> String.ofList

let solve1 = solve

let solve2 input = solve {
  input with
    Start = input.Start + 100000000000000L
}

let day = Day.make 8 (Parser.parse parser >> solve1) (Parser.parse parser >> solve2)
