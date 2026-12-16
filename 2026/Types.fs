[<AutoOpen>]
module Types

type Solve = string -> string

type Day = {
  Number: int
  Part1: Solve
  Part2: Solve option
  Playground: (unit -> unit) option
}

type Part = Part1 | Part2

module Part =
  let tryParse =
    function
    | 1 -> Some Part1
    | 2 -> Some Part2
    | _ -> None

  let number =
    function
    | Part1 -> 1
    | Part2 -> 2

module Day =
  let make number part1 part2 = {
    Number = number
    Part1 = part1
    Part2 = Some part2
    Playground = None
  }

  let make1 number part1 = {
    Number = number
    Part1 = part1
    Part2 = None
    Playground = None
  }

  let withPlayground playground day = { day with Playground = Some playground }

  let number day = day.Number

  let solve part day =
    match part with
    | Part1 -> Some day.Part1
    | Part2 -> day.Part2
