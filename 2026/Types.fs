[<AutoOpen>]
module Types

open XParsec.FSharpPlus
open FSharpPlus

type Solve = string -> string

type Day = {
  Number: int
  Part1: Solve
  Part2: Solve option
  Playground: (string -> unit) option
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

type PointKind = class end
type VectorKind = class end

type Vec2<'k> = {
  X: int
  Y: int
}

type Point = Vec2<PointKind>
type Vector = Vec2<VectorKind>

module Vec2 =
  let create x y : Vec2<'k> = {
    X = x
    Y = y
  }

  let parser<'k> : StringParser<Vec2<'k>> = applicative {
    let! x = Parser.pint32
    and! _ = Parser.pchar ','
    and! y = Parser.pint32

    return create x y
  }

  let format v = sprintf "%i,%i" v.X v.Y

module Point =
  let vectorTo (p2: Point) (p1: Point) : Vector = Vec2.create (p2.X - p1.X) (p2.Y - p1.Y)

  let shift (v: Vector) (p: Point) : Point = Vec2.create (p.X + v.X) (p.Y + v.Y)

  let midpoint (p1: Point) (p2: Point) = Vec2.create ((p1.X + p2.X) / 2) ((p1.Y + p2.Y) / 2)

module Vector =
  let flip (v: Vector) = Vec2.create -v.X -v.Y
