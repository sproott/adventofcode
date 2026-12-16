module Day3

open FSharpPlus

type Tile = Ground | Tree

module Tile =
  let tryParse =
    function
    | '.' -> Some Ground
    | '#' -> Some Tree
    | _ -> None

type Coords = Coords of int * int

module Coords =
  let make row col = Coords (row, col)

  let private value (Coords (row, col)) = row, col

  let row = value >> fst

  let col = value >> snd

  let shiftRow shift (Coords (row, col)) = make (row + shift) col

  let shiftCol shift (Coords (row, col)) = make row (col + shift)

type Forest = Forest of Tile list list

module Forest =
  let tryCreate (tiles: Tile list list) =
    if List.forall (fun row -> List.length row = List.length tiles[0]) tiles then Some (Forest tiles) else None

  let rowCount (Forest forest) = forest |> List.length

  let colCount (Forest forest) = forest[0] |> List.length

  let inBounds forest (Coords (row, col)) =
    row >= 0
    && col >= 0
    && row < rowCount forest
    && col < colCount forest

  let hasTree (Forest forest) (Coords (row, col)) = inBounds (Forest forest) (Coords (row, col)) && forest[row][col] = Tree

  let rowsFrom forest (Coords (row, col)) = seq { row .. (rowCount forest - 1) } |> Seq.map (fun row -> Coords.make row col)

  let colsFrom forest (Coords (row, col)) = seq { col .. (colCount forest - 1)}  |> Seq.map (fun col -> Coords.make row col)

let parse = List.map (List.ofSeq >> List.map Tile.tryParse >> List.sequenceOption) >> List.sequenceOption >> Option.bind Forest.tryCreate >> Option.get

let assertOption =
  function
  | true -> Some ()
  | false -> None

let solve1 forest =
  monad {
    let! upperLeftCorner = 
      Coords.make 0 0
      |> Forest.rowsFrom forest
      >>= Forest.colsFrom forest
      |> filter (Forest.hasTree forest)

    let! size = seq { 1 .. min (Forest.rowCount forest - Coords.row upperLeftCorner - 1) (Forest.colCount forest - Coords.col upperLeftCorner - 1) }

    let upperRightCorner = Coords.shiftCol size upperLeftCorner
    let lowerLeftCorner = Coords.shiftRow size upperLeftCorner
    let lowerRightCorner = Coords.shiftCol size lowerLeftCorner

    if [ upperRightCorner ; lowerLeftCorner ; lowerRightCorner ] |> List.forall (Forest.hasTree forest) then 1 else 0
  }
  |> Seq.sum
let rotations size = seq { for i in 1 .. size - 1 -> i, size - i }

let solve2 forest =
  let part2 = 
    monad {
      let! upperCorner =
        Coords.make 0 1
        |> Forest.rowsFrom forest
        >>= Forest.colsFrom forest
        |> filter (Forest.hasTree forest)

      let! size = seq { 1 .. max (Forest.rowCount forest - Coords.row upperCorner - 1) (Forest.colCount forest - Coords.col upperCorner - 1) }

      let! offset1, offset2 = rotations size

      let rightCorner = upperCorner |> Coords.shiftCol offset1 |> Coords.shiftRow offset2
      let lowerCorner = rightCorner |> Coords.shiftRow offset1 |> Coords.shiftCol -offset2
      let leftCorner = lowerCorner |> Coords.shiftCol -offset1 |> Coords.shiftRow -offset2

      if [ rightCorner ; lowerCorner ; leftCorner ] |> List.forall (Forest.hasTree forest) then 1 else 0
    }
    |> Seq.sum

  solve1 forest + part2

let day = Day.make 3 (lines >> parse >> solve1 >> string) (lines >> parse >> solve2 >> string)
