module Day4

open FSharpPlus

type Color = Red | Orange | Yellow | Green | Blue | Violet

module Color =
  let tryParse =
    function
    | 'r' -> Some Red
    | 'o' -> Some Orange
    | 'y' -> Some Yellow
    | 'g' -> Some Green
    | 'b' -> Some Blue
    | 'v' -> Some Violet
    | _   -> None

type MaybeColor = MaybeColor of Color option

module MaybeColor =
  let illegible = MaybeColor None

  let tryParse =
    function
    | '?' -> Ok illegible
    | c ->
      c
      |> Color.tryParse
      |> Option.toResultWith (sprintf "Invalid color: %c" c)
      |> Result.map (Some >> MaybeColor)

  let isIllegible (MaybeColor mc) = Option.isNone mc

let parse = traverse (String.toList >> traverse MaybeColor.tryParse) >> Result.get

let instructionsAlign (barcodes: MaybeColor list list) =
  barcodes
  |> List.transpose
  |> List.forall (
    filter (MaybeColor.isIllegible >> not)
    >> List.distinct
    >> List.length
    >> fun len -> len <= 1
  )

let padEnd length item list =
  list @ List.replicate (max 0 (length - List.length list)) item

let solveBarcode (barcode: MaybeColor list): int =
  monad {
    let! size = seq { 1 .. List.length barcode }

    let chunks =
      barcode
      |> List.chunkBySize size
      |> List.map (padEnd size MaybeColor.illegible)

    if instructionsAlign chunks then Some size else None
  } |> Seq.choose id |> Seq.head

let solve1 = map solveBarcode >> sum

let solve2 = List.concat >> solveBarcode

let day = Day.make 4 (lines >> parse >> solve1 >> string) (lines >> parse >> solve2 >> string)
