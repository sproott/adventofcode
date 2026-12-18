[<AutoOpen>]
module Utils

open System
open FSharpPlus
open XParsec.FSharpPlus

module Int32 =
  let tryParse (str: string) =
      match Int32.TryParse(str) with
      | true, i -> Some i
      | _ -> None

module List =
  let sequenceOption (xs: 'a option list) : 'a list option =
    List.foldBack
        (Option.map2 (fun x acc -> x :: acc))
        xs
        (Some [])

  let rec permutations n xs =
      if n = 0 then
        [[]]
      else
        monad {
          let! rest = permutations (n - 1) xs
          return! xs |> List.map (fun x -> x :: rest)
        }

  let rec private insertions x = function
    | [] -> [ [ x ] ]
    | y :: ys as l -> (x :: l) :: List.map (fun r -> y :: r) (insertions x ys)

  let rec shuffles = function
    | [] -> [ [] ]
    | x :: xs -> shuffles xs |> List.collect (insertions x)

let uncurry f (a, b) = f a b

let lines (input: string) =
  input.Split '\n' |> Array.filter (fun s -> s <> "") |> Array.toList

module Function =
  let trace fn v =
    let result = fn v
    printfn "%A: %A" v result
    result

module Parser =
  let parse (p: StringParser<'a>) (input: string) : 'a =
    match Parser.run (p <* Parser.spaces <* Parser.eof) input with
    | Ok value -> value
    | Error e -> failwith (Parser.format input e)

  let linesOf p = p |> Parser.sepBy (Parser.pchar '\n') |> map Seq.toList
