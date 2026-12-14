open Utils
open System
open FSharpPlus

let lines file =
  if IO.File.Exists file then
    IO.File.ReadAllText file |> _.Split( '\n') |> Array.filter (fun s -> s <> "") |> Array.toList |> Some
  else 
    None

let days = 
  [
    Day1.day
    Day2.day
    Day3.day
    Day4.day
    Day5.day
  ] |> List.map (fun day -> Day.number day, day) |> Map.ofList

[<EntryPoint>]
let main (argv: string array) : int =
  let res = monad {
    let! day, part =
      match argv with
        | [| day; part |] -> monad {
            let! day =
              day
              |> Int32.tryParse
              |> Option.toResultWith (sprintf "Day: invalid number %s" day)

            let! part =
              part
              |> Int32.tryParse
              |> Option.toResultWith (sprintf "Part: invalid number %s" part)
              |> Result.bind (fun part -> Part.tryParse part |> Option.toResultWith (sprintf "Part: invalid part %i" part))

            return day, part
          }
        | _ -> Error "Usage: dotnet run -- <day> <part>"

    let! solveDay =
      Map.tryFind day days
      |> Option.toResultWith (sprintf "Day: unknown day %i" day)
      |> Result.bind (Day.solve part >> Option.toResultWith (sprintf "Part: part %i not available" (Part.number part)))

    let inputFile = sprintf "data/day%i/input.txt" day
    let! inputLines = inputFile |> lines |> Option.toResultWith (sprintf "Input file: %s not found" inputFile)

    inputLines |> solveDay |> printfn "%i"

    return ()
  }

  match res with
  | Ok () -> 0
  | Error message ->
    printfn "%s" message
    1
