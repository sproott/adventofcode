open Utils
open System
open FSharpPlus

let readInput file =
  if IO.File.Exists file then
    IO.File.ReadAllText file |> Some
  else 
    None

let days = 
  [
    Day1.day
    Day2.day
    Day3.day
    Day4.day
    Day5.day
    Day6.day
    Day7.day
    Day8.day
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

    let! day =
      Map.tryFind day days
      |> Option.toResultWith (sprintf "Day: unknown day %i" day)

    let! solveDay =
      day
      |> Day.solve part
      |> Option.toResultWith (sprintf "Part: part %i not available" (Part.number part))

    let inputFile = sprintf "data/day%i/input.txt" (Day.number day)
    let! input = inputFile |> readInput |> Option.toResultWith (sprintf "Input file: %s not found" inputFile)

    day.Playground |> Option.iter (fun playground ->
      playground input
      printfn "----------")

    input |> solveDay |> printfn "%s"

    return ()
  }

  match res with
  | Ok () -> 0
  | Error message ->
    printfn "%s" message
    1
