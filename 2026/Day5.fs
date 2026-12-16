module Day5

open FSharpPlus
open System

type Key = 
  | Append of int
  | MultiplyBy of int
  | DivideBy of int
  | Replace of int * int
  | ConvertToOctal
  | Backspace

let stripBrackets (s: string) =
  if s.StartsWith "[" && s.EndsWith "]"
  then Some s[1..s.Length - 2]
  else None

let (|Cons|Nil|) (s: string) =
  if String.IsNullOrEmpty s then
      Nil
  else
      Cons (s.[0], s.[1..])

let (|Int|_|) (s: string) =
  match Int32.tryParse s with
  | Some n -> Some (Int n)
  | _ -> None

module Key =
  let tryParse =
    function
    | "oct" -> Some ConvertToOctal
    | "bksp" -> Some Backspace
    | Int n -> Some (Append n)
    | Cons ('*', Int n) -> Some (MultiplyBy n) 
    | Cons ('/', Int n) -> Some (DivideBy n)
    | s ->
      match s |> String.split (Seq.singleton "->") |> Seq.toList with
      | [Int a; Int b] -> Some (Replace (a, b))
      | _ -> None

let unsafeParseInt = Int32.tryParse >> Option.get

let step state key =
  match key with
  | Append n -> state * 10 + n
  | MultiplyBy n -> state * n
  | DivideBy n -> state / n
  | Replace (a, b) -> state |> string |> String.replace (string a) (string b) |> unsafeParseInt
  | ConvertToOctal -> Convert.ToString(state, 8) |> unsafeParseInt
  | Backspace -> state / 10

let steps keys state = List.fold step state keys

let parse =
  head
  >> String.split (Seq.singleton " ")
  >> traverse (stripBrackets >=> Key.tryParse)
  >> Option.get
  >> Seq.toList

let rec permutations n xs =
    if n = 0 then
      [[]]
    else
      monad {
        let! rest = permutations (n - 1) xs
        return! xs |> List.map (fun x -> x :: rest)
      }

let solve1 keys =
  List.collect (fun n -> permutations n keys) [1..3]
  |> map (fun keys -> steps keys 0)
  |> distinct
  |> sum

let nextStates knownStates state keys =
  monad {
    let! key = keys

    let newState = step state key

    if newState > 9999 || Set.contains newState knownStates then None else Some newState
  } |> List.choose id

let solve2 keys =
  let rec go knownStates =
    let newStates =
      knownStates
      |> Set.toList
      |> map (fun state -> nextStates knownStates state keys)
      |> List.concat
      |> distinct

    if List.isEmpty newStates
    then knownStates |> Set.toList |> sum 
    else go (newStates |> Set.ofList |> Set.union knownStates)

  go (Set.singleton 0)

let day = Day.make 5 (lines >> parse >> solve1 >> string) (lines >> parse >> solve2 >> string)
