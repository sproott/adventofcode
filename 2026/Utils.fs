[<AutoOpen>]
module Utils

open System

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

let uncurry f (a, b) = f a b

module Function =
  let trace fn v =
    let result = fn v
    printfn "%A: %A" v result
    result
