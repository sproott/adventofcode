module Day7

open XParsec.FSharpPlus
open FSharpPlus
open FSharpPlus.Data

type Location = Location of string

type Distance = {
  Distance: Vector
  From: Location
}

type Between = {
  Side1: Location
  Side2: Location
}

module Between =
  let mapLocation f between = {
    Side1 = f between.Side1
    Side2 = f between.Side2
  }

type RelativeSpecifier =
  | Distance of Distance
  | Between of Between

module RelativeSpecifier =
  let tryGetBetween =
    function
    | Between between -> Some between
    | _ -> None

  let mapLocation f =
    function
    | Distance distance -> 
      Distance {
        distance with
          From = f distance.From
      }
    | Between between -> between |> Between.mapLocation f |> Between

type Specifier = 
  | Absolute of Point
  | Relative of RelativeSpecifier

module Specifier =
  let tryGetAbsolute =
    function
    | Absolute p -> Some p
    | _ -> None

  let tryGetRelative =
    function
    | Relative s -> Some s
    | _ -> None

  let partition s =
    match s with
    | Absolute p -> Choice1Of2 p
    | Relative s -> Choice2Of2 s

  let mapLocation f =
    function
    | Absolute point -> Absolute point
    | Relative s -> s |> RelativeSpecifier.mapLocation f |> Relative

type Instruction<'Specifier> = {
  Location: Location
  Specifier: 'Specifier
} with
  static member Map (i: Instruction<'a>, f: 'a -> 'b) = {
    Location = i.Location
    Specifier = f i.Specifier
  }

  static member inline Traverse (i: Instruction<'a>, f: 'a -> '``Applicative<'b>``) : '``Applicative<Instruction<'b>>`` =
    f i.Specifier |> map (fun s -> { Location = i.Location; Specifier = s })

module Instruction =
  let create location specifier = {
    Location = location
    Specifier = specifier
  }

  let cozip i =
    i.Specifier
    |> bimap
      (create i.Location)
      (create i.Location)

  let locations i =
    let specifierLocations =
      match i.Specifier with
      | Distance distance -> [ distance.From ]
      | Between between -> [ between.Side1; between.Side2 ]

    i.Location :: specifierLocations

  let mapLocation f mapSpecifierLocation i = {
    i with
      Location = f i.Location
      Specifier = mapSpecifierLocation f i.Specifier
  }

type WalkState = {
  Visited: Set<Location>
  Known: Map<Location, Point>
}

module WalkState =
  let visit l = State.modify (fun s -> {
    s with
      Visited = Set.add l s.Visited
  })

let parser: StringParser<Instruction<Specifier> list> =
  let locationP = Parser.anyOf ['A'..'Z'] |> Parser.manyChars |> map Location

  let absoluteP = Absolute <!> Parser.pstring "at " *> Vec2.parser

  let distanceFromP = monad {
    let! distance = Vec2.parser
    let! _ = Parser.pstring " from "
    let! from = locationP

    return {
      Distance = distance
      From = from
    } |> Distance
  }

  let betweenP = monad {
    let! _ = Parser.pstring "between "
    let! side1 = locationP
    let! _ = Parser.pstring " and "
    let! side2 = locationP

    return {
      Side1 = side1
      Side2 = side2
    } |> Between
  }

  let relativeP = Relative <!> (distanceFromP <|> betweenP)

  let instructionP = applicative {
    let! location = locationP
    and! _ = Parser.pstring " is "
    and! specifier = absoluteP <|> relativeP

    return {
      Location = location
      Specifier = specifier
    }
  }

  Parser.linesOf instructionP

let example = """A is at 10606,13707
B is +17,-161 from A
C is -91,+60 from D
E is at 10379,13888
G is +0,-0 from H
SHOVEL is between F and C
F is at 9960,13817
D is between E and B
"""

let example2 = """C is between A and B
C is between D and E
D is at 1,1
E is at 10,10
SHOVEL is between A and B
"""

let example3 = """C is between Z and B
D is between A and E
B is between F and G
E is between F and G
I is between B and J
I is between H and J
A is at 1,1
Z is at 1,1
"""

let partitionInstructions = List.partitionMap (map Specifier.partition >> Instruction.cozip)

let simplifyInstructions (instructions: Instruction<Specifier> list) (searchLocation: Location) =
  let absoluteAliases =
    instructions
    |> choose (traverse Specifier.tryGetAbsolute)
    |> groupBy _.Specifier
    |> map (snd >> map _.Location)
    |> List.collect (fun (locations: Location list) ->
      let main = locations[0]

      locations |> map (fun l -> l, main)
    )
    |> Map.ofList

  let alias (instructions: Instruction<Specifier> list) searchLocation aliases =
    let replaceLocation l =
      match Map.tryFind l aliases with
      | Some main -> main
      | None -> l

    instructions |> map (Instruction.mapLocation replaceLocation Specifier.mapLocation), replaceLocation searchLocation

  let rec go instructions searchLocation =
    let betweenInstructions = instructions |> choose (traverse (Specifier.tryGetRelative >=> RelativeSpecifier.tryGetBetween))
    let aliases =
      betweenInstructions
      |> List.collect (fun i ->
        [ i.Location; i.Specifier.Side1; i.Specifier.Side2 ]
        |> List.shuffles
        |> map (fun locations ->
          locations |> List.tail |> Set, head locations
        )
      )
      |> distinct
      |> groupBy fst
      |> map (snd >> map snd)
      |> filter (fun l -> length l > 1)
      |> fold (fun acc (group: Location list) ->
        let existingMains = group |> choose (fun l -> Map.tryFind l acc)
        match existingMains with
        | [] ->
          let main = group[0]
          group |> map (fun l -> l, main) |> Map.ofList |> Map.union acc
        | [ existingMain ] ->
          group |> map (fun l -> l, existingMain) |> Map.ofList |> Map.union acc
        | existingMains ->
          let main = existingMains[0]
          group @ List.tail existingMains |> map (fun l -> l, main) |> Map.ofList |> Map.union acc
      ) Map.empty

    let aliased, searchLocation = alias instructions searchLocation aliases
    if aliased = instructions
    then aliased, searchLocation
    else go aliased searchLocation

  let instructions, searchLocation = alias instructions searchLocation absoluteAliases
  go instructions searchLocation

let deduplicateInstructions (instructions: Instruction<Specifier> list) =
  instructions
  |> distinctBy (fun i ->
    i.Location,
    match i.Specifier with
    | Absolute p -> Choice1Of3 p
    | Relative (Between b) -> Choice2Of3 (Set.ofList [ b.Side1; b.Side2 ])
    | Relative (Distance d) -> Choice3Of3 (d.From, d.Distance)
  )

let solve searchLocation instructions =
  let instructions, searchLocation = simplifyInstructions instructions searchLocation
  let instructions = deduplicateInstructions instructions
  let absoluteInstructions, relativeInstructions = partitionInstructions instructions

  let knownLocations =
    absoluteInstructions
    |> map (fun i -> i.Location, i.Specifier)
    |> Map.ofList

  let relativeInstructionMap =
    monad {
      let! instruction = relativeInstructions
      let! location = Instruction.locations instruction

      return location, instruction
    } |> groupBy fst |> map (mapItem2 (map snd)) |> Map.ofList

  let aliases =
    relativeInstructions
    |> List.choose (fun i ->
      match i.Specifier with
      | Between between -> Some (Set.ofList [ between.Side1; between.Side2 ], i.Location)
      | _ -> None
    )
    |> groupBy fst
    |> map (mapItem2 (map snd))
    |> filter (fun (_, instructions) -> length instructions > 1)

  printfn "%A" aliases

  let rec go (location: Location) = monad {
    let! state = OptionT.lift State.get
    printfn "go:"
    printfn "  location: %A" location
    printfn "  visited: %A" state.Visited
    printfn "  instructions: %A" (Map.find location relativeInstructionMap)

    let resolve location = monad {
      let! state = OptionT.lift State.get

      printfn "    resolve:"
      printfn "      location: %A" location
      printfn "      known: %A" (Map.tryFind location state.Known)
      printfn "      visited: %A" (Set.contains location state.Visited)

      return!
        match Map.tryFind location state.Known with
        | Some p -> Some p |> OptionT.hoist
        | None ->
          if Set.contains location state.Visited
          then None |> OptionT.hoist
          else go location
    }

    let resolveInstruction location instruction =
      match instruction.Specifier with
      | Distance distance ->
        if instruction.Location = location
        then monad {
          let! resolvedFrom = resolve distance.From

          return resolvedFrom |> Point.shift distance.Distance
        }
        else monad {
          let! resolvedTo = resolve instruction.Location

          return resolvedTo |> Point.shift (Vector.flip distance.Distance)
        }
      | Between between ->
        monad {
          printfn "  resolveInstruction:"
          printfn "    location: %A" location
          printfn "    instruction: %A" instruction

          if instruction.Location = location
          then return! monad {
            let! resolved1 = resolve between.Side1
            let! resolved2 = resolve between.Side2

            return Point.midpoint resolved1 resolved2
          }
          else return! monad {
            let other = if between.Side1 = location then between.Side2 else between.Side1

            let! resolvedMiddle = resolve instruction.Location
            let! resolvedOther = resolve other

            return resolvedMiddle |> Point.shift (resolvedOther |> Point.vectorTo resolvedMiddle)
          }
        }

    do! OptionT.lift (WalkState.visit location)

    let! result =
      Map.find location relativeInstructionMap
      |> map (resolveInstruction location)
      |> choice

    return result
  }

  let result, state =
    State.run
      (go searchLocation |> OptionT.run)
      {
        Visited = Set.empty
        Known = knownLocations
      }

  printfn "%A" state.Known

  result |> Option.get |> Vec2.format

let solve1 = solve (Location "SHOVEL")

let solve2 = solve (Location "X")

let playground input =
  example2 |> Parser.parse parser |> solve1 |> printfn "%A"

let day = Day.make 7 (Parser.parse parser >> solve1) (Parser.parse parser >> solve2) |> Day.withPlayground playground
