module Day6
open FSharpPlus
open XParsec.FSharpPlus

module Queue = FSharpx.Collections.Queue
type Queue<'T> = FSharpx.Collections.Queue<'T>

type Light = Light of int

type Connection = {
  From: Light
  To: Light list
}

module Connection =
  let create from tos = {
    From = from
    To = tos
  }

type Connections = Connections of Map<Light, Light list>

type Distance = Distance of int

type Point = {
  X: int
  Y: int
}

type Matrix = {
  A: int
  B: int
  C: int
  D: int
}

module Matrix =
  let create a b c d = {
    A = a
    B = b
    C = c
    D = d
  }

  let identity = create 1 0 0 1

  let rotate = create 0 -1 1 0

  let reflect = create 1 0 0 -1

  let multiply m1 m2 =
    create
      (m1.A * m2.A + m1.B * m2.C)
      (m1.A * m2.B + m1.B * m2.D)
      (m1.C * m2.A + m1.D * m2.C)
      (m1.C * m2.B + m1.D * m2.D)

module Point =
  let create x y = {
    X = x
    Y = y
  }

  let combine f p1 p2 = create (f p1.X p2.X) (f p1.Y p2.Y)

  let vectorTo = combine (-)

  let plus = combine (+)

  let transform m p = create (m.A * p.X + m.B * p.Y) (m.C * p.X + m.D * p.Y)

  let toString p = sprintf "%i,%i" p.X p.Y

type Known = {
  Ours: Point
  Target: Point
}

module Known =
  let create ours target = {
    Ours = ours
    Target = target
  }

  let vector a b = {
    Ours = a.Ours |> Point.vectorTo b.Ours
    Target = a.Target |> Point.vectorTo b.Target
  }

module Connections =
  let value (Connections connections) = connections

  let create (connections: Connection list) =
    monad {
      let! connection = connections
      let! connectsTo = connection.To

      return! [
        connection.From, connectsTo
        connectsTo, connection.From
      ]
    }
    |> List.groupBy fst
    |> List.map (fun (from, tos) -> from, map snd tos |> distinct)
    |> Map.ofList
    |> Connections

  let corners (Connections connections) =
    connections |> Map.toList |> filter (fun (_, tos) -> length tos = 2) |> map fst

  let border (Connections connections) =
    let borderLights = connections |> Map.filter (fun _ tos -> length tos = 2 || length tos = 3)

    borderLights
    |> Map.mapValues (filter (fun l -> Map.containsKey l borderLights))
    |> Connections

  let neighbors (Connections connections) light = Map.find light connections

  let distancesFrom connections light =
    let rec go visited (q: Queue<Light>) =
      if Queue.isEmpty q
      then visited
      else
        let current, q = Queue.uncons q
        let (Distance currentDistance) = Map.find current visited

        let unvisitedNeighbors =
          neighbors connections current
          |> filter (fun light -> Map.containsKey light visited |> not)

        let visited =
          unvisitedNeighbors
          |> fold
            (
              fun visited neighbor -> 
                Map.add neighbor (currentDistance + 1 |> Distance) visited
            )
            visited

        let q = unvisitedNeighbors |> fold (fun q n -> Queue.conj n q) q

        go visited q

    go (Map.ofList [ (light, Distance 0) ]) (Queue.ofList [ light ])
    |> Map.toList

let parser: StringParser<Connections> =
  let itemP = monad {
    let! from = Parser.pint32 |> map Light
    let! _ = Parser.pchar '-'
    let! tos = Parser.pint32 |> map Light |> Parser.sepBy (Parser.pchar ',') |> map List.ofSeq

    return {
      From = from
      To = tos
    }
  }

  Parser.linesOf itemP |> map Connections.create

let solve1 connections =
  let corners = Connections.corners connections
  let distances = corners |> map (Connections.distancesFrom connections >> Set.ofList)
  let sameDistances = distances |> Set.intersectMany |> Set.toList
  match sameDistances with
  | [ Light light, _ ] -> light
  | _ -> failwithf "Unexpected sameDistances %A" sameDistances

let walkEdge border corners topLeftCorner neighbor =
  let rec go visited acc current =
    if Set.contains current corners
    then current :: acc |> List.rev
    else
      let neighbors = Connections.neighbors border current
      let nextNeighbor = neighbors |> List.find (fun l -> Set.contains l visited |> not)

      go (Set.add current visited) (current :: acc) nextNeighbor

  go (Set.singleton topLeftCorner) [ topLeftCorner ] neighbor

let walkGrid edge connections =
  let edgeCoordinates =
    edge
    |> List.mapi (fun i l -> l, Point.create 0 i)
    |> Map.ofList

  let rec goRow currentX previousRow acc =
    let currentRow, acc =
      previousRow
      |> List.indexed
      |> List.mapFold (fun acc (i, l) ->
        let neighbors = l |> Connections.neighbors connections
        let nextLight = neighbors |> List.tryFind (fun l -> Map.containsKey l acc |> not)

        nextLight,
        match nextLight with
        | Some nextLight -> Map.add nextLight (Point.create currentX i) acc
        | None -> acc
      ) acc

    match sequence currentRow with
    | Some currentRow -> goRow (currentX + 1) currentRow acc
    | None -> acc

  goRow 1 edge edgeCoordinates

let possibleTransforms = monad {
  let! reflected = [false; true]
  let! rotation = [0..3]

  [
    if reflected then yield Matrix.reflect
    yield! List.replicate rotation Matrix.rotate
  ] |> List.fold Matrix.multiply Matrix.identity
}

let fitsTransform kv t =
  let transformed = kv.Ours |> Point.transform t
  transformed = kv.Target

let align kp1 kp2 kp3 p =
  let kv1 = Known.vector kp1 kp2
  let kv2 = Known.vector kp1 kp3

  let transform =
    possibleTransforms
    |> List.find (fun t -> fitsTransform kv1 t && fitsTransform kv2 t)

  let shift = kp1.Ours |> Point.transform transform |> Point.vectorTo kp1.Target

  p
  |> Point.transform transform
  |> Point.plus shift

let solve2 (kp1, kp2, kp3) connections =
  let corners = Connections.corners connections
  let topLeftCorner = corners |> head
  let border = Connections.border connections
  let neighbor = Connections.neighbors border topLeftCorner |> head

  let edge = walkEdge border (Set.ofList corners) topLeftCorner neighbor
  let grid = walkGrid edge connections

  let getKnownPoint (l, target) =
    let ours = Map.find l grid
    
    Known.create ours target

  align
    (getKnownPoint kp1)
    (getKnownPoint kp2)
    (getKnownPoint kp3)
    (Map.find (Light 2026) grid)

let day = Day.make 6 (Parser.parse parser >> solve1 >> string) (
  Parser.parse parser 
  >> solve2 (
    (Light 1, Point.create 47 30),
    (Light 2, Point.create 29 59),
    (Light 3, Point.create 56 35)
  )
  >> Point.toString
)
