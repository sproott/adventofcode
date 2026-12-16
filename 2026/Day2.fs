module Day2

type Waypoint = Red | Orange | Yellow | Green | Blue | Violet

module Waypoint =
  let tryParse =
    function
    | 'r' -> Some Red
    | 'o' -> Some Orange
    | 'y' -> Some Yellow
    | 'g' -> Some Green
    | 'b' -> Some Blue
    | 'v' -> Some Violet
    | _   -> None

  let number =
    function
    | Red -> 0
    | Orange -> 1
    | Yellow -> 2
    | Green -> 3
    | Blue -> 4
    | Violet -> 5

  let count = 6

  let distance w1 w2 = if w1 = w2 then count else (count + number w2 - number w1) % count

let parse = List.head >> Seq.toList >> List.map Waypoint.tryParse >> List.sequenceOption >> Option.get

let dropLast = List.rev >> List.tail >> List.rev

let totalDistance waypoints =
  List.zip (Red :: dropLast waypoints) waypoints
  |> List.sumBy (uncurry Waypoint.distance)

let solve1 = totalDistance

let solve2 = 
  List.sortByDescending (
    function
    | Red -> Waypoint.count
    | w -> Waypoint.number w
  )
  >> totalDistance

let day = Day.make 2 (lines >> parse >> solve1 >> string) (lines >> parse >> solve2 >> string)
