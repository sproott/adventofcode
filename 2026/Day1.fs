module Day1

let parse = List.map Int32.tryParse >> List.sequenceOption >> Option.get

let solve sort =
  Seq.groupBy id
  >> sort (snd >> Seq.length)
  >> Seq.map fst
  >> Seq.take 3
  >> Seq.fold ( * ) 1

let solve1 = solve Seq.sortByDescending

let solve2 = solve Seq.sortBy

let day = Day.make 1 (lines >> parse >> solve1 >> string) (lines >> parse >> solve2 >> string)
