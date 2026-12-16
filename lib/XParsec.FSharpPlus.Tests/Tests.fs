module Tests

open Expecto
open FSharpPlus
open XParsec.FSharpPlus

// ---- Helpers ----

let private normalize input (result: Result<'a, XParsec.ParseError<char, 's>>) =
  result
  |> Result.mapError (fun e -> e.Position.Index, XParsec.ErrorFormatting.formatStringError input e)

let expectSame input actual expected message =
  Expect.equal (normalize input actual) (normalize input expected) message

let runWith state p (input: string) =
  Parser.value p (XParsec.Reader.ofString input state)

let lawInputs = [ "7"; "78"; "789"; "x"; "7x"; "" ]

let expectEquivalent (lhs: StringParser<'a>) (rhs: StringParser<'a>) =
  for input in lawInputs do
    expectSame input (Parser.run lhs input) (Parser.run rhs input) $"both sides should give the same result on %A{input}"

let expectErrorAt index (result: Result<'a, XParsec.ParseError<char, 's>>) =
  match result with
  | Error e -> Expect.equal e.Position.Index index $"the error should be at index {index}"
  | Ok v -> failtestf "expected an error at index %i, got Ok %A" index v

let digit: StringParser<char> = Parser.create XParsec.CharParsers.digit

let item c = Parser.create (XParsec.CharParsers.pchar c)

let toDigit (c: char) = int c - int '0'

// ---- Adapters ----

[<Tests>]
let adapters =
  testList "Parser" [
    testCase "should return Ok with the parsed value when the input matches" <| fun () ->
      let input = "7"

      let actual = Parser.run digit input

      Expect.equal actual (Ok '7') "run should return the parsed digit"

    testCase "should return Error at the failing index when a later item mismatches" <| fun () ->
      let p = Parser.create (XParsec.Combinators.(>>.) XParsec.CharParsers.digit XParsec.CharParsers.digit)

      let actual = Parser.run p "7x"

      expectErrorAt 1 actual

    testCase "should render the error as formatStringError does when the run fails" <| fun () ->
      let input = "x"
      let err =
        match Parser.run digit input with
        | Error e -> e
        | Ok v -> failtestf "expected an error, got Ok %A" v

      let actual = Parser.format input err

      Expect.equal actual (XParsec.ErrorFormatting.formatStringError input err) "format should delegate to formatStringError"
  ]

// ---- Functor ----

[<Tests>]
let functor =
  testList "Functor" [
    testCase "should transform the parsed value when map is applied" <| fun () ->
      let p = map toDigit digit

      let actual = Parser.run p "7"

      Expect.equal actual (Ok 7) "map should apply the function to the parsed digit"

    testCase "should transform the parsed value when <!> is applied" <| fun () ->
      let p = toDigit <!> digit

      let actual = Parser.run p "7"

      Expect.equal actual (Ok 7) "<!> should apply the function to the parsed digit"

    testCase "should transform the parsed value when <<| is applied" <| fun () ->
      let p = toDigit <<| digit

      let actual = Parser.run p "7"

      Expect.equal actual (Ok 7) "<<| should apply the function to the parsed digit"

    testCase "should transform the parsed value when |>> is applied" <| fun () ->
      let p = digit |>> toDigit

      let actual = Parser.run p "7"

      Expect.equal actual (Ok 7) "|>> should apply the function to the parsed digit"

    testCase "should split a pair parser into its halves when unzip is applied" <| fun () ->
      let first, second = unzip (map (fun c -> c, toDigit c) digit)

      let actualFirst, actualSecond = Parser.run first "7", Parser.run second "7"

      Expect.equal actualFirst (Ok '7') "the first half should parse the character"
      Expect.equal actualSecond (Ok 7) "the second half should parse the number"

    testList "laws" [
      testCase "should equal the parser when mapping id" <| fun () ->
        expectEquivalent (map id digit) digit

      testCase "should equal mapping twice when mapping a composition" <| fun () ->
        let f, g = toDigit, (*) 2

        expectEquivalent (map (f >> g) digit) (map g (map f digit))
    ]
  ]

// ---- Applicative ----

[<Tests>]
let applicative =
  testList "Applicative" [
    testCase "should succeed without consuming input when result is run" <| fun () ->
      let p: StringParser<int> = result 42

      let actual = Parser.run p ""

      Expect.equal actual (Ok 42) "result should return its value"

    testCase "should apply the left function to the right value in order when <*> is applied" <| fun () ->
      let p = result (fun a b -> a, b) <*> item 'a' <*> item 'b'

      let actual = Parser.run p "ab"

      Expect.equal actual (Ok ('a', 'b')) "<*> should run the left parser before the right one"

    testCase "should fail at the first parser when the input is in the wrong order" <| fun () ->
      let p = result (fun a b -> a, b) <*> item 'a' <*> item 'b'

      let actual = Parser.run p "ba"

      expectErrorAt 0 actual

    testCase "should keep the right value when *> is applied" <| fun () ->
      let p = item 'a' *> item 'b'

      let actual = Parser.run p "ab"

      Expect.equal actual (Ok 'b') "*> should run both parsers and keep the right value"

    testCase "should keep the left value when <* is applied" <| fun () ->
      let p = item 'a' <* item 'b'

      let actual = Parser.run p "ab"

      Expect.equal actual (Ok 'a') "<* should run both parsers and keep the left value"

    testCase "should fail at the right parser when *> meets a mismatch on the right" <| fun () ->
      let p = item 'a' *> item 'b'

      let actual = Parser.run p "ax"

      expectErrorAt 1 actual

    testCase "should combine two values in order when lift2 is applied" <| fun () ->
      let p = lift2 (fun a b -> a, b) (item 'a') (item 'b')

      let actual = Parser.run p "ab"

      Expect.equal actual (Ok ('a', 'b')) "lift2 should run its parsers from left to right"

    testCase "should combine three values in order when lift3 is applied" <| fun () ->
      let p = lift3 (fun a b c -> System.String [| a; b; c |]) (item 'a') (item 'b') (item 'c')

      let actual = Parser.run p "abc"

      Expect.equal actual (Ok "abc") "lift3 should run its parsers from left to right"

    testCase "should combine the sources in order when let! and! is used" <| fun () ->
      let p =
        applicative {
          let! a = item 'a'
          and! b = item 'b'
          return a, b
        }

      let actual = Parser.run p "ab"

      Expect.equal actual (Ok ('a', 'b')) "applicative { } should run the sources from left to right"

    testList "traverse and sequence" [
      testCase "should parse every list element in order when traverse is applied to a list" <| fun () ->
        let p = traverse item [ 'a'; 'b'; 'c' ]

        let actual = Parser.run p "abc"

        Expect.equal actual (Ok [ 'a'; 'b'; 'c' ]) "traverse should run one parser per element in list order"

      testCase "should run every parser in order when sequence is applied to a list" <| fun () ->
        let p = sequence [ item 'a'; item 'b'; item 'c' ]

        let actual = Parser.run p "abc"

        Expect.equal actual (Ok [ 'a'; 'b'; 'c' ]) "sequence should run the parsers in list order"

      testCase "should fail at the element that mismatches when traverse is applied to a list" <| fun () ->
        let p = traverse item [ 'a'; 'b'; 'c' ]

        let actual = Parser.run p "abx"

        expectErrorAt 2 actual

      testCase "should parse every array element in order when traverse is applied to an array" <| fun () ->
        let p = traverse item [| 'a'; 'b'; 'c' |]

        let actual = Parser.run p "abc"

        Expect.equal actual (Ok [| 'a'; 'b'; 'c' |]) "traverse should run one parser per element in array order"

      testCase "should run every parser in order when sequence is applied to an array" <| fun () ->
        let p = sequence [| item 'a'; item 'b'; item 'c' |]

        let actual = Parser.run p "abc"

        Expect.equal actual (Ok [| 'a'; 'b'; 'c' |]) "sequence should run the parsers in array order"

      testCase "should parse the value when traverse is applied to Some" <| fun () ->
        let p = traverse item (Some 'a')

        let actual = Parser.run p "a"

        Expect.equal actual (Ok (Some 'a')) "traverse should run the parser on the option's value"

      testCase "should consume nothing when traverse is applied to None" <| fun () ->
        let p = traverse item None

        let actual = Parser.run p ""

        Expect.equal actual (Ok None) "traverse should return None without running a parser"

      testCase "should run the parser when sequence is applied to Some" <| fun () ->
        let p = sequence (Some (item 'a'))

        let actual = Parser.run p "a"

        Expect.equal actual (Ok (Some 'a')) "sequence should run the parser inside Some"
    ]

    testList "laws" [
      testCase "should equal the parser when applying result id" <| fun () ->
        expectEquivalent (result id <*> digit) digit

      testCase "should equal nested application when applying a composition" <| fun () ->
        let u = (fun c n -> n + 100 * toDigit c) <!> digit
        let v = (fun c n -> n + 10 * toDigit c) <!> digit
        let w = toDigit <!> digit

        expectEquivalent (result (<<) <*> u <*> v <*> w) (u <*> (v <*> w))
    ]
  ]

// ---- Monad ----

[<Tests>]
let monadRow =
  testList "Monad" [
    testCase "should feed the parsed value to the continuation when >>= is applied" <| fun () ->
      let p = digit >>= item

      let actual = Parser.run p "77"

      Expect.equal actual (Ok '7') ">>= should parse a digit and then the same digit again"

    testCase "should fail in the continuation when its input mismatches after >>=" <| fun () ->
      let p = digit >>= item

      let actual = Parser.run p "78"

      expectErrorAt 1 actual

    testCase "should feed the parsed value to the continuation when =<< is applied" <| fun () ->
      let p = item =<< digit

      let actual = Parser.run p "77"

      Expect.equal actual (Ok '7') "=<< should parse a digit and then the same digit again"

    testCase "should chain both continuations when >=> composes them" <| fun () ->
      let k = item >=> (fun c -> item (System.Char.ToUpperInvariant c))

      let actual = Parser.run (k 'a') "aA"

      Expect.equal actual (Ok 'A') ">=> should run the second continuation on the first one's result"

    testCase "should run the inner parser after the outer one when join is applied" <| fun () ->
      let p = join (map item digit)

      let actual = Parser.run p "77"

      Expect.equal actual (Ok '7') "join should run the parser that the outer parser returns"

    testCase "should bind each step in order when monad' is used" <| fun () ->
      let p =
        monad' {
          let! d = digit
          let! c = item 'x'
          return toDigit d, c
        }

      let actual = Parser.run p "7x"

      Expect.equal actual (Ok (7, 'x')) "monad' { } should run its binds from top to bottom"

    testList "laws" [
      testCase "should equal applying the continuation when binding result" <| fun () ->
        let f c = map (fun d -> toDigit c + toDigit d) digit

        expectEquivalent (result '7' >>= f) (f '7')

      testCase "should equal the parser when binding to result" <| fun () ->
        expectEquivalent (digit >>= result) digit

      testCase "should equal nested binds when binds are reassociated" <| fun () ->
        let f c = map (fun d -> toDigit c * 10 + toDigit d) digit
        let g n = map (fun d -> n * 10 + toDigit d) digit

        expectEquivalent ((digit >>= f) >>= g) (digit >>= fun x -> f x >>= g)
    ]
  ]

// ---- CE plumbing ----

let rec private parens () : StringParser<int> =
  monad {
    do! ignore <!> item '('
    let! next = Parser.create (XParsec.Combinators.lookAhead XParsec.CharParsers.anyChar)
    let! depth = if next = '(' then parens () else result 0
    do! ignore <!> item ')'
    return depth + 1
  }

[<Tests>]
let plumbing =
  testList "CE plumbing" [
    testCase "should run the branch when the if condition holds" <| fun () ->
      let p =
        monad {
          let! d = digit
          if d = '7' then
            do! ignore <!> item '!'
          return d
        }

      let actual = Parser.run p "7!"

      Expect.equal actual (Ok '7') "the then branch should consume the '!'"

    testCase "should skip the branch when the if condition fails" <| fun () ->
      let p =
        monad {
          let! d = digit
          if d = '7' then
            do! ignore <!> item '!'
          return d
        }

      let actual = Parser.run p "5"

      Expect.equal actual (Ok '5') "the then branch should not run"

    testCase "should run the body for every element when for iterates a list" <| fun () ->
      let p =
        monad {
          for c in [ 'a'; 'b'; 'c' ] do
            do! ignore <!> item c
          return "done"
        }

      let actual = Parser.run p "abc"

      Expect.equal actual (Ok "done") "the for body should consume one character per element"

    testCase "should fail at the element that mismatches when for iterates a list" <| fun () ->
      let p =
        monad {
          for c in [ 'a'; 'b'; 'c' ] do
            do! ignore <!> item c
          return "done"
        }

      let actual = Parser.run p "abx"

      expectErrorAt 2 actual

    testCase "should stop when the while condition turns false" <| fun () ->
      let p =
        monad {
          let count = ref 0
          while count.Value < 3 do
            do! ignore <!> digit
            count.Value <- count.Value + 1
          return count.Value
        }

      let actual = Parser.run p "123"

      Expect.equal actual (Ok 3) "the while body should run three times"

    testCase "should not run the body when the parser is only constructed" <| fun () ->
      let runs = ref 0

      let _ =
        monad {
          runs.Value <- runs.Value + 1
          return! digit
        }

      Expect.equal runs.Value 0 "constructing the parser should not run its body"

    testCase "should run the body once per run when the parser runs twice" <| fun () ->
      let runs = ref 0
      let p =
        monad {
          runs.Value <- runs.Value + 1
          return! digit
        }

      Parser.run p "7" |> ignore
      Parser.run p "x" |> ignore

      Expect.equal runs.Value 2 "each run should build the body once"

    testCase "should return the handler's parser when the body raises during the run" <| fun () ->
      let p =
        monad {
          try
            let! _ = digit
            return raise (System.InvalidOperationException "boom")
          with _ ->
            return 'h'
        }

      let actual = Parser.run p "7"

      Expect.equal actual (Ok 'h') "try/with should catch the exception raised after the digit"

    testCase "should return the handler's parser when the body raises before its first bind" <| fun () ->
      let p =
        monad {
          try
            raise (System.InvalidOperationException "boom")
            return 'x'
          with _ ->
            return 'h'
        }

      let actual = Parser.run p ""

      Expect.equal actual (Ok 'h') "try/with should catch an exception raised while the body is built"

    testCase "should not run the finally block when the parser is only constructed" <| fun () ->
      let cleanups = ref 0

      let _ =
        monad {
          try
            return! digit
          finally
            cleanups.Value <- cleanups.Value + 1
        }

      Expect.equal cleanups.Value 0 "constructing the parser should not run the finally block"

    testCase "should run the finally block once per run when runs succeed and fail" <| fun () ->
      let cleanups = ref 0
      let p =
        monad {
          try
            return! digit
          finally
            cleanups.Value <- cleanups.Value + 1
        }

      Parser.run p "7" |> ignore
      Parser.run p "x" |> ignore

      Expect.equal cleanups.Value 2 "the finally block should run once per run"

    testCase "should neither create nor dispose the resource when the parser is only constructed" <| fun () ->
      let created, disposed = ref 0, ref 0
      let resource () =
        created.Value <- created.Value + 1
        { new System.IDisposable with
            member _.Dispose () = disposed.Value <- disposed.Value + 1 }

      let _ =
        monad {
          use _ = resource ()
          return! digit
        }

      Expect.equal (created.Value, disposed.Value) (0, 0) "construction should not touch the resource"

    testCase "should dispose the resource once per run when use binds it" <| fun () ->
      let created, disposed = ref 0, ref 0
      let resource () =
        created.Value <- created.Value + 1
        { new System.IDisposable with
            member _.Dispose () = disposed.Value <- disposed.Value + 1 }
      let p =
        monad {
          use _ = resource ()
          return! digit
        }

      Parser.run p "7" |> ignore
      Parser.run p "x" |> ignore

      Expect.equal (created.Value, disposed.Value) (2, 2) "each run should create and dispose the resource once"

    testCase "should return the nesting depth when the recursive grammar parses balanced parentheses" <| fun () ->
      let p = parens ()

      let actual = Parser.run p "((()))"

      Expect.equal actual (Ok 3) "the grammar should count three levels"

    testCase "should fail at the missing parenthesis when the recursive grammar meets unbalanced input" <| fun () ->
      let p = parens ()

      let actual = Parser.run p "(()"

      expectErrorAt 3 actual
  ]

// ---- MonadState ----

[<Tests>]
let monadState =
  testList "MonadState" [
    testCase "should return the user state when get runs" <| fun () ->
      let p = get

      let actual = runWith 41 p ""

      Expect.equal actual (Ok 41) "get should return the initial user state"

    testCase "should replace the user state when put runs" <| fun () ->
      let p =
        monad {
          do! put 42
          return! get
        }

      let actual = runWith 41 p ""

      Expect.equal actual (Ok 42) "get after put should return the new state"

    testCase "should project the user state when gets runs" <| fun () ->
      let p = gets (fun s -> s * 2)

      let actual = runWith 21 p ""

      Expect.equal actual (Ok 42) "gets should apply the projection to the state"

    testCase "should update the user state when modify runs" <| fun () ->
      let p =
        monad {
          do! modify ((+) 1)
          return! get
        }

      let actual = runWith 41 p ""

      Expect.equal actual (Ok 42) "get after modify should return the updated state"
  ]

// ---- MonadError ----

[<Tests>]
let monadError =
  testList "MonadError" [
    testCase "should fail at the current index with the error when throw runs after consumed input" <| fun () ->
      let p: StringParser<char> = item 'a' *> item 'b' *> throw (XParsec.ErrorType.Message "x")
      let reference =
        Parser.create (XParsec.Combinators.(>>.) (XParsec.CharParsers.pstring "ab") (XParsec.Parsers.fail (XParsec.ErrorType.Message "x")))

      let actual = Parser.run p "ab"

      expectErrorAt 2 actual
      expectSame "ab" actual (Parser.run reference "ab") "throw should fail like XParsec's fail at the same position"
  ]

// ---- Alternative ----

[<Tests>]
let alternative =
  testList "Alternative" [
    testCase "should fail like pzero without consuming input when empty runs" <| fun () ->
      let p: StringParser<char> = empty

      let actual = Parser.run p "7"

      expectSame "7" actual (Parser.run (Parser.create XParsec.Parsers.pzero) "7") "empty should fail as XParsec's pzero does"

    testCase "should take the right parser when the left one fails" <| fun () ->
      let p = item 'a' <|> item 'b'

      let actual = Parser.run p "b"

      Expect.equal actual (Ok 'b') "<|> should fall back to the right parser"

    testCase "should restore the index and user state when the left parser fails after consuming input" <| fun () ->
      let left =
        monad {
          do! put 99
          let! a = item 'a'
          let! _ = item 'x'
          return 0, a
        }
      let right =
        monad {
          let! s = get
          let! a = item 'a'
          return s, a
        }
      let p = left <|> right

      let actual = runWith 7 p "ab"

      Expect.equal actual (Ok (7, 'a')) "the right parser should start at index 0 with the original state"

    testCase "should take the first parser that succeeds when choice is applied" <| fun () ->
      let p = choice [ item 'a'; item 'b'; item 'c' ]

      let actual = Parser.run p "c"

      Expect.equal actual (Ok 'c') "choice should fall through to the matching parser"

    testCase "should fail as the <|> fold of its branches when every branch fails" <| fun () ->
      let p = choice [ item 'a'; item 'b'; item 'c' ]

      let actual = Parser.run p "x"

      expectErrorAt 0 actual
      expectSame "x" actual (Parser.run (item 'a' <|> item 'b' <|> item 'c') "x") "choice should fail as the folded <|> does"

    testCase "should continue when the guard condition holds" <| fun () ->
      let p =
        monad {
          let! d = digit
          do! guard (d = '7')
          return d
        }

      let actual = Parser.run p "7"

      Expect.equal actual (Ok '7') "guard should let the parse continue"

    testCase "should fail after the consumed input when the guard condition fails" <| fun () ->
      let p =
        monad {
          let! d = digit
          do! guard (d = '7')
          return d
        }

      let actual = Parser.run p "5"

      expectErrorAt 1 actual

    testCase "should keep the value when it satisfies the mfilter predicate" <| fun () ->
      let p = mfilter ((=) '7') digit

      let actual = Parser.run p "7"

      Expect.equal actual (Ok '7') "mfilter should keep a value that satisfies the predicate"

    testCase "should fail when the value does not satisfy the mfilter predicate" <| fun () ->
      let p = mfilter ((=) '7') digit

      let actual = Parser.run p "5"

      expectErrorAt 1 actual

    testCase "should try each branch in order when monad.plus combines them" <| fun () ->
      let p =
        monad.plus {
          return! item 'a'
          return! item 'b'
        }

      let actual = Parser.run p "b"

      Expect.equal actual (Ok 'b') "monad.plus { } should fall back to the second branch"

    testList "laws" [
      testCase "should equal the parser when empty is on the left of <|>" <| fun () ->
        expectEquivalent (empty <|> digit) digit

      testCase "should equal the parser when empty is on the right of <|>" <| fun () ->
        expectEquivalent (digit <|> empty) digit
    ]
  ]

// ---- Monoid ----

[<Tests>]
let monoid =
  testList "Monoid" [
    testCase "should return the monoid's zero without consuming input when zero runs" <| fun () ->
      let p: StringParser<string> = zero

      let actual = Parser.run p ""

      Expect.equal actual (Ok "") "zero should return the empty string"

    testCase "should append both results in order when ++ is applied" <| fun () ->
      let p = map string (item 'a') ++ map string (item 'b')

      let actual = Parser.run p "ab"

      Expect.equal actual (Ok "ab") "++ should append the left result to the right one"

    testCase "should append both results in order when plus is applied" <| fun () ->
      let p = plus (map List.singleton (item 'a')) (map List.singleton (item 'b'))

      let actual = Parser.run p "ab"

      Expect.equal actual (Ok [ 'a'; 'b' ]) "plus should append the left list to the right one"

    testCase "should append every result in order when sum is applied" <| fun () ->
      let p = sum [ map string (item 'a'); map string (item 'b'); map string (item 'c') ]

      let actual = Parser.run p "abc"

      Expect.equal actual (Ok "abc") "sum should append the results in list order"
  ]

// ---- Zip ----

[<Tests>]
let zipRow =
  testList "Zip" [
    testCase "should pair both results in order when zip is applied" <| fun () ->
      let p = zip (item 'a') (item 'b')

      let actual = Parser.run p "ab"

      Expect.equal actual (Ok ('a', 'b')) "zip should run the left parser and then the right one"

    testCase "should fail at the right parser's index when the right parser fails" <| fun () ->
      let p = zip (item 'a') (item 'b')

      let actual = Parser.run p "ax"

      expectErrorAt 1 actual
  ]

// ---- Subset ----

let matchesOriginal
  name
  (wrapped: StringParser<'a>)
  (original: XParsec.Parser<'a, char, unit, XParsec.ReadableString>)
  matching
  failing
  =
  testCase $"should give XParsec's {name} result when run on matching and failing input" <| fun () ->
    let reference = Parser.create original

    let results = [ for input in matching @ failing -> input, Parser.run wrapped input, Parser.run reference input ]

    for input in matching do
      Expect.isOk (Parser.run reference input) $"XParsec's {name} should match %A{input}"
    for input in failing do
      Expect.isError (Parser.run reference input) $"XParsec's {name} should fail on %A{input}"
    for input, actual, expected in results do
      expectSame input actual expected $"{name} should give XParsec's result on %A{input}"

[<Tests>]
let itemsCharsNumbers =
  testList "Subset: items, chars, numbers" [
    matchesOriginal "pitem" (Parser.pitem 'a') (XParsec.Parsers.pitem 'a') [ "a" ] [ "b"; "" ]
    matchesOriginal "satisfy" (Parser.satisfy System.Char.IsDigit) (XParsec.Parsers.satisfy System.Char.IsDigit) [ "7" ] [ "x" ]
    matchesOriginal "anyOf" (Parser.anyOf [ 'a'; 'b' ]) (XParsec.Parsers.anyOf [ 'a'; 'b' ]) [ "b" ] [ "c" ]
    matchesOriginal "noneOf" (Parser.noneOf [ 'a'; 'b' ]) (XParsec.Parsers.noneOf [ 'a'; 'b' ]) [ "c" ] [ "a" ]
    matchesOriginal "eof" Parser.eof XParsec.Parsers.eof [ "" ] [ "x" ]
    matchesOriginal "pchar" (Parser.pchar 'a') (XParsec.CharParsers.pchar 'a') [ "a" ] [ "b" ]
    matchesOriginal "pstring" (Parser.pstring "ab") (XParsec.CharParsers.pstring "ab") [ "ab" ] [ "ax"; "a" ]
    matchesOriginal "anyChar" Parser.anyChar XParsec.CharParsers.anyChar [ "x" ] [ "" ]
    matchesOriginal "digit" Parser.digit XParsec.CharParsers.digit [ "7" ] [ "x" ]
    matchesOriginal "asciiLetter" Parser.asciiLetter XParsec.CharParsers.asciiLetter [ "a" ] [ "7" ]
    matchesOriginal "spaces" Parser.spaces XParsec.CharParsers.spaces [ "  x"; "x" ] []
    matchesOriginal "spaces1" Parser.spaces1 XParsec.CharParsers.spaces1 [ "  x" ] [ "x" ]
    matchesOriginal "newline" Parser.newline XParsec.CharParsers.newline [ "\n"; "\r\n" ] [ "x" ]
    matchesOriginal "manyChars" (Parser.manyChars Parser.digit) (XParsec.CharParsers.manyChars XParsec.CharParsers.digit) [ "78x"; "x" ] []
    matchesOriginal "many1Chars" (Parser.many1Chars Parser.digit) (XParsec.CharParsers.many1Chars XParsec.CharParsers.digit) [ "78x" ] [ "x" ]
    matchesOriginal "pint32" Parser.pint32 XParsec.CharParsers.pint32 [ "42"; "-7" ] [ "x" ]
    matchesOriginal "pint64" Parser.pint64 XParsec.CharParsers.pint64 [ "9999999999" ] [ "x" ]

    testCase "should run the value parsers when the user state is an int" <| fun () ->
      let p =
        monad {
          let! d = Parser.digit
          let! c = Parser.anyChar
          let! l = Parser.asciiLetter
          let! _ = Parser.newline
          do! Parser.spaces1
          let! n = Parser.pint32
          do! Parser.spaces
          let! big = Parser.pint64
          do! Parser.eof
          return d, c, l, n, big
        }

      let actual = runWith 0 p "7xa\n 42 9999999999"

      Expect.equal actual (Ok ('7', 'x', 'a', 42, 9999999999L)) "every value parser should run with an int user state"
  ]

[<Tests>]
let repetitionStructureLabels =
  let ab = Parser.pchar 'a' *> Parser.pchar 'b'
  let abOriginal = XParsec.Combinators.(>>.) (XParsec.CharParsers.pchar 'a') (XParsec.CharParsers.pchar 'b')
  let comma, commaOriginal = Parser.pchar ',', XParsec.CharParsers.pchar ','
  let itemsOnly original = XParsec.Combinators.(|>>) original (fun struct (items, _) -> items)

  testList "Subset: repetition, structure, labels" [
    matchesOriginal "many" (Parser.many ab) (XParsec.Combinators.many abOriginal) [ "abab"; ""; "abac" ] []
    matchesOriginal "many1" (Parser.many1 ab) (XParsec.Combinators.many1 abOriginal) [ "abab"; "abac" ] [ "x" ]
    matchesOriginal
      "sepBy"
      (Parser.digit |> Parser.sepBy comma)
      (itemsOnly (XParsec.Combinators.sepBy XParsec.CharParsers.digit commaOriginal))
      [ "1,2,3"; ""; "1,x" ]
      []
    matchesOriginal
      "sepBy1"
      (Parser.digit |> Parser.sepBy1 comma)
      (itemsOnly (XParsec.Combinators.sepBy1 XParsec.CharParsers.digit commaOriginal))
      [ "1,2" ]
      [ "x" ]
    matchesOriginal
      "sepEndBy"
      (Parser.digit |> Parser.sepEndBy comma)
      (itemsOnly (XParsec.Combinators.sepEndBy XParsec.CharParsers.digit commaOriginal))
      [ "1,2,"; "1,2" ]
      []
    matchesOriginal
      "manyTill"
      (ab |> Parser.manyTill (Parser.pchar '.'))
      (XParsec.Combinators.manyTill abOriginal (XParsec.CharParsers.pchar '.'))
      [ "abab."; "." ]
      [ "aba."; "ab" ]
    matchesOriginal "skipMany" (Parser.skipMany Parser.digit) (XParsec.Combinators.skipMany XParsec.CharParsers.digit) [ "123x"; "x" ] []
    matchesOriginal
      "between"
      (Parser.between (Parser.pchar '(') (Parser.pchar ')') Parser.digit)
      (XParsec.Combinators.between (XParsec.CharParsers.pchar '(') (XParsec.CharParsers.pchar ')') XParsec.CharParsers.digit)
      [ "(7)" ]
      [ "(7"; "7)" ]
    matchesOriginal "opt" (Parser.opt Parser.digit) (XParsec.Combinators.opt XParsec.CharParsers.digit) [ "7"; "x" ] []
    matchesOriginal "lookAhead" (Parser.lookAhead Parser.digit) (XParsec.Combinators.lookAhead XParsec.CharParsers.digit) [ "7" ] [ "x" ]
    matchesOriginal
      "notFollowedBy"
      (Parser.notFollowedBy Parser.digit)
      (XParsec.Combinators.notFollowedBy XParsec.CharParsers.digit)
      [ "x" ]
      [ "7" ]
    matchesOriginal
      "chainl1"
      (map toDigit Parser.digit |> Parser.chainl1 (Parser.pchar '-' *> result (-)))
      (XParsec.Combinators.chainl1
        (XParsec.Combinators.(|>>) XParsec.CharParsers.digit toDigit)
        (XParsec.Combinators.(>>%) (XParsec.CharParsers.pchar '-') (-)))
      [ "9-2-3" ]
      [ "x" ]
    matchesOriginal
      "<?> as label"
      (Parser.label "number" Parser.digit)
      (XParsec.Combinators.(<?>) XParsec.CharParsers.digit "number")
      [ "7" ]
      [ "x" ]
  ]

[<EntryPoint>]
let main argv = runTestsInAssemblyWithCLIArgs [] argv
