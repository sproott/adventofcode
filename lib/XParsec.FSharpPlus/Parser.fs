namespace XParsec.FSharpPlus

open XParsec

type Parser<'parsed, 't, 'state, 'input when 'input :> IReadable<'t, 'input>> =
  | Parser of XParsec.Parser<'parsed, 't, 'state, 'input>

  static member Map (Parser p: Parser<'Parsed, 'T, 'State, 'Input>, f: 'Parsed -> 'U) : Parser<'U, 'T, 'State, 'Input> =
    Parser (Combinators.(|>>) p f)

  static member Return (x: 'Parsed) : Parser<'Parsed, 'T, 'State, 'Input> =
    Parser (Parsers.preturn x)

  static member (<*>)
    (Parser f: Parser<'Parsed -> 'U, 'T, 'State, 'Input>, Parser x: Parser<'Parsed, 'T, 'State, 'Input>)
    : Parser<'U, 'T, 'State, 'Input> =
    Parser (Combinators.pipe2 f x (<|))

  static member Lift2
    (f: 'Parsed -> 'U -> 'V, Parser x: Parser<'Parsed, 'T, 'State, 'Input>, Parser y: Parser<'U, 'T, 'State, 'Input>)
    : Parser<'V, 'T, 'State, 'Input> =
    Parser (Combinators.pipe2 x y f)

  static member Lift3
    (
      f: 'Parsed -> 'U -> 'V -> 'W,
      Parser x: Parser<'Parsed, 'T, 'State, 'Input>,
      Parser y: Parser<'U, 'T, 'State, 'Input>,
      Parser z: Parser<'V, 'T, 'State, 'Input>
    ) : Parser<'W, 'T, 'State, 'Input> =
    Parser (Combinators.pipe3 x y z f)

  static member (>>=)
    (Parser p: Parser<'Parsed, 'T, 'State, 'Input>, f: 'Parsed -> Parser<'U, 'T, 'State, 'Input>)
    : Parser<'U, 'T, 'State, 'Input> =
    Parser (Combinators.(>>=) p (f >> fun (Parser q) -> q))

  static member Join (Parser p: Parser<Parser<'Parsed, 'T, 'State, 'Input>, 'T, 'State, 'Input>) : Parser<'Parsed, 'T, 'State, 'Input> =
    Parser (Combinators.(>>=) p (fun (Parser q) -> q))

  static member Delay (body: unit -> Parser<'Parsed, 'T, 'State, 'Input>) : Parser<'Parsed, 'T, 'State, 'Input> =
    Parser (fun reader ->
      let (Parser p) = body ()
      p reader)

  static member TryWith
    (Parser p: Parser<'Parsed, 'T, 'State, 'Input>, handler: exn -> Parser<'Parsed, 'T, 'State, 'Input>)
    : Parser<'Parsed, 'T, 'State, 'Input> =
    Parser (fun reader ->
      try
        p reader
      with e ->
        let (Parser h) = handler e
        h reader)

  static member TryFinally (Parser p: Parser<'Parsed, 'T, 'State, 'Input>, compensation: unit -> unit) : Parser<'Parsed, 'T, 'State, 'Input> =
    Parser (fun reader ->
      try
        p reader
      finally
        compensation ())

  static member get_Get () : Parser<'State, 'T, 'State, 'Input> =
    Parser Parsers.getUserState

  static member Put (state: 'State) : Parser<unit, 'T, 'State, 'Input> =
    Parser (Parsers.setUserState state)

  /// Fails with the error at the reader's current position, after any input already consumed.
  static member Throw (error: ErrorType<'T, 'State>) : Parser<'Parsed, 'T, 'State, 'Input> =
    Parser (Parsers.fail error)

  static member get_Empty () : Parser<'Parsed, 'T, 'State, 'Input> =
    Parser Parsers.pzero

  /// Runs the right parser when the left one fails, even after the left one consumed input:
  /// the reader's index and user state are restored before the right parser runs.
  static member (<|>) (Parser p1: Parser<'Parsed, 'T, 'State, 'Input>, Parser p2: Parser<'Parsed, 'T, 'State, 'Input>) : Parser<'Parsed, 'T, 'State, 'Input> =
    Parser (Combinators.(<|>) p1 p2)

  static member inline get_Zero () : Parser<'Parsed, 'T, 'State, 'Input> =
    Parser (Parsers.preturn FSharpPlus.Operators.zero)

  static member inline (+) (Parser x: Parser<'Parsed, 'T, 'State, 'Input>, Parser y: Parser<'Parsed, 'T, 'State, 'Input>) : Parser<'Parsed, 'T, 'State, 'Input> =
    Parser (Combinators.pipe2 x y FSharpPlus.Operators.plus)

  static member Zip (Parser x: Parser<'Parsed, 'T, 'State, 'Input>, Parser y: Parser<'U, 'T, 'State, 'Input>) : Parser<'Parsed * 'U, 'T, 'State, 'Input> =
    Parser (Combinators.pipe2 x y (fun a b -> a, b))

type StringParser<'a> = Parser<'a, char, unit, ReadableString>

[<RequireQualifiedAccess>]
module Parser =
  let create p = Parser p

  let value (Parser p) = p

  let run (Parser p: StringParser<'a>) (input: string) = p (Reader.ofString input ())

  let format input err = ErrorFormatting.formatStringError input err

  // ---- Items ----

  let pitem item = Parser (Parsers.pitem item)

  let satisfy predicate = Parser (Parsers.satisfy predicate)

  let anyOf items = Parser (Parsers.anyOf items)

  let noneOf items = Parser (Parsers.noneOf items)

  let eof<'T, 'State, 'Input when 'Input :> IReadable<'T, 'Input>> : Parser<unit, 'T, 'State, 'Input> =
    Parser Parsers.eof

  // ---- Chars ----

  let pchar c = Parser (CharParsers.pchar c)

  let pstring s = Parser (CharParsers.pstring s)

  let anyChar<'State, 'Input when 'Input :> IReadable<char, 'Input>> : Parser<char, char, 'State, 'Input> =
    Parser CharParsers.anyChar

  let digit<'State, 'Input when 'Input :> IReadable<char, 'Input>> : Parser<char, char, 'State, 'Input> =
    Parser CharParsers.digit

  let asciiLetter<'State, 'Input when 'Input :> IReadable<char, 'Input>> : Parser<char, char, 'State, 'Input> =
    Parser CharParsers.asciiLetter

  let spaces<'State, 'Input when 'Input :> IReadable<char, 'Input>> : Parser<unit, char, 'State, 'Input> =
    Parser CharParsers.spaces

  let spaces1<'State, 'Input when 'State: equality and 'Input :> IReadable<char, 'Input>> : Parser<unit, char, 'State, 'Input> =
    Parser CharParsers.spaces1

  let newline<'State, 'Input when 'Input :> IReadable<char, 'Input>> : Parser<char, char, 'State, 'Input> =
    Parser CharParsers.newline

  let manyChars (Parser p) = Parser (CharParsers.manyChars p)

  let many1Chars (Parser p) = Parser (CharParsers.many1Chars p)

  // ---- Numbers ----

  let pint32<'State, 'Input when 'State: equality and 'Input :> IReadable<char, 'Input>> : Parser<int, char, 'State, 'Input> =
    Parser CharParsers.pint32

  let pint64<'State, 'Input when 'State: equality and 'Input :> IReadable<char, 'Input>> : Parser<int64, char, 'State, 'Input> =
    Parser CharParsers.pint64

  // ---- Repetition ----

  let many (Parser p) = Parser (Combinators.many p)

  let many1 (Parser p) = Parser (Combinators.many1 p)

  let private dropSeparators (struct (items, _)) = items

  let sepBy (Parser separator) (Parser p) = Parser (Combinators.(|>>) (Combinators.sepBy p separator) dropSeparators)

  let sepBy1 (Parser separator) (Parser p) = Parser (Combinators.(|>>) (Combinators.sepBy1 p separator) dropSeparators)

  let sepEndBy (Parser separator) (Parser p) = Parser (Combinators.(|>>) (Combinators.sepEndBy p separator) dropSeparators)

  let manyTill (Parser terminator) (Parser p) = Parser (Combinators.manyTill p terminator)

  let skipMany (Parser p) = Parser (Combinators.skipMany p)

  // ---- Structure ----

  let between (Parser opening) (Parser closing) (Parser p) = Parser (Combinators.between opening closing p)

  let opt (Parser p) = Parser (Combinators.opt p)

  let lookAhead (Parser p) = Parser (Combinators.lookAhead p)

  let notFollowedBy (Parser p) = Parser (Combinators.notFollowedBy p)

  let chainl1 (Parser operator) (Parser p) = Parser (Combinators.chainl1 p operator)

  // ---- Labels ----

  let label name (Parser p) = Parser (Combinators.(<?>) p name)
