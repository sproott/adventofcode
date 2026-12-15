# Spec: XParsec.FSharpPlus

## Objective

A library that wraps the XParsec parser type so FSharpPlus's generic functions,
operators and computation expressions accept it as a first-class instance. Advent of
Code solutions can then write parsers with `map`, `<*>`, `>>=`, `<|>`, `traverse`,
`monad { }`, `monad.plus { }`, `applicative { }`, `get`/`put` and `throw`. The
parsing itself stays XParsec's: backtracking, error trees and user state.

The 2026 solutions use the library. Each day receives the whole input file as one
string, and `Parser.parse p >> solve` turns that string into the solver's input.

The user is the repo owner, writing AoC solutions in F# with FSharpPlus.

### Why a wrapper is required

`XParsec.Parser<'Parsed,'T,'State,'Input>` is a type abbreviation for the function
type `Reader<'T,'State,'Input> -> Result<'Parsed, ParseError<'T,'State>>`. F# cannot
attach static members to an abbreviation. FSharpPlus also resolves raw functions to its
built-in Reader-monad instances (`Map` on `'R -> 'T` is composition, and `Delay`,
`TryWith` and `TryFinally` have `'R -> _` overloads). On a raw XParsec parser, `map`
and `>>=` would therefore act on the `Result`, not on the parsed value. The wrapper is
a single-case union with its own static members, following the model of
`FSharpPlus.Data.State`.

### Typeclass coverage

Implemented. Each row's FSharpPlus functions must compile and behave as stated on
`Parser`:

| Abstraction            | FSharpPlus surface that must work                                                      | Semantics                                                                                           |
| ---------------------- | -------------------------------------------------------------------------------------- | --------------------------------------------------------------------------------------------------- |
| Functor                | `map`, `<!>`, `<<\|`, `\|>>`, `unzip`                                                  | Map over the parsed value                                                                           |
| Applicative            | `result`, `<*>`, `*>`, `<*`, `lift2`, `lift3`, `applicative { let! … and! … }`, `traverse`/`sequence` (list, array, option) into `Parser` | Sequential: left side then right side                                                              |
| Monad                  | `>>=`, `=<<`, `>=>`, `join`, `monad { }`, `monad' { }`                                 | Sequential binding                                                                                  |
| CE plumbing (lazy)     | in `monad { }`: `if … then` without `else`, `for`, `while`, `try/with`, `try/finally`, `use`, recursive definitions | `Delay` defers building the body until the parser runs. `TryWith`/`TryFinally` guard the run, not the construction. A `try/with` handler's parser runs from the reader's position at the time of the exception. |
| Alternative / MonadPlus | `empty`, `<\|>`, `choice`, `guard`, `mfilter`, `monad.plus { }`                       | `<\|>` delegates to XParsec and always backtracks: on failure, the reader's index **and user state** are restored before the next branch runs. `choice` is FSharpPlus's fold of `<\|>`: it gives the same results and backtracking as XParsec's `choice`, but when every branch fails the error nests in pairs ("Both parsers failed") where XParsec's is flat ("All choices failed"). `empty` = XParsec `pzero` (an `Empty` error) and is the identity of `<\|>`, error text included. |
| Monoid (lifted)        | `zero`, `++`/`plus`, `sum`                                                             | `p1 ++ p2` = `lift2 plus p1 p2`, and `zero` = `result zero`. Requires the parsed type to be a monoid. |
| Zip                    | `zip`                                                                                  | `lift2 tuple2`: sequential, like `FSharpPlus.Data.State`                                            |
| MonadState             | `get`, `put`, `gets`, `modify`                                                         | Read and write XParsec's user `'State` (`getUserState` / `setUserState`). `put` and `modify` need a context that fixes their type, such as `do! put x` in `monad { }`: `put x *> p` does not infer. |
| MonadError (`throw` only) | `throw`                                                                             | `throw (e: ErrorType<'T,'State>)` fails at the current position with `e`, as XParsec's `fail` does. |

How the instances resolve. Each point is a constraint that a simpler-looking version breaks:

- The union declares lowercase type parameters (`'parsed, 't, 'state, 'input`), and every
  static member declares its own (`'Parsed, 'T, 'State, 'Input`), as
  `FSharpPlus.Data.State<'s,'t>` does. FSharpPlus can then infer a member's source type
  from its result type. `let! s = get` in `monad { }` needs this.
- `Join` is a member, because FSharpPlus does not derive `join` from `>>=` for `Parser`.
- `use` in `monad { }` needs no `Using` member: FSharpPlus builds it from `TryFinally`.
- `get_Zero` and `(+)` are required. Without them FSharpPlus falls back to the Alternative
  instance, so `zero` would be `empty` and `++` would be `<|>`.
- There is no `Choice` member. FSharpPlus's `choice` overloads for list, array and seq take
  priority over any member on the element type, so such a member is never called.

Not implemented, because no lawful instance exists for a parser:

| Abstraction                                       | Reason                                                                                         |
| ------------------------------------------------- | ---------------------------------------------------------------------------------------------- |
| ZipApplicative (`pur`, `<.>`, `map2`, `map3`)     | Violates its own law `unzip >> zip = id`: `zip` of the two halves runs the parser's effects twice. |
| Foldable, Traversable, Bifoldable, Bitraversable  | A parser holds no value until it runs. It *is* usable as the applicative inside `traverse`/`sequence`. |
| Comonad (`extract`, `extend`, `duplicate`)        | Cannot extract a value without input                                                           |
| Bifunctor                                         | The error type is fixed by `'T` and `'State`, so it is not a free type parameter               |
| Contravariant, Profunctor, Category, Arrow*       | `'Input` appears in both variances through `Reader`                                            |
| MonadReader, MonadWriter, MonadCont, MonadTrans, MonadAsync | No environment, log, continuation, inner monad or async layer to map onto           |

Cut by choice: MonadError's `catch`. XParsec has no combinator that hands an error back
to user code mid-parse, and `<|>`, `choice` and `label` cover backtracking and error
messages. FSharpPlus resolves `throw` and `catch` through separate members, so `throw`
works without `catch`. With no `catch`, no MonadError law applies, and `throw` takes an
`ErrorType` alone.

### XParsec interop

- `Parser.create : XParsec.Parser<…> -> Parser<…>` and `Parser.value : Parser<…> -> XParsec.Parser<…>`
  lift and unwrap any XParsec parser. Any XParsec function outside the wrapped subset
  is still reachable this way.
- `Parser.run : Parser<'a, char, unit, ReadableString> -> string -> Result<'a, ParseError<char, unit>>`.
- `Parser.format : string -> ParseError<char, 'State> -> string` renders the error of a run
  on that input. It delegates to `ErrorFormatting.formatStringError`, which needs the
  input to show lines and columns.
- Wrapped AoC subset. Each one has the same name and the same result shape as the
  XParsec original (e.g. `many` → `ImmutableArray<'a>`, `sepBy` →
  `struct (ImmutableArray<'a> * ImmutableArray<'sep>)`):
  - items: `pitem`, `satisfy`, `anyOf`, `noneOf`, `eof`
  - chars: `pchar`, `pstring`, `anyChar`, `digit`, `asciiLetter`, `spaces`, `spaces1`, `newline`, `manyChars`, `many1Chars`
  - numbers: `pint32`, `pint64`
  - repetition: `many`, `many1`, `sepBy`, `sepBy1`, `sepEndBy`, `manyTill`, `skipMany`
  - structure: `between`, `opt`, `lookAhead`, `notFollowedBy`, `chainl1`
  - labels: `label name parser` (XParsec `parser <?> name`; exposed as a function, so no new
    operator is defined)
- Combinators that FSharpPlus already covers are not re-wrapped: `<|>`, `choice`,
  `>>=`, `|>>`, `preturn`, `pzero`, `tuple2..5`, `pipe2..5`.
- Value restriction: library-level parsers that are values (e.g. `digit`) are declared
  as explicit type functions (`let digit<'State, 'Input …> : Parser<…> = …`), so they
  stay generic. Client code annotates top-level parsers with the
  `StringParser<'a> = Parser<'a, char, unit, ReadableString>` alias.
- Client code opens `FSharpPlus` and `XParsec.FSharpPlus`. XParsec's `<|>`, `>>=` and
  `|>>` clash with FSharpPlus's, and whichever is opened last wins. `XParsec.Combinators`
  is `[<AutoOpen>]`, so `open XParsec` brings its operators in too. Code that needs other
  XParsec names opens `XParsec` before `FSharpPlus`, or qualifies them
  (`XParsec.Reader.ofString`).

### 2026 consumer

- `Solve = string -> int`. `Program.fs` passes the whole input file to the solver
  without splitting it.
- `lines : string -> string list` in `Utils` splits on `'\n'` and drops empty lines.
  Line-based days put `lines >>` in front of `parse` in their `day` line.
- `Parser.parse : StringParser<'a> -> string -> 'a` is in a `module Parser` in `Utils`.
  It runs `p <* Parser.spaces <* Parser.eof`: input files end in `\n`, so trailing
  whitespace is accepted, and any other input that is left over is an error. It returns
  the parsed value. On an error, it raises an exception with the message
  `Parser.format input error`.
  - Whole input: `Parser.parse p >> solve1`
  - Per line: `lines >> List.map (Parser.parse line)`
- `2026/repl.fsx` loads the library's `Parser.fs` after the Paket load script, so
  `Utils.fs` also loads in the REPL.
- The justfile's `new` recipe writes a Day whose `parse` takes the whole input.

## Tech Stack

- F# on .NET 11 (`net11.0`) for every F# project: `2023`, `2026`, the library and its
  tests. Building needs the .NET 11 SDK.
- FSharp.Core ~> 10.0 (locked at 10.1.405)
- FSharpPlus 1.9.1
- XParsec 1.0.0 (netstandard2.0/net8.0, FSharp.Core >= 8.0.300)
- Expecto 11.1.1 (tests only; brings Mono.Cecil 0.11.6)
- Paket 12.0.2 as a local dotnet tool, with a single Paket root at the repo's top level:
  one `paket.dependencies` and one `paket.lock`, a single main group, and
  `framework: net11.0`. With one group, the REPL's load script also loads Expecto. Paket 10.3.1 does not know `net11.0`. Paket 12.0.2 does, and it
  runs on the .NET 11 runtime.

## Commands

```
Restore:  dotnet tool restore && dotnet paket restore
Build:    dotnet build lib/XParsec.FSharpPlus/XParsec.FSharpPlus.fsproj
Test:     dotnet run --project lib/XParsec.FSharpPlus.Tests
Consumer: dotnet build 2026/AOC2026.fsproj
Run day:  cd 2026 && dotnet run -- <day> <part>
REPL:     cd 2026 && just repl
2023:     dotnet build 2023/AOC2023.fsproj
```

All commands are run from the worktree root, `AOC-xparsec-fsharpplus/`. After an edit to
`paket.dependencies`, run `dotnet paket install`, not `restore`.

## Project Structure

```
paket.dependencies, paket.lock      → the repo's only Paket root
.config/dotnet-tools.json           → Paket 12.0.2
.gitignore                          → .paket/, paket-files/, bin/, obj/
lib/
  XParsec.FSharpPlus/
    XParsec.FSharpPlus.fsproj   → library, namespace XParsec.FSharpPlus
    paket.references            → FSharp.Core, FSharpPlus, XParsec
    Parser.fs                   → wrapper type + instances, then the Parser companion module (adapters, subset)
  XParsec.FSharpPlus.Tests/
    XParsec.FSharpPlus.Tests.fsproj → Exe, Expecto runner
    paket.references            → FSharp.Core, Expecto
    Tests.fs
2023/
  AOC2023.fsproj, paket.references (FSharp.Core)
2026/
  AOC2026.fsproj                → + ProjectReference to lib/XParsec.FSharpPlus
  paket.references              → FSharp.Core, FSharpPlus
  Types.fs                      → Solve = string -> int
  Utils.fs                      → lines, Parser.parse
  Program.fs                    → passes the whole input file
  repl.fsx, justfile            → load from the root .paket/; `just repl` generates it from the root
docs/specs/xparsec-fsharpplus/spec.md
```

Each `.fsproj` imports the root `.paket/Paket.Restore.targets` by relative path.

## Code Style

The house style (`~/.claude/rules/style.md`) applies, with 2-space indentation as in
`2026/`. The intended shape:

```fsharp
namespace XParsec.FSharpPlus

open XParsec

type Parser<'parsed, 't, 'state, 'input when 'input :> IReadable<'t, 'input>> =
  | Parser of XParsec.Parser<'parsed, 't, 'state, 'input>

  static member Map (Parser p: Parser<'Parsed, 'T, 'State, 'Input>, f: 'Parsed -> 'U) : Parser<'U, 'T, 'State, 'Input> =
    Parser (Combinators.(|>>) p f)

  static member Return (x: 'Parsed) : Parser<'Parsed, 'T, 'State, 'Input> =
    Parser (Parsers.preturn x)

  static member (<|>) (Parser p1: Parser<'Parsed, 'T, 'State, 'Input>, Parser p2: Parser<'Parsed, 'T, 'State, 'Input>) : Parser<'Parsed, 'T, 'State, 'Input> =
    Parser (Combinators.(<|>) p1 p2)

[<RequireQualifiedAccess>]
module Parser =
  let create p = Parser p
  let value (Parser p) = p
```

- The companion vocabulary is `create` / `value` / `format`, with no synonyms such as
  `ofXParsec`, `toXParsec` or `lift`.
- Every member delegates to an XParsec function where one exists. Parsing logic is
  never reimplemented.
- `try/with` and `try/finally` appear only inside `TryWith`/`TryFinally`, each
  spanning the whole member body.
- No `[<AutoOpen>]` in the library. No new operators: `label` stands in for `<?>`.
- `///` comments only where the contract is not visible from the signature: backtracking
  and state restore on `<|>`, the position at which `throw` reports.

## Testing Strategy

- Expecto, in `lib/XParsec.FSharpPlus.Tests`, run with `dotnet run`. Case names follow
  the house "should … when …" convention.
- There is at least one test per row of the typeclass table, exercising every listed
  function, operator and CE construct on real string input. Cases with `unit` state go
  through `Parser.run`. Cases that need another user state run
  `Parser.value p (Reader.ofString input state)`, because `Parser.run` fixes the state
  to `unit`.
- Law checks are example-based over a fixed set of inputs, so no FsCheck: Functor
  (identity, composition), Applicative and Monad (identity, associativity), and
  Alternative (`empty` is the identity of `<|>`).
- Results are compared on the `Ok` value, or on the error's `Position.Index` and its
  `formatStringError` rendering. `ErrorType` values are never compared structurally, for
  two reasons. Nested errors hold child positions that carry each run's own `ReaderId`.
  `ExpectedSeq` and the related cases hold `'T seq`, which may compare by reference.
- Behaviour tests also cover:
  - `<|>` backtracks after partial consumption and restores user state.
  - `throw` reports its error at the position where it ran.
  - A recursive grammar (nested parentheses) built with `monad { }` runs.
  - `while`/`for` in `monad { }` terminate.
  - Constructing a `monad { }` parser runs nothing. Its body, `finally` blocks and `use`
    disposals run once per run.
  - `choice` fails as the `<|>` fold of its branches does.
- Each wrapped subset combinator is checked against its XParsec original on the same
  inputs: same `Ok` value, or same error index and rendering. Each case lists inputs the
  original matches and inputs it rejects, and asserts that the original does so, so no case
  passes vacuously. `many`, `sepBy` and `manyTill` include an input where an iteration
  consumes input and then fails.
- The tests never open `XParsec`. They qualify its names, so XParsec's operators stay out
  of scope.

## Boundaries

- Always: follow the house style; delegate to XParsec; keep XParsec's result shapes;
  run the tests and the 2023 and 2026 builds before every commit; work only inside the
  worktree `AOC-xparsec-fsharpplus` (branch `xparsec-fsharpplus`).
- Ask first:
  - dependencies beyond FSharpPlus, XParsec and Expecto;
  - version changes beyond those in Tech Stack;
  - wrapping XParsec functions beyond the listed subset;
  - edits to `2026/Day*.fs` other than their `day` line;
  - commits, which are signed and need KeePass unlocked.
- Never:
  - touch the main checkout;
  - use `failwith`, `:?>` or `unbox` in `lib/`;
  - reimplement XParsec combinators;
  - expose XParsec's operators from the wrapper namespace.

## Success Criteria

1. `dotnet build` succeeds for the library, the tests, `2026/AOC2026.fsproj` and
   `2023/AOC2023.fsproj`, with no warnings originating in `lib/XParsec.FSharpPlus`.
2. `dotnet run --project lib/XParsec.FSharpPlus.Tests` exits 0, with the coverage
   listed under Testing Strategy.
3. Every function, operator and CE in the "Implemented" table compiles against
   `Parser` without type annotations beyond the parser's own type, used as the tests use
   it (`put` and `modify` inside `monad { }`). The tests prove it.
4. Every subset combinator is reachable as `Parser.<name>` and matches the XParsec
   original's behaviour.
5. 2026 references the library and builds. Days 1–5 give the same answers with
   whole-file input as with line input. Each Day file changes only in its `day` line.
6. `just repl` in `2026/` loads `Types.fs` and `Utils.fs` together with the library.

## Assumptions

1. The worktree is `../AOC-xparsec-fsharpplus` on branch `xparsec-fsharpplus`, cut
   from `main` at `164dd70`. The main checkout's uncommitted work (Day 6, `Solve`
   returning `string`, FSharpx.Collections) is not part of it. The user rebases that
   work onto this branch after this work is complete.
2. XParsec's own `parser { }` CE stays usable through `Parser.value`, but is not part
   of this work.

## Open Questions

None.
