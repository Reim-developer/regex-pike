# regex-pike

A pure-Haskell regular expression engine with a linear-time
guarantee. Matching is Thompson NFA simulation (a Pike VM):
for a compiled program of $m$ instructions and a text of $n$
code points, every search completes in $O(mn)$ time and
$O(m)$ auxiliary space, on every input. There are no
pathological cases.

Semantics are leftmost-first (Perl-style priority), the
semantics of RE2 and Rust's `regex` crate: `a|ab` matches
`a` in `ab`, and capture groups take the values a backtracking
engine would choose, computed in lockstep.

## Definitions

- A *pattern* is a `Text` value in the syntax of
  [Syntax](#syntax). `compile` turns a pattern into a
  `Regex` or an `Error`.
- A *match* is a span of the input text, reported in byte
  offsets into the UTF-8 encoding of the input and in
  code-point offsets.
- A *capture group* is a parenthesized subpattern. Group 0 is
  the whole match. A group that did not participate in a
  match has no span.

## Usage

```haskell
{-# LANGUAGE OverloadedStrings #-}

import Text.Regex.Pike

main :: IO ()
main =
  case compile "(?<user>\\w+)@(?<host>[\\w.]+)" of
    Left e -> putStrLn ("compile error: " ++ show (errorMessage e))
    Right re ->
      case find re "mail user@example.com today" of
        Just m -> do
          putStrLn ("whole: " ++ show (matchText m))
          putStrLn ("user: " ++ show (namedGroupText m "user"))
          putStrLn ("host: " ++ show (namedGroupText m "host"))
        Nothing -> putStrLn "no match"
```

Output:

```
whole: "user@example.com"
user: Just "user"
host: Just "example.com"
```

The `examples/` directory contains one runnable program per
feature: basic matching, captures, `findAll`, replacement,
Unicode classes, flags, and error handling. Build and run
them with `cabal run example-basic` and likewise for the
others.

## API

| Function | Type | Meaning |
|---|---|---|
| `compile` | `Text -> Either Error Regex` | Compile with default options. |
| `compileWith` | `Options -> Text -> Either Error Regex` | Compile with options. |
| `compileBytes` | `Options -> ByteString -> Either Error Regex` | Compile a UTF-8 pattern. |
| `patternText` | `Regex -> Text` | The pattern a `Regex` was compiled from. |
| `groupCount` | `Regex -> Int` | Number of capture groups, excluding group 0. |
| `groupNames` | `Regex -> [Maybe Text]` | Group names in group order. |
| `isMatch` | `Regex -> Text -> Bool` | Whether a match exists. |
| `find` | `Regex -> Text -> Maybe Match` | Leftmost-first match. |
| `captures` | `Regex -> Text -> Maybe Match` | Alias of `find`. |
| `findAll` | `Regex -> Text -> [Match]` | All non-overlapping matches, lazily. |
| `findAll'` | `Regex -> Text -> Vector Match` | All matches, strictly. |
| `fullMatch` | `Regex -> Text -> Maybe Match` | Match the whole text. |
| `matchAt` | `Regex -> Text -> Int -> Maybe Match` | Match anchored at a byte offset. |
| `replace` | `Regex -> Text -> Text -> Text` | Replace with a template (`$1`, `${name}`, `$0`, `$$`). |
| `replaceChecked` | `Regex -> Text -> Text -> Either Error Text` | Template replacement with unknown-group errors. |
| `replaceWith` | `Regex -> (Match -> Text) -> Text -> Text` | Replace by function. |
| `split` | `Regex -> Text -> [Text]` | Split at matches. |
| `splitWith` | `SplitOptions -> Regex -> Text -> [Text]` | Split with limit/captures options. |
| `findBytes` | `Regex -> ByteString -> Either Error (Maybe Match)` | Search UTF-8 bytes. |
| `renderError` | `Text -> Error -> Text` | Render an error with a caret at its span. |
| `errorMessage` | `Error -> Text` | One-line error description. |
| `unicodeVersion` | `String` | Unicode version of the property tables (`"16.0.0"`). |

`Match` carries `matchSpan` (bytes), `matchCharSpan`
(code points), `matchGroups`, `matchCharGroups`,
`matchText`, `matchGroupNames`, `matchInput`, and
`matchInputBytes` (the UTF-8 encoding of the input, from
which group texts are sliced). `groupSpan`, `groupCharSpan`,
`groupText`, `namedGroup`, and `namedGroupText` project
individual groups.

### Options

| Field | Default | Meaning |
|---|---|---|
| `optCaseInsensitive` | `False` | Simple case folding. |
| `optMultiLine` | `False` | `^`/`$` at line boundaries. |
| `optDotAll` | `False` | `.` matches newline. |
| `optIgnoreWhitespace` | `False` | Extended (`x`) mode. |
| `optSwapGreed` | `False` | Swap greedy/lazy. |
| `optCRLF` | `False` | CRLF line terminators. |
| `optLongestMatch` | `False` | Longest overall match (captures leftmost-first for that span; not POSIX submatches). |
| `optUnicode` | `True` | Unicode `\d\w\s\b`; ASCII when `False`. |
| `optMaxProgramSize` | `100000` | Program-size cap, in instructions. |

## Syntax

| Feature | Syntax |
|---|---|
| Literals | any character except metacharacters; `\` + punctuation |
| Dot | `.` — any code point except `\n`; any code point with `s` |
| Classes | `[xyz]`, `[^xyz]`, ranges, nesting, set operations `&&`, `--`, `~~` |
| Perl classes | `\d \D \s \S \w \W` (Unicode by default) |
| POSIX classes | `[[:alpha:]]`, `[[:^digit:]]`, … (ASCII) |
| Unicode classes | `\p{L}`, `\p{Greek}`, `\p{gc=Lu}`, `\p{scx:Greek}`, `\p{age:3.0}`, `\P{...}` |
| Alternation | `x\|y` (prefer `x`) |
| Quantifiers | `* + ? {n} {n,} {n,m}`, lazy forms `*? +? ?? {n,m}?` |
| Groups | `(re)`, `(?:re)`, `(?<name>re)`, `(?P<name>re)` |
| Anchors | `^ $ \A \z \b \B \b{start} \b{end} \b{start-half} \b{end-half}` |
| Flags | `i m s x U u R`; `(?flags)`, `(?flags:re)`, `(?flags-flags:re)` |
| Escapes | `\n \r \t \f \v \a`, `\xHH`, `\x{...}`, `\u{...}`, `\uHHHH`, `\UHHHHHHHH`, `\Q...\E` |

Requirements and limits:

- Repetition bounds are at most 1000. The compiled program
  is at most `optMaxProgramSize` instructions (default
  100000); the estimate is computed with saturating
  arithmetic before emission, so `(a{1000}){1000}` is a
  compile error, not an allocation.
- Group and class nesting is at most 128 deep.
- Backreferences, lookaround, atomic groups, and
  conditionals are compile errors (`Unsupported`, with a
  hint). `\Z` is rejected; use `\z`.
- Case-insensitive matching uses Unicode simple case
  folding: `(?i)s` matches `ſ` and `(?i)k` matches `K`,
  but `(?i)ss` does not match `ß`.
- `$` without `m` matches only at the end of the text; it
  does not match before a final newline.
- `.` consumes one Unicode scalar value, not a grapheme
  cluster.

## Errors

Compilation failure is a value:

```haskell
data Error
  = ParseError     { eSpan :: Span, eKind :: ParseErrorKind }
  | ProgramTooLarge{ eCap :: Int, eEstimated :: Int, eSpan :: Span }
  | Unsupported    { eSpan :: Span, eFeature :: Text, eHint :: Text }
  | InvalidUtf8    { eOffset :: Int }
  | InvalidTemplate{ eSpan :: Span, eMessage :: Text }
```

`renderError` renders an error against the pattern with a
caret underline at the span.

## Unicode

Unicode version 16.0.0. Property tables are generated from
the Unicode Character Database by `scripts/gen_unicode.py`
and checked in; Hackage builds do not run the generator.
Regeneration:

```
python3 scripts/fetch_ucd.py
python3 scripts/gen_unicode.py
```

`\w` is Alphabetic ∪ M ∪ Nd ∪ Pc ∪ Join_Control (UTS #18),
so `\w+` matches `a` + U+200C + `b` as one word.

## Complexity

Matching is $O(mn)$ time and $O(m)$ space in the worst case,
including patterns such as `(a+)+$` on non-matching input.
The test suite asserts a thread-step bound of
$2(n+1)m$ on adversarial patterns at $n = 10^4$ and
$n = 10^5$. Measured throughput and the comparison against
regex-tdfa are in [performance.md](performance.md).

## Verification

Correctness is established against the Rust `regex` crate
(1.13.2) as a differential oracle: grammar-generated
patterns and texts are run through both engines in find-all
mode and compared on match spans and all capture spans, in
byte and code-point offsets. The harness is
`test/Differential.hs` (`cabal run differential`). Results
for 0.1.0 are recorded in
[performance.md](performance.md).

## Building

Requires GHC 9.8–9.12 and `text >= 2.0`. Dependencies:
`base`, `bytestring`, `containers`, `mtl`, `text`, `vector`.

```
cabal build
cabal test
```

## License

Apache-2.0. See [LICENSE](LICENSE). Attribution
requirements are in [NOTICE](NOTICE): recipients must
reproduce the attribution notices there as required by
Section 4(d) of the Apache License.
