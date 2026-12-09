# regex-pike

`regex-pike` is a pure-Haskell regular expression library
with a linear-time guarantee. Matching is Thompson NFA
simulation (a Pike VM) over the RE2 / Rust `regex` syntax
class: literals, character classes including Unicode
properties, alternation, greedy and lazy quantifiers,
capturing and named groups, anchors, word boundaries, and
inline flags. Backreferences and lookaround are rejected at
compile time, by construction. Semantics are leftmost-first:
among matches beginning at the earliest position, the chosen
match is the one a backtracking engine would find first, and
capture groups take the values of that path. Match and
capture spans are half-open and are reported in byte offsets
into the UTF-8 encoding of the input and in code-point
offsets.

## Guarantee

For a compiled program of $m$ instructions and a text of $n$
code points, every search completes in $O(mn)$ time and
$O(m)$ auxiliary space, for every pattern and every input,
including adversarial patterns such as `(a+)+$` on
non-matching input.

Caseless matching implements UAX #21 with full case folding
(`(?i)strasse` matches `straße`), and matching is
insensitive to canonical equivalence (`å` matches `a`
followed by U+030A), with spans always reported exactly in
the original text. The precise semantics and the UTS #18
conformance statement are in
[docs/api.md](docs/api.md#caseless-and-canonical-semantics).

## Installation

Requires GHC 9.8–9.12 and `text >= 2.0`. Dependencies:
`base`, `bytestring`, `containers`, `mtl`, `text`, `vector`.

```
cabal build
cabal test
```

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
feature. Build and run them with `cabal run example-basic`
and likewise for the others.

## Documentation

- [docs/api.md](docs/api.md) — API reference: compilation
  and options, matching, replacement and splitting, errors,
  pattern syntax, caseless and canonical semantics, UTS #18
  conformance, and verification method.
- [performance.md](performance.md) — measured throughput
  (criterion) and the comparison against regex-tdfa.
- [CHANGELOG.md](CHANGELOG.md) — user-visible changes per
  release.

## License

Apache-2.0. See [LICENSE](LICENSE). Attribution
requirements are in [NOTICE](NOTICE): recipients must
reproduce the attribution notices there as required by
Section 4(d) of the Apache License.
