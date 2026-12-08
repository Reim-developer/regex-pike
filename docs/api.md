# regex-pike API reference

This document is the reference for the public API of
`Text.Regex.Pike` and for the pattern syntax it accepts.
[README.md](../README.md) states the library's definition and
guarantee; [performance.md](../performance.md) states measured
throughput. Terms defined in the README (pattern, match,
capture group, span) are used with those meanings here.

## Conventions

- A *span* is a pair of offsets delimiting a substring. Byte
  spans are offsets into the UTF-8 encoding of the input;
  code-point spans are offsets in code points. Both are
  half-open: `Span s e` covers offsets $s \le i < e$.
- Matching semantics are *leftmost-first*: among matches
  beginning at the earliest position, the match chosen is the
  one a backtracking engine would find first, with alternation
  preferring earlier branches and quantifiers preferring more
  repetitions unless lazy. Capture groups take the values of
  that leftmost-first path.
- Compilation failure is a value of type `Error`; no function
  in this API throws exceptions for pattern or input defects.
- For a compiled program of $m$ instructions and a text of
  $n$ code points, every search completes in $O(mn)$ time and
  $O(m)$ auxiliary space. This bound holds for every pattern
  and every input, including adversarial ones.

## Compilation

### `Regex`

```haskell
data Regex
```

A compiled regular expression. `Regex` is opaque; construct
it with `compile`, `compileWith`, or `compileBytes`.

### `Options`

```haskell
data Options = Options
  { optCaseInsensitive     :: Bool
  , optMultiLine           :: Bool
  , optDotAll              :: Bool
  , optIgnoreWhitespace    :: Bool
  , optSwapGreed           :: Bool
  , optCRLF                :: Bool
  , optLongestMatch        :: Bool
  , optUnicode             :: Bool
  , optMaxProgramSize      :: Int
  , optFullCaseFolding     :: Bool
  , optCanonicalEquivalence :: Bool
  , optGraphemeClusters    :: Bool
  }
```

| Field | Default | Requirement / semantics |
|---|---|---|
| `optCaseInsensitive` | `False` | Case-insensitive matching, as if every atom carried the `i` flag. Folding is governed by `optFullCaseFolding`. |
| `optMultiLine` | `False` | `^` and `$` match at line boundaries (after/before `\n`; with `optCRLF`, at CRLF-aware boundaries). |
| `optDotAll` | `False` | `.` matches every code point, including `\n`. |
| `optIgnoreWhitespace` | `False` | Extended mode: unescaped whitespace in the pattern is ignored and `#` begins a comment to end of line. |
| `optSwapGreed` | `False` | Greedy quantifiers become lazy and lazy quantifiers greedy. |
| `optCRLF` | `False` | Line terminators are `\r`, `\n`, and `\r\n`; affects `^`, `$`, and `.` (dot does not match `\r` or `\n`). |
| `optLongestMatch` | `False` | Select the longest overall match at the leftmost position. Captures are leftmost-first among paths producing that span; this is not POSIX submatch semantics. |
| `optUnicode` | `True` | Unicode definitions for `\d`, `\w`, `\s`, `\b`, and property classes. When `False`, those use ASCII definitions and `\p{...}` classes are a compile error (`UnicodeNotAllowed`). |
| `optMaxProgramSize` | `1000000` | Maximum compiled program size in instructions. Compilation estimates the size with saturating arithmetic before emission and fails with `ProgramTooLarge` when the estimate exceeds this cap. |
| `optFullCaseFolding` | `True` | Caseless matching uses full case folding (UAX #21, CaseFolding.txt status C and F mappings): `(?i)strasse` matches `straße`. When `False`, caseless matching uses simple case folding (status C and S mappings): `(?i)ss` does not match `ß`. |
| `optCanonicalEquivalence` | `True` | Matching is insensitive to canonical equivalence: pattern and text match up to canonical decomposition and reordering, so `å` (U+00E5) matches `a` followed by U+030A, in either normalization form. Spans always refer to the original text. See [Caseless and canonical semantics](#caseless-and-canonical-semantics). |
| `optGraphemeClusters` | `False` | Grapheme-cluster mode (UTS #18 §2.2.1): match boundaries fall on extended grapheme cluster boundaries (UAX #29), and `.` matches one whole cluster. See [Caseless and canonical semantics](#caseless-and-canonical-semantics). |

### `defaultOptions`

```haskell
defaultOptions :: Options
```

The defaults in the table above: Unicode mode on, full case
folding on, canonical equivalence on, every other flag off,
program-size cap 1000000 instructions.

### `compile`

```haskell
compile :: Text -> Either Error Regex
```

Compiles a pattern with `defaultOptions`. Returns `Left` with
an `Error` value on any syntax or size failure.

```haskell
>>> fmap patternText (compile "a+")
Right "a+"
>>> either errorMessage (const "compiled") (compile "a[")
"unclosed character class"
```

### `compileWith`

```haskell
compileWith :: Options -> Text -> Either Error Regex
```

Compiles a pattern with the given options. Inline flags in the
pattern (`(?i)`, `(?m)`, …) apply within their scope in
addition to the options.

### `compileBytes`

```haskell
compileBytes :: Options -> ByteString -> Either Error Regex
```

Compiles a pattern given as UTF-8 bytes. Invalid UTF-8 fails
with `InvalidUtf8` carrying the byte offset of the first
invalid sequence.

### `patternText`

```haskell
patternText :: Regex -> Text
```

The pattern text the `Regex` was compiled from.

### `groupCount`

```haskell
groupCount :: Regex -> Int
```

The number of capture groups, excluding group 0 (the whole
match).

### `groupNames`

```haskell
groupNames :: Regex -> [Maybe Text]
```

Group names in group order, including group 0, whose name is
`Nothing`. The list has length `groupCount re + 1`.

## Matching

### `Match`

```haskell
data Match = Match
  { matchSpan       :: Span
  , matchCharSpan   :: (Int, Int)
  , matchGroups     :: Vector (Maybe Span)
  , matchCharGroups :: Vector (Maybe (Int, Int))
  , matchText       :: Text
  , matchGroupNames :: Vector (Maybe Text)
  , matchInput      :: Text
  , matchInputBytes :: ByteString
  }
```

| Field | Semantics |
|---|---|
| `matchSpan` | Byte span of the whole match. |
| `matchCharSpan` | Code-point span of the whole match. |
| `matchGroups` | Byte spans of capture groups; index 0 is the whole match. `Nothing` marks a group that did not participate. |
| `matchCharGroups` | Code-point spans of capture groups, same indexing. |
| `matchText` | The matched text. |
| `matchGroupNames` | Group names in group order, as in `groupNames`. |
| `matchInput` | The text that was searched. |
| `matchInputBytes` | The UTF-8 encoding of `matchInput`, from which group texts are sliced. |

### `Span`

```haskell
data Span = Span { spanStart :: Int, spanEnd :: Int }
```

A half-open span `[spanStart, spanEnd)`.

### `isMatch`

```haskell
isMatch :: Regex -> Text -> Bool
```

Whether a match exists anywhere in the text.

### `find`

```haskell
find :: Regex -> Text -> Maybe Match
```

The leftmost-first match in the text, or `Nothing`.

```haskell
>>> let Right re = compile "(?<user>[a-z]+)@(\\w+)"
>>> fmap matchText (find re "mail bob@example now")
Just "bob@example"
>>> fmap matchSpan (find re "mail bob@example now")
Just (Span {spanStart = 5, spanEnd = 16})
```

### `captures`

```haskell
captures :: Regex -> Text -> Maybe Match
```

Identical to `find`.

### `findAll`

```haskell
findAll :: Regex -> Text -> [Match]
```

All non-overlapping matches, left to right. The list is lazy:
matches are produced as demanded. After an empty match, the
search advances by one code point. An empty match whose end
equals the end of the preceding match is not reported; the
search advances by one code point instead.

```haskell
>>> let Right re = compile "[a-z][0-9]"
>>> map matchText (findAll re "a1 b2 c")
["a1","b2"]
```

### `findAll'`

```haskell
findAll' :: Regex -> Text -> Vector Match
```

All non-overlapping matches, computed strictly. The matches
are the same as `findAll`.

### `fullMatch`

```haskell
fullMatch :: Regex -> Text -> Maybe Match
```

Matches the whole text: succeeds only if a match spans the
entire input. Captures are leftmost-first among whole-text
matches.

### `matchAt`

```haskell
matchAt :: Regex -> Text -> Int -> Maybe Match
```

Matches anchored at a byte offset: the match must begin
exactly at the offset. The offset must lie on a code-point
boundary; otherwise the result is `Nothing`.

### `findBytes`

```haskell
findBytes :: Regex -> ByteString -> Either Error (Maybe Match)
```

Searches UTF-8 bytes. Invalid UTF-8 is `Left (InvalidUtf8
offset)`; otherwise the result is the leftmost-first match as
in `find`.

### Group projections

```haskell
groupSpan      :: Match -> Int -> Maybe Span
groupCharSpan  :: Match -> Int -> Maybe (Int, Int)
groupText      :: Match -> Int -> Maybe Text
namedGroup     :: Match -> Text -> Maybe Span
namedGroupText :: Match -> Text -> Maybe Text
```

`groupSpan m i` is the byte span of group `i`, or `Nothing`
when the group did not participate or `i` is out of range.
`groupCharSpan` and `groupText` are the code-point span and
the matched text of the same group. `namedGroup m name` is
the span of the first group named `name` that participated
in the match; `namedGroupText` is its text.

```haskell
>>> let Right re = compile "(?<user>[a-z]+)@(\\w+)"
>>> find re "mail bob@example now" >>= \m -> namedGroupText m "user"
Just "bob"
```

## Replacement and splitting

### `replace`

```haskell
replace :: Regex -> Text -> Text -> Text
```

`replace re template input` replaces every match of `re` in
`input` using `template`. Template references: `$1`, `$2`, …
for numbered groups, `${name}` for named groups, `$0` for
the whole match, and `$$` for a literal `$`. A reference to
an unknown group expands to the empty string; use
`replaceChecked` to make unknown references errors.

```haskell
>>> let Right re = compile "(a+)(b+)"
>>> replace re "$2$1" "aabb"
"bbaa"
```

### `replaceChecked`

```haskell
replaceChecked :: Regex -> Text -> Text -> Either Error Text
```

As `replace`, except that a template reference to an unknown
group fails with `InvalidTemplate`.

### `replaceWith`

```haskell
replaceWith :: Regex -> (Match -> Text) -> Text -> Text
```

Replaces every match with the result of applying the function
to that match.

### `split`

```haskell
split :: Regex -> Text -> [Text]
```

Splits the text at every match. Pieces are the substrings
between matches, in order.

### `splitWith`

```haskell
splitWith :: SplitOptions -> Regex -> Text -> [Text]
```

Splits with options:

```haskell
data SplitOptions = SplitOptions
  { soLimit           :: Maybe Int
  , soIncludeCaptures :: Bool
  }
```

| Field | Default | Semantics |
|---|---|---|
| `soLimit` | `Nothing` | Maximum number of pieces to return; the final piece holds the unsplit remainder. |
| `soIncludeCaptures` | `False` | When `True`, capture-group texts of each match are inserted between pieces (non-participating groups contribute the empty string). |

`defaultSplitOptions :: SplitOptions` is the default record
above; `split` is `splitWith defaultSplitOptions`.

## Errors

### `Error`

```haskell
data Error
  = ParseError      { eSpan :: Span, eKind :: ParseErrorKind }
  | ProgramTooLarge { eCap :: Int, eEstimated :: Int, eSpan :: Span }
  | Unsupported     { eSpan :: Span, eFeature :: Text, eHint :: Text }
  | InvalidUtf8     { eOffset :: Int }
  | InvalidTemplate { eSpan :: Span, eMessage :: Text }
```

| Constructor | Meaning |
|---|---|
| `ParseError` | A syntax error at `eSpan` (a byte span into the pattern), classified by `eKind`. |
| `ProgramTooLarge` | The estimated program size `eEstimated` exceeds the cap `eCap` (`optMaxProgramSize`); `eSpan` locates the subpattern responsible where identifiable. |
| `Unsupported` | A construct outside the supported syntax (backreference, lookaround, atomic group, conditional). `eFeature` names the construct; `eHint` names a supported alternative where one exists. |
| `InvalidUtf8` | Invalid UTF-8 in a `ByteString` input, at byte offset `eOffset`. |
| `InvalidTemplate` | A defective replacement template (from `replaceChecked`); `eSpan` locates the reference in the template. |

### `ParseErrorKind`

```haskell
data ParseErrorKind
  = UnclosedClass
  | UnclosedGroup
  | UnclosedCountedRepetition
  | BadRepeat Text
  | RepeatCountTooLarge Int
  | RepetitionMissingExpression
  | BadEscape Text
  | BadProperty Text
  | UnicodeNotAllowed
  | BadFlag Char
  | InvalidRange Text
  | InvalidGroupName Text
  | DuplicateGroupName Text
  | NestingTooDeep
  | UnexpectedEnd
  | UnexpectedChar Char
```

### `renderError`

```haskell
renderError :: Text -> Error -> Text
```

Renders an error against the pattern it came from: a one-line
description, the pattern, and a caret underline at the error
span.

```haskell
>>> either (T.lines . renderError "a[") (const []) (compile "a[")
["unclosed character class","    a[","      ^"]
```

### `errorMessage`

```haskell
errorMessage :: Error -> Text
```

The one-line description of an error, without the caret
rendering.

## Information

### `unicodeVersion`

```haskell
unicodeVersion :: String
```

The Unicode version of the property tables: `"16.0.0"`.

### `caseFoldText`

```haskell
caseFoldText :: Text -> Text
```

Full case folding of a text (the caseless form of UAX #21):
the concatenation of the full foldings (CaseFolding.txt
status C and F) of its code points. This is the case
conversion of UTS #18 RL2.4: two texts are caselessly equal
exactly when their foldings are canonically equivalent.

```haskell
>>> caseFoldText "Straße"
"strasse"
```

### `graphemeClusters`

```haskell
graphemeClusters :: Text -> [Text]
```

Splits a text into extended grapheme clusters (UAX #29).

```haskell
>>> graphemeClusters "a\x0301\&b"
["a\769","b"]
```

## Pattern syntax

The pattern language is the RE2 / Rust `regex` syntax class:
the class of constructs compatible with the $O(mn)$ bound.
Backreferences and lookaround are excluded by construction
and rejected with `Unsupported` errors naming the construct
and its position.

| Feature | Syntax |
|---|---|
| Literals | any character except metacharacters; `\` + punctuation |
| Dot | `.` — any code point except `\n` (and except `\r` under `optCRLF`); any code point with `s`; one grapheme cluster in grapheme mode |
| Classes | `[xyz]`, `[^xyz]`, ranges, nesting, set operations `&&` (intersection), `--` (difference), `~~` (symmetric difference) |
| Perl classes | `\d \D \s \S \w \W` (Unicode definitions by default; ASCII with `optUnicode = False`) |
| POSIX classes | `[[:alpha:]]`, `[[:^digit:]]`, … — ASCII definitions in every mode |
| Unicode classes | `\p{L}`, `\p{Greek}`, `\p{gc=Lu}`, `\p{scx:Greek}`, `\p{age:3.0}`, `\p{InBasic_Latin}`, `\P{...}`; loose name matching and value wildcards (`\p{gc=L*}`) |
| String literals in classes | `[\q{ab}]` (UTS #18 RL2.3) |
| Alternation | `x\|y` (prefer `x`) |
| Quantifiers | `* + ? {n} {n,} {n,m}`, lazy forms `*? +? ?? {n,m}?` |
| Groups | `(re)`, `(?:re)`, `(?<name>re)`, `(?P<name>re)` |
| Anchors | `^ $ \A \z \b \B \b{start} \b{end} \b{start-half} \b{end-half}` |
| Flags | `i m s x U u R`; `(?flags)`, `(?flags:re)`, `(?flags-flags:re)` |
| Escapes | `\n \r \t \f \v \a`, `\xHH`, `\x{...}`, `\u{...}`, `\uHHHH`, `\UHHHHHHHH`, `\Q...\E` |

Requirements and limits:

- Repetition bounds are at most 1000000; a larger bound is
  `RepeatCountTooLarge`. The compiled program is at most
  `optMaxProgramSize` instructions; the size estimate is
  computed with saturating arithmetic before emission, so
  `(a{1000}){1000}` under a small cap is a compile error, not
  an allocation.
- Group and class nesting is at most 128 deep
  (`NestingTooDeep`).
- Backreferences, lookaround, atomic groups, and
  conditionals are `Unsupported` errors. `\Z` is rejected;
  use `\z`.
- `$` without `m` matches only at the end of the text; it
  does not match before a final newline.
- `\w` is Alphabetic ∪ M ∪ Nd ∪ Pc ∪ Join_Control (UTS #18),
  so `\w+` matches `a` + U+200C + `b` as one word. `\b` is a
  transition between a `\w` code point and a non-`\w` code
  point (or a text edge).
- Bracket POSIX classes (`[[:alpha:]]` and kin) use ASCII
  definitions in every mode, matching RE2 and Rust `regex`:
  `[[:alpha:]]` does not match `é`, `[[:digit:]]` does not
  match `٢` (U+0662), and `[[:^digit:]]` does match it.
- A property name that does not resolve is a compile error
  (`BadProperty`), never an empty class.

### Compatibility with Rust `regex`

Parser coverage was audited construct-by-construct against
Rust `regex` 1.13.2 (119 constructs). 113 constructs agree:
both engines accept with the same meaning, or both reject
(backreferences, lookaround, atomic groups, conditionals,
comments). The remaining six constructs are accepted here
and rejected by Rust; each is an intentional divergence:

| Construct | This library | Rust `regex` 1.13.2 |
|---|---|---|
| `[\q{ab}]` string literals in classes | accepted (UTS #18 RL2.3) | rejected |
| `\p{InBasic_Latin}`, `\p{blk=Basic_Latin}` block properties | accepted | rejected |
| `\p{gc=L*}` value wildcards | accepted (UTS #18 RL2.6) | rejected |
| `\p{unknown}` | accepted: resolves to Script=Unknown (UCD value Zzzz, unassigned code points) | rejected (bare form) |
| `\Q...\E` literal quoting | accepted | rejected |

## Caseless and canonical semantics

This section states the matching semantics of
`optFullCaseFolding`, `optCanonicalEquivalence`, and
`optGraphemeClusters` precisely. All three are compile-time
options; the $O(mn)$ bound and the span conventions of
[Conventions](#conventions) hold in every mode.

### Caseless matching (UAX #21)

With `optFullCaseFolding = True` (the default), caseless
matching is UAX #21 caseless matching with full folding: a
caseless atom matches a text segment exactly when the full
folding of the segment equals the full folding of the atom's
matched text. In particular `(?i)ss` matches `ß`, `(?i)ß`
matches `ss`, `(?i)strasse` matches `straße`, and `(?i)k`
matches `K` (U+212A). Turkic mappings (CaseFolding.txt
status T) are not applied: `(?i)i` does not match `ı`
(U+0131), and `İ` (U+0130) folds to `i` + U+0307.

With `optFullCaseFolding = False`, caseless matching uses
simple case folding (status C and S): each code point matches
code points with the same simple fold, and no expansion
occurs (`(?i)ss` does not match `ß`).

Character classes under caseless matching:

- A class matches a multi-code-point segment (such as `ss`
  for `[ß]`) only through its *positive* members: segment
  targets are built from members present before negation,
  intersection, difference, or symmetric difference is
  applied. `[^ſ]` matches `ß` (a single code point whose fold
  differs from `ſ`) and does not match `ss`.
- Within a class atom, single-code-point matches take
  priority over multi-code-point segment matches: `[Sẞ]`
  matches `ſ` followed by `s` as two atoms' worth of text in
  one atom only if no single-code-point reading applies; the
  single-code-point reading is preferred, as in other
  full-folding engines.

### Canonical equivalence

With `optCanonicalEquivalence = True` (the default), pattern
and text are matched up to canonical equivalence: both are
compared through their canonical decompositions with
combining marks in canonical order. `å` matches `a` + U+030A
and vice versa; `é` matches `e` + U+0301. Compatibility
equivalence is not applied: `ﬁ` (U+FB01) does not match `fi`
by canonical equivalence (it matches under caseless full
folding, where its fold is `fi`).

The text stream places the combining marks of each
normalization segment in canonical order, so canonically
equivalent texts produce identical match results. Pattern
atoms consume canonical-order prefixes of segments, and
atom boundaries are composition boundaries for canonical
equivalence as they are for caseless matching: within one
literal run, marks match as a multiset (`a\u0301\u0323`
matches `a` + U+0323 + U+0301), but a fragment that is not
a canonical-order prefix of the text segment does not
match (`o\u0302\u0323*` does not match `o` + U+0323 +
U+0302, because the fragment `o` + U+0302 is not a
canonical-order prefix of that segment; `o\u0323\u0302*`
does).

Boundary rules in canonical mode:

- A match begins and ends at a canonical boundary: it
  never splits a starter from its combining marks. `a`
  does not match the `a` of `a` + U+0301, because the
  match would end inside the segment; `a\u0301` matches
  the whole segment.
- Capture-group boundaries align to original boundaries:
  no original code point is split by a capture boundary.
  A capture may end inside a combining sequence at an
  original boundary: `(a)\u0301` on `a` + U+0301 captures
  `(0,1)` in code points.
- `.` matches one canonical unit: a base character together
  with the combining marks that canonically belong to it
  (Hangul syllables decompose to jamo and match as one
  unit; a bare V jamo does not chain to a following T).
- Spans are always reported in the original text, in byte
  and code-point offsets, exactly; no span is approximated.
  The span of a match or capture is the range of original
  code points its stream interval covers.

### Grapheme-cluster mode

With `optGraphemeClusters = True`, matches begin and end on
extended grapheme cluster boundaries (UAX #29), and `.`
matches one whole cluster. Capture boundaries likewise fall
on cluster boundaries. Grapheme mode composes with caseless
and canonical matching.

### UTS #18 conformance

| Requirement | Status | Mechanism |
|---|---|---|
| RL2.1 Canonical equivalence | Supported (default on) | Canonical decomposition streams for pattern and text; exact span mapping to the original text. Disable with `optCanonicalEquivalence = False`. |
| RL2.2 Extended grapheme clusters | Supported (opt-in) | `optGraphemeClusters`; segmentation per UAX #29, verified against GraphemeBreakTest. |
| RL2.3 Default word boundaries | Supported | `\b`/`\B` and `\b{start}`, `\b{end}`, `\b{start-half}`, `\b{end-half}` over the UTS #18 word-character definition. Word-boundary *segmentation* (UAX #29 WB rules) is exposed through the segmentation tables used by grapheme mode; `\b` itself is the word/non-word transition, as in RE2 and Rust `regex`. |
| RL2.4 Default caseless matching | Supported (default on) | Full case folding (status C and F) per UAX #21; `caseFoldText` is the RL2.4 case conversion. Turkic (status T) mappings are excluded, as RL2.4 specifies the default (non-Turkic) fold. |
| RL2.5 Default loose matches | Supported | Property names and values match loosely (case, whitespace, underscores, hyphens ignored); character names resolve under loose matching. |
| RL2.6 Wildcards in property values | Supported | `\p{gc=L*}` and kin. |
| RL2.7 Full properties | Supported for the generated UCD property set | Enumerated, binary, and numeric properties resolve from tables generated from the Unicode 16.0.0 Character Database; blocks via the `In` prefix or `blk=`; `Age` with at-most semantics. A name outside the tables is a `BadProperty` error. |
| RL2.8 Unicode word boundaries | Partial | `\b` follows the UTS #18 word-character definition (see RL2.3). Boundary assertions defined by UAX #29 word segmentation are not exposed as pattern syntax. |

Level 1 (basic Unicode support) requirements — Unicode
character classes, properties, scripts, blocks, loose name
matching, and the `\w` definition — are supported as stated
in [Pattern syntax](#pattern-syntax).

## Unicode data

Unicode version 16.0.0. Property, folding, decomposition, and
segmentation tables are generated from the Unicode Character
Database by `scripts/gen_unicode.py` and checked in; Hackage
builds do not run the generator. Regeneration:

```
python3 scripts/fetch_ucd.py
python3 scripts/gen_unicode.py
```

## Complexity

Matching is $O(mn)$ time and $O(m)$ space in the worst case,
including patterns such as `(a+)+$` on non-matching input.
The test suite asserts a thread-step bound of $2(n+1)m$ on
adversarial patterns at $n = 10^4$ and $n = 10^5$, including
fold-expansion adversaries in caseless mode. Measured
throughput is in [performance.md](../performance.md).

## Verification

Correctness is established against independent oracles:

- Rust `regex` 1.13.2 as a differential oracle over
  grammar-generated patterns and texts, compared on match
  spans and all capture spans in byte and code-point offsets
  (`test/Differential.hs`, `cabal run differential`).
- Python `regex` with FULLCASE as the oracle for full-folding
  caseless matching, plus exhaustive checks of every
  CaseFolding.txt F mapping.
- An independent reference matcher over canonical
  decompositions for canonical-equivalence matching,
  including span equality.
- The official Unicode test suites: NormalizationTest,
  GraphemeBreakTest, WordBreakTest, SentenceBreakTest.
- QuickCheck properties for the algebraic laws of the
  internal range algebra, span mapping, fold idempotence,
  DFA/NFA agreement, and the step-bound invariant; parser and
  VM fuzzing; an adversarial hostile-pattern suite asserting
  the linear step bound.

Results for each release are recorded in
[performance.md](../performance.md) and the
[CHANGELOG](../CHANGELOG.md).
