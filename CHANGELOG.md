# Changelog

## 0.2.0 — 2026-12-09

- UAX #21 caseless matching with full case folding
  (`optFullCaseFolding`, default on): `(?i)strasse` matches
  `straße`, `(?i)ß` matches `ss`. Character classes match
  multi-code-point segments only through positive members;
  single-code-point matches take priority within a class
  atom. Turkic mappings are not applied.
- Canonical-equivalence-insensitive matching
  (`optCanonicalEquivalence`, default on): pattern and text
  match up to canonical equivalence with exact span mapping
  to the original text. Match boundaries align to canonical
  boundaries; capture boundaries align to original
  boundaries; atoms consume canonical-order segment
  prefixes.
- Grapheme-cluster mode (`optGraphemeClusters`): matches
  begin and end on extended grapheme cluster boundaries and
  dot matches one cluster.
- DFA search layer with Pike VM fallback; matching
  semantics are unchanged with the DFA on or off.
- New functions `caseFoldText` and `graphemeClusters`;
  new options `optFullCaseFolding`,
  `optCanonicalEquivalence`, `optGraphemeClusters`.
- Bracket POSIX classes (`[[:alpha:]]` and kin) use ASCII
  definitions in every mode, matching RE2 and Rust `regex`.
- Repetition bound raised from 1000 to 1000000; default
  program-size cap raised to 1000000 instructions.
- Benchmarks migrated to criterion; performance.md
  regenerated from criterion output.
- API reference moved to docs/api.md; README formalized.
- Fixed: the lazy marker after a counted repetition in
  x-mode (`(?x)a{3}?`) was parsed as an optional repetition
  when whitespace separated the count from the marker.
- Folded complement classes under canonical equivalence
  compile in tens of milliseconds instead of seconds.

## 0.1.0 — 2026-12-08

Initial release.

- Pike VM regular expression engine with $O(mn)$ worst-case
  matching time and leftmost-first capture semantics.
- RE2/Rust-`regex` syntax class: character classes with set
  operations, Unicode properties (`\p{...}`), named groups,
  inline flags `i m s x U u R`, counted repetitions with
  compile-time caps, `\Q...\E` quoting.
- Compile errors as values with spans, kinds, and hints;
  backreferences, lookaround, and atomic groups are rejected
  with named `Unsupported` errors.
- API: `compile`, `isMatch`, `find`, `findAll`, `fullMatch`,
  `matchAt`, `replace`, `replaceWith`, `split`, with match
  spans in byte and code-point offsets.
- Literal-prefix and first-byte prefilters for search
  workloads.
- Unicode 16.0.0 tables generated from the UCD and checked
  in.
