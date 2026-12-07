# Changelog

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
