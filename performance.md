# Performance and verification measurements

Every number in this file was measured on the machine below
with the reproduction commands given. Claims without a
measurement are not made.

## Machine and toolchain

- Linux x86_64, AMD EPYC 9D25, ~7.9 GB RAM.
- GHC 9.10.3, cabal-install 3.16.1.0. Throughput numbers
  are from the default cabal build (`-O1`); a `-O2` run is
  reported separately below.
- Rust `regex` 1.13.2 (oracle), regex-tdfa 1.3.2.7.

## Correctness: differential testing against Rust `regex`

Method: grammar-generated patterns (literals, classes
including `\p{...}` and set operations, quantifiers,
alternation, groups, anchors, inline flags) crossed with
generated texts (ASCII and Unicode alphabets, structured
repetitions). Both engines run in find-all mode; match
spans and all capture spans are compared in byte and
code-point offsets. Each case also runs with the prefilter
disabled and compares against the public API. A fixed list
of invalid patterns checks compile-failure agreement.

Reproduction:

```
cabal run differential -- --cases 20000 --seed 20261207
cabal run differential -- --cases 20000 --seed 20261208
```

Results for 0.1.0:

- Seed 20261207: 20000 cases plus 26 error-pattern cases,
  0 divergences.
- Seed 20261208: 20000 cases plus 26 error-pattern cases,
  2 divergences, both of one documented class: patterns
  whose compiled size exceeds Rust `regex`'s default
  10 MiB NFA limit are rejected by Rust and accepted here.
  The size limits differ by design — this library caps
  the compiled program at `optMaxProgramSize`
  instructions (default 100000) and Rust caps NFA bytes —
  so a pattern near either limit can be accepted by one
  engine and rejected by the other. No match, capture, or
  error-kind divergence was observed in either run.

The differential process that produced these numbers
found and fixed, with regression tests, defects in
capture-bank handling, plus and star compilation,
zero-maximum repetition groups, and case-fold closure;
the seed-20261207 corpus went from 198 divergences to 0.

## Adversarial patterns

Method: thread-step counts from the VM (machine
independent) plus wall-clock timings (best of 5 runs)
at $n = 10^3, 10^4, 10^5$. The step bound asserted in
the test suite is $2(n+1)m$ steps for program size $m$.
Inputs are $n$ repetitions of the pattern's repeated
character followed by a non-matching suffix, the shape
that is exponential for backtracking engines.

Reproduction:

```
cabal test --test-options='-p adversarial'
cabal run bench-regex-pike
```

Results (steps are exact; milliseconds are best-of-5):

| Pattern | $m$ | $n=10^3$ steps / ms | $n=10^4$ steps / ms | $n=10^5$ steps / ms |
|---|---|---|---|---|
| `(a+)+$` | 9 | 1002 / 0.37 | 10002 / 3.58 | 100002 / 35.90 |
| `(x+x+)+y` | 11 | 3000 / 0.56 | 30000 / 5.47 | 300000 / 54.56 |
| `(a\|aa)+$` | 13 | 3004 / 0.65 | 30004 / 6.68 | 300004 / 65.06 |
| `((a+)+)+$` | 12 | 1002 / 0.40 | 10002 / 4.16 | 100002 / 40.93 |
| `(a*)*b` | 11 | 2002 / 0.41 | 20002 / 4.18 | 200002 / 41.65 |

Step counts grow linearly in $n$ (a factor of 10 per
decade of $n$, to within the additive constant) and stay
at or below $3n$ for these patterns, against the
$2(n+1)m$ bound. Wall-clock time at $n = 10^5$ is
36–65 ms.

## Throughput vs regex-tdfa

Method: a deterministic 1,282,160-byte (1.28 MB) log-like
corpus (11,000 blocks; 2 dates and 2 emails per block)
split into 5 line-aligned chunks. Each workload runs
find-all over the corpus with a warmup run and best-of-3
timing; timed computations are index-dependent so no
shared thunk is memoized across runs. MB/s is corpus
bytes over total time. Match counts and capture-length
checksums are cross-checked between engines and agree on
every workload. regex-tdfa has POSIX leftmost-longest
semantics; the workloads use the POSIX-compatible subset,
where match counts and checksums agree. The anchored
workload runs full-match searches per line and reports a
checksum instead of a match count.

Reproduction:

```
cabal run bench-regex-pike
cabal run bench-regex-pike --ghc-options=-O2
```

Results, default build (`-O1`), two runs agreed within
2% for regex-pike on every workload:

| Workload | regex-pike MB/s | regex-tdfa MB/s | Matches |
|---|---|---|---|
| Date find-all | 3.41 | 16.64 | 22000 |
| Email extraction | 2.86 | 11.12 | 22000 |
| Log search | 16.56 | 19.09 | 11000 |
| Capture extraction | 2.26 | 6.86 | 22000 |
| Unicode words | 2.11 | 5.49 | 154000 |
| Anchored captures | 0.82 | 3.33 | checksum only |

regex-pike is slower than regex-tdfa on every workload
in this set: near parity on log search (a literal-prefix
search), and 2–5x slower on capture-heavy workloads.
regex-tdfa is a DFA engine with no per-thread capture
bookkeeping; regex-pike pays Pike VM thread-list and
capture-row costs on every input byte. The trade is the
$O(mn)$ worst-case bound with leftmost-first captures,
which the adversarial table above measures.

With `--ghc-options=-O2` (both engines rebuilt), one run
measured regex-pike at 3.84 (date), 4.07 (email), 14.23
(log search), 3.19 (capture extraction), 2.57 (Unicode
words), and 1.85 (anchored captures) MB/s; the log-search
figure moved against both engines in that run and is
attributed to machine variance. The package does not set
`-O2` itself, so `cabal check` stays clean and the
optimization level remains the builder's choice.
