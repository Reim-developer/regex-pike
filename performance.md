# Performance and verification measurements

Every number in this file was measured on the machine below
with the reproduction commands given. Claims without a
measurement are not made.

## Machine and toolchain

- Linux x86_64, AMD EPYC 9D25, ~7.9 GB RAM, 1.5 shared CPUs.
- GHC 9.10.3, cabal-install 3.16.1.0, default cabal build
  (`-O1`).
- Rust `regex` 1.13.2 (differential oracle), Python `regex`
  (FULLCASE oracle), regex-tdfa 1.3.2.7 (throughput
  comparison).
- Wall-clock numbers are criterion estimates
  (`--time-limit 30`); thread-step counts are exact VM
  counters and are machine-independent.

## Correctness: differential testing

Method: grammar-generated patterns (literals, classes
including `\p{...}` and set operations, quantifiers,
alternation, groups, anchors, inline flags) crossed with
generated texts (ASCII and Unicode alphabets, structured
repetitions). Match spans and all capture spans are
compared in byte and code-point offsets. The Rust
differential also runs each case with the DFA layer on and
off and compares both against the oracle; a fixed list of
26 invalid patterns checks compile-failure agreement.

Reproduction:

```
cabal run differential -- --cases 20000 --seed 20261207
cabal run differential -- --cases 20000 --seed 20261208
cabal run differential -- --cases 20000 --seed 20261209
cabal run differential -- --cases 20000 --seed 777
cabal run differential -- --cases 20000 --seed 42
cabal run differential-fullcase -- --cases 80000 --seed 20261208
cabal run differential-canonical -- --cases 45000 --seed 20261208
```

Results for 0.2.0:

- Rust `regex` 1.13.2, 100,000 cases over five seeds plus
  26 error-pattern cases per seed: 0 divergences on seeds
  20261207, 777, and 42; 2 divergences on seed 20261208 and
  1 on seed 20261209, all of one documented class: patterns
  whose compiled size exceeds Rust `regex`'s default
  10 MiB NFA limit are rejected by Rust and accepted here.
  The size limits differ by design — this library caps the
  compiled program at `optMaxProgramSize` instructions
  (default 1,000,000) and Rust caps NFA bytes — so a
  pattern near either limit can be accepted by one engine
  and rejected by the other. No match, capture, or
  error-kind divergence was observed.
- Python `regex` FULLCASE differential (full case folding
  with `regex` as oracle): 80,000 generated cases plus 96
  edge cases, 58,224 skipped by the oracle harness, 21,872
  judged, 0 divergences; 24 capture-only deviations of the
  documented class where Python's empty-iteration capture
  semantics differ from leftmost-first Pike semantics
  (match spans agree). The exhaustive CaseFolding.txt
  full- and simple-mapping checks run in the test suite
  (`unicode data` group).
- Canonical-equivalence differential against the reference
  matcher in the test tree, including span equality
  against the original text: 45,000 generated cases plus
  100 edge cases, 17,568 skipped by the reference, 27,532
  judged, 0 divergences; 1 capture-priority deviation of
  the documented class (nested-repeat empty-iteration
  captures), verified against Rust `regex`, which agrees
  with this library's capture.
- Grapheme mode: the full UAX #29 GraphemeBreakTest file
  passes in the test suite (`grapheme clusters` group).
- Syntax audit against Rust `regex` 1.13.2: 119 constructs,
  113 in agreement, 6 intentional divergences where this
  library accepts and Rust rejects (`[\q{ab}]` string
  literals, `\p{InBasic_Latin}`, `\p{blk=Basic_Latin}`,
  `\p{gc=L*}` globs, `\p{unknown}`, `\Q...\E`). The table
  is in docs/api.md. Backreferences and lookaround are
  rejected with positioned errors by design.

## Adversarial patterns

Method: VM thread-step counts (machine-independent, from
`runVMCounted` in unanchored light search) at
$n = 10^3, 10^4, 10^5$, plus criterion wall-clock times for
`isMatch` at $n = 10^4$ (and $10^5$ for `(a+)+$`). The step
bound asserted in the test suite is $2(n'+1)m$ steps for a
stream of $n'$ code points and a program of $m$
instructions. Inputs are $n$ repetitions of the pattern's
repeated character followed by a non-matching suffix, the
shape that is exponential for backtracking engines; the
fold adversary repeats `s` against `(?i)(ß|ss)+$`, and the
complement adversary repeats `é` (two stream code points
each) against `[^a]+$`.

Reproduction:

```
cabal test --test-options='-p adversarial'
cabal run bench:regex-pike-bench -- --match prefix adversarial
```

Results (steps are exact; milliseconds are criterion
estimates):

| Pattern | $m$ | $n=10^3$ steps | $n=10^4$ steps | $n=10^5$ steps | $n=10^4$ ms |
|---|---|---|---|---|---|
| `(a+)+$` | 19 | 2002 | 20002 | 200002 | 3.66 |
| `(x+x+)+y` | 29 | 4999 | 49999 | 499999 | 3.87 |
| `(a\|aa)+$` | 27 | 5003 | 50003 | 500003 | 3.71 |
| `((a+)+)+$` | 24 | 2002 | 20002 | 200002 | 3.69 |
| `(a*)*b` | 25 | 3002 | 30002 | 300002 | 3.49 |
| `(?i)(ß\|ss)+$` | 28 | 6002 | 60002 | 600002 | 1.92 ($n=5\cdot10^3$) |
| `[^a]+$` | 26644 | 7005 | 70005 | 700005 | 15.06 ($n=5\cdot10^3$) |

Step counts grow linearly in $n$ (a factor of 10 per
decade of $n$, to within the additive constant) and stay
at or below $7n$ for these patterns, against the
$2(n'+1)m$ bound. `(a+)+$` at $n = 10^5$ takes 50.37 ms.

## Throughput vs regex-tdfa

Method: a deterministic 1,282,160-byte (1.28 MB) log-like
corpus (11,000 blocks; 2 dates and 2 emails per block).
Each workload runs find-all over the corpus under
criterion; MB/s is corpus bytes over the criterion time
estimate. regex-tdfa has POSIX leftmost-longest semantics;
the workloads use the POSIX-compatible subset, where match
counts agree. The anchored workload runs full-match
searches per line (22,000 lines) and reports time only.

Reproduction:

```
cabal run bench:regex-pike-bench -- --time-limit 30
```

Results, default build (`-O1`):

| Workload | regex-pike MB/s | regex-tdfa MB/s | Matches |
|---|---|---|---|
| Date find-all | 1.26 | 14.8 | 22000 |
| Email extraction | 1.04 | 10.1 | 22000 |
| Log search | 1.30 | 21.9 | 11000 |
| Capture extraction | 1.10 | 6.6 | 22000 |
| Unicode words | 0.36 | 4.8 | 154000 |

Anchored captures: regex-pike 2.434 s, regex-tdfa
0.398 s over 22,000 lines.

regex-pike is slower than regex-tdfa on every workload in
this set, by 6–17x. regex-tdfa is a DFA engine with no
per-thread capture bookkeeping and no canonical or
caseless stream; regex-pike pays Pike VM thread-list and
capture-row costs, plus stream construction, on every
input byte. The trade is the $O(mn)$ worst-case bound with
leftmost-first captures, full case folding, and
canonical-equivalence matching, which the adversarial
table and the differential results above measure.

## Caseless and canonical workloads

Method: find-all over 2,000 repetitions of a fixed
sentence, criterion estimates.

| Workload | Text | Time |
|---|---|---|
| `(?i)strasse` | 2,000 × `Die Straße ist lang. ` | 94.90 ms |
| `é` | 2,000 × `café résumé naïve ` | 117.1 ms |
| `(?i)[^a]+` | 2,000 × `Die Straße ist lang. ` | 124.1 ms |

## Compilation

Method: criterion estimates of `compile` (program
construction including the DFA environment), default
options (canonical equivalence and full case folding on).

| Pattern | Time |
|---|---|
| `\d{4}-\d{2}-\d{2}` | 478 µs |
| `(?i)strasse` | 320 µs |
| `(?i)[^a]` | 51.7 ms |
| `\p{L}+` | 373 ms |
| `[^a]` | 381 ms |

Unicode and complement classes compile to segment
automata with tens of thousands of instructions under
canonical equivalence (each decomposable member needs
segment matching), which is the cost the last two rows
measure. With `optCanonicalEquivalence = False` the same
classes compile in under a millisecond.
