# Performance measurements

Every number in this file was measured on the machine below
with the reproduction commands given. Claims without a
measurement are not made.

## Machine and toolchain

- Linux x86_64, AMD EPYC 9D25, ~7.9 GB RAM, 1.5 shared CPUs.
- GHC 9.10.3, cabal-install 3.16.1.0, default cabal build
  (`-O1`).
- regex-tdfa 1.3.2.7 (throughput comparison).
- Wall-clock numbers are criterion estimates
  (`--time-limit 30`); thread-step counts are exact VM
  counters and are machine-independent. The shared-CPU
  machine inflates wall-clock variance; ratios against
  regex-tdfa measured in the same run are the reliable
  comparison.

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
| `(a+)+$` | 15 | 2002 | 20002 | 200002 | 1.76 |
| `(x+x+)+y` | 21 | 4999 | 49999 | 499999 | 1.67 |
| `(a\|aa)+$` | 27 | 5003 | 50003 | 500003 | 2.31 |
| `((a+)+)+$` | 20 | 2002 | 20002 | 200002 | 4.18 |
| `(a*)*b` | 20 | 2002 | 20002 | 200002 | 4.60 |
| `(?i)(ß\|ss)+$` | 28 | 6002 | 60002 | 600002 | 4.86 ($n=5\cdot10^3$) |
| `[^a]+$` | 219 | 7005 | 70005 | 700005 | 32.57 ($n=5\cdot10^3$) |

Step counts grow linearly in $n$ (a factor of 10 per
decade of $n$, to within the additive constant) and stay
at or below $7n$ for these patterns, against the
$2(n'+1)m$ bound. `(a+)+$` at $n = 10^5$ takes 40.28 ms.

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

| Workload | regex-pike MB/s | regex-tdfa MB/s | Slowdown | Matches |
|---|---|---|---|---|
| Date find-all | 3.48 | 8.50 | 2.44x | 22000 |
| Email extraction | 1.20 | 6.99 | 5.83x | 22000 |
| Log search | 9.84 | 16.03 | 1.63x | 11000 |
| Capture extraction | 2.19 | 4.30 | 1.97x | 22000 |
| Unicode words | 0.60 | 2.71 | 4.52x | 154000 |

Anchored captures: regex-pike 4.584 s, regex-tdfa
0.583 s over 22,000 lines.

regex-pike is slower than regex-tdfa on every workload in
this set, by 1.6–5.8x on find-all workloads. regex-tdfa is
a DFA engine with no per-thread capture bookkeeping and no
canonical or caseless stream; regex-pike pays Pike VM
thread-list and capture-row costs, plus stream
construction, on every input byte, and its DFA layer only
accelerates the search phase. The trade is the $O(mn)$
worst-case bound with leftmost-first captures, full case
folding, and canonical-equivalence matching, which the
adversarial table above measures.

## Caseless and canonical workloads

Method: find-all over 2,000 repetitions of a fixed
sentence, criterion estimates.

| Workload | Text | Time |
|---|---|---|
| `(?i)strasse` | 2,000 × `Die Straße ist lang. ` | 138.2 ms |
| `é` | 2,000 × `café résumé naïve ` | 261.5 ms |
| `(?i)[^a]+` | 2,000 × `Die Straße ist lang. ` | 266.0 ms |

## Compilation

Method: criterion estimates of `compile` (program
construction including the DFA environment), default
options (canonical equivalence and full case folding on).

| Pattern | Time |
|---|---|
| `\d{4}-\d{2}-\d{2}` | 626 µs |
| `(?i)strasse` | 486 µs |
| `(?i)[^a]` | 65.5 ms |
| `\p{L}+` | 417 ms |
| `[^a]` | 266 ms |
| `\p{ccc=230}` | 415 µs |
| twenty `\p{ccc=N}` classes | 3.88 ms |

Unicode and complement classes compile to segment
automata with tens of thousands of instructions under
canonical equivalence (each decomposable member needs
segment matching), which is the cost the `\p{L}+` and
`[^a]` rows measure. With `optCanonicalEquivalence = False` the same
classes compile in under a millisecond.
