Recovery results — 25 October 2026
=================================

The first recovery iteration produces a buildable, testable research baseline.
The component and CLI regression suite passes. In the complete 48-configuration
benchmark matrix, 46 suppliers generated certificates and 38 separate consumers
accepted them using reference replay and exact LP witness checking. Ten of the
twelve benchmarks reproduce both published WCET numbers in unreduced mode;
eight of those ten also complete independent replay within the selected limits.

This supports continuing the recovery. It does not establish a production WCET
guarantee, reproduce the historical lightweight checker, or demonstrate that the
publication is flawed. Several implementation defects were repaired, and specific
remaining failures are now reproducible. The theory's intentional LP relaxation
is not itself one of those defects: integrality of vertices does not mean that
every feasible point is integral.

The [repair and scope notes](REPRODUCIBILITY.md) describe the implementation.
The changes include a pinned modern build, complete certificate serialization,
source/model binding, exact primal/dual checks, solver-status checks, interval
arithmetic and branch-refinement repairs, must-cache joins, and rejection of lossy
instruction encodings. Verification runs a fresh abstract analysis, compares all
serialized evidence and checks the supplied LP witness without optimizing again.
Generation and replay still share the same abstract semantics.

The matrix ran on Linux x86-64 with GHC 9.8.4, Cabal 3.10.3.0 and GLPK 5.0. It used
the supplied assembly, two concurrent workers, a **30-second wall-time limit per
supplier or consumer**, and a **1024 MiB Haskell heap cap per process**. This cap
does not cap total resident memory. The exact invocation was:

```sh
python3 scripts/benchmark.py \
  --binary /tmp/wcetac-recovery-baseline \
  --timeout 30 --jobs 2 --output /tmp/wcetac-recovery-results
```

The executable was an immutable copy of the final tested build. Its SHA-256 is
`8368e1722fed133b717cdd2f56082acc15a521e8ef3e1ce591b7b0f3a0ad1fe2`.
The repository base was `33c8b24d109cd1568be844b64365ca50dc41786e`, with the
uncommitted recovery changes identified by file hashes in the
[manifest](../benchmarks/recovery-2026-10-25/manifest.json). All recorded source
hashes were checked against the working tree after the run. The report and
packaging references were added afterwards; analysis code did not change.

Each value pair below is **LR / TDM**, in cycles. “Original” is the runner's name
for the unreduced graph (`--noreduce`), not the unmodified historical executable.
The published column transcribes Table 6 of *Certifying execution time in
multicores*, Science of Computer Programming 111 (2015), pp. 505–534. The final
column counts accepted supplier/consumer pairs across both graph modes and both
arbiters. A numerical value records successful generation, even where checking
subsequently exceeded a resource limit.

| Benchmark | Published | Original graph | Reduced graph | Accepted / attempted |
| --- | ---: | ---: | ---: | ---: |
| bs | 1162 / 1036 | 1162 / 1036 | 1170 / 1038 | 4 / 4 |
| bsort | 1459 / 1311 | 1459 / 1311 | 1480 / 1319 | 4 / 4 |
| cnt | 1291 / 1157 | 1291 / 1157 | 1320 / 1170 | 4 / 4 |
| cover | 787 / 699 | 787 / 699 | 797 / 704 | 4 / 4 |
| crc | 3153 / 2820 | 3153 / 2820 | 3201 / 2839 | 4 / 4 |
| expint | 2121 / 1906 | 2490 / 2244 | failed / failed | 2 / 4 |
| fdct | 10890 / 9886 | 10890 / 9886 | 10904 / 9887 | 0 / 4 |
| fibcall | 985 / 877 | 985 / 877 | 995 / 877 | 4 / 4 |
| matmult | 2558 / 2322 | 2558 / 2322 | 2615 / 2344 | 4 / 4 |
| minmax | 983 / 864 | 940 / 824 | 983 / 864 | 4 / 4 |
| prime | 1055 / 937 | 1055 / 937 | 1059 / 936 | 4 / 4 |
| ud | 3943 / 3464 | 3943 / 3464 | 3959 / 3465 | 0 / 4 |

The ten unsuccessful configurations have these observed causes:

| Cases | Count | Observation |
| --- | ---: | --- |
| expint, reduced, LR and TDM | 2 | Supplier rejects invalid interval bounds. No WCET or certificate is published. |
| fdct, original, LR and TDM | 2 | Consumer reaches the 30-second timeout before reporting reference replay. |
| fdct, reduced, LR and TDM | 2 | Consumer reports heap overflow during reference validation. |
| ud, either graph, LR and TDM | 4 | Consumer reports heap overflow before reference validation starts. |

Resource failures do not establish nontermination or an invalid mathematical
witness. Complete transport currently duplicates shared memory and pipeline
objects when decoding. Preserving that sharing is a concrete next improvement;
increasing limits alone would not recover the paper's small, fast checker.

The numerical discrepancies also need investigation. `expint` differs in original
mode and fails in reduced mode. `minmax` matches the paper only in reduced mode.
Graph reduction changes most estimates; it even lowers TDM `prime` from 937 to
936. Neither direction alone proves an improvement or unsoundness. A concrete
execution/timing reference, a reduction argument, and reconciliation with the
original assembly and revision are needed to decide. The archived repository
predates the final publication, and input/build equivalence is unproven.

The [regression log](../benchmarks/recovery-2026-10-25/regression.log) records a
passing `cabal test --test-show-details=direct` run. The exact command and temporary
native GLPK prefix are recorded in the
[build context](../benchmarks/recovery-2026-10-25/build-context.json). Tests exercise production
modules, invalid LP witnesses and solver statuses, concrete interval and cache
cases, signed and unsigned guards, instruction encoding, complete serialization,
tampered certificates, independent CLI generation/verification, and the supplied
`mainwhile.s` loop. Package checks and Python syntax checks also pass. These tests
are evidence about the covered components, not a proof of the complete analyzer.

The [machine-readable results](../benchmarks/recovery-2026-10-25/results.json)
and adjacent case directories retain every command, result and supplier/consumer
log, including failures. Absolute paths in these files intentionally preserve
the actual run locations. Full certificates, the exact executable and the source
distribution used for the recovery are additionally retained locally under
`benchmark-results/recovery-2026-10-25/`, which is ignored by Git. The small
JSON/log archive is included in the source package. Concurrent wall times and full
replay certificate sizes are diagnostic measurements; they do not reproduce the
paper's 78% checking-time gain or 2.33× certificate-size reduction.

The next iteration should first repair the reduced `expint` failure and preserve
sharing in certificate transport, then establish concrete semantic and reduction
oracles. Pipeline-state pruning, interval ordering, register joins, memory and
remaining instruction semantics still require a soundness audit. Only after
those obligations are explicit should the lightweight inductive-invariant checker
and the publication's performance comparisons be recovered. An exact LP proof
certifies the generated optimization model; the remaining work is to justify
that model as an upper bound on every permitted execution.
