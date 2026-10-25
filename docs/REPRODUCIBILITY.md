# Recovery iteration

This iteration turns the archived prototype into a testable research baseline.
It does not certify the analyzer for deployment or reproduce every published
result. The historical repository revision is
`33c8b24` (2014-06-11), predating the final 2015 publication.

The [recorded recovery run](RECOVERY_RESULTS.md) contains the historical
48-configuration results, comparison with Table 6, resource limits and links to
all logs. Its immutable executable predates the loop-frontier repair below;
its acceptance rate and estimates must not be presented as results of the
current frontier algorithm.
The subsequent [manuscript review](MANUSCRIPT_REVIEW.md) and
[proof-to-code map](PROOF_CODE_MAP.md) audit the mathematical claims and their
correspondence with this executable, including changes made during recovery.

## What changed

| Area | Behavior in this iteration |
| --- | --- |
| LP witness | Exact rational evaluation of finite binary floating-point witnesses; complete dimensions and keys; primal feasibility, correct dual signs, `A^T y = c` for the actual free columns, and exact objective equality. |
| Solver | Supplier requires both successful termination and optimal solution status. A proposed integral reconstruction must pass the exact checker before publication. The consumer does not invoke the optimizer. |
| Abstract arithmetic | Correct subtraction bounds; signed 32-bit range; conservative wrapping for addition, subtraction, multiplication and absolute value. |
| Branch refinement | Constant membership uses signed endpoints instead of enumerating a potentially 2³²-element interval. The result is unchanged; full-range comparisons now finish promptly. |
| Guard projections | Signed comparisons use mathematical interval projections directly. Unsigned comparisons split intervals at zero before projecting and recombining them in signed order. This avoids machine wrap during artificial bound adjustment. Strict self-comparisons, including register aliases, are infeasible. |
| Must instruction cache | Join retains only common residents, takes the older age, and preserves empty age buckets. |
| Internal instruction format | Correct immediate selectors; reject unsupported or lossy representations instead of silently truncating operands. This is an internal Word64 format, not ARM machine code. |
| Certificate transport | Versioned complete certificate, including semantic state, flow counts and LP witnesses; source and model/mode binding; rejection of malformed or incomplete data. Old size-only files are incompatible. |
| Verification | Independent `--verify FILE` command and nonzero exit status on rejection. Reconstructs abstract evidence from source, compares complete state, then checks the witness against regenerated costs and bounds. |
| Flow counts, subsequent repair | Separate active execution frontiers from accumulated invariants; retain active alternatives, count feasible transitions and require completion. Stabilization does not close a loop. An explicit work budget produces an unknown/failure instead of publishing partial finite counts. |
| Conditional moves, subsequent repair | Include the CPSR dependency in hazard scheduling. When abstract comparison flags permit both predicate outcomes, join the old destination with the assigned value instead of overwriting it unconditionally. |
| Build | Modern library/executable/test split and compatibility repairs for GHC 9.8.4; no hardcoded `/opt/local/lib`. |

The public checker deliberately uses **reference replay**. The old traversal
discarded loop subgraphs, used incomplete/coarse state equality and could extend
the supplied invariant while checking it. Merely correcting its self-comparison
would not establish post-fixpoint validity. The local legacy comparison now
rejects uncovered states, but the public verification path reconstructs all
evidence instead. Full evidence is retained even for the reduced dependency graph.

Reference replay trusts the same abstract analyzer as generation. It is useful
for checking transport, witness validity and reproducibility, but is not an
independently proved semantic checker. Its running time and certificate sizes
must not be presented as the published one-pass-checker measurements.

## Finite flow counts and coverage

The subsequent count repair uses `Analyzer.Frontier` for bounded abstract
execution over the existing dependency graph and instruction/pipeline
transformers. `analysisWithLimit` supplies the work limit; the CLI exposes
`--flow-budget N`, with default `10000`. This limits attempted relation
transfers, including infeasible ones, separately for each analysis pass;
reduced mode performs two passes. This is a limit on analysis work,
not an asserted upper bound on a program loop. Increasing it can permit a
longer finite unfolding, but cannot in general remove abstraction imprecision.
Neither the supplier nor replay may accept partial counts after exhaustion.
Unsupported control-flow shapes or unfinished continuations also fail
explicitly. A budget failure is not proof that the concrete program loops
forever. The transfer budget does not bound time spent inside an individual
pipeline transfer; benchmark process timeouts and heap caps remain independent.

The frontier rejects missing comparison flags before splitting a complementary
path. It also rejects a reduced `Cons` block containing duplicate equal
instructions: the legacy pipeline identifies occurrences by instruction
equality and first-match position, so those blocks need a separate execution
model indexed by instruction position. `--noreduce` can avoid that grouping,
but does not remove the other completion and precision limits.

This changes acceptance behavior materially. The earlier recovery accepted
`mainwhile`; the frontier traversal instead preserves a feasible continuation
when its pipeline memory state loses precision across iterations. It must
report an unknown bound rather than infer completion from unchanged abstract
values. The `memory5` diagnostic also returns unknown at a budget of `2000`
in both reduction modes, although its independent concrete execution has five
body traversals. Its register-valued stores use weak updates, and pipeline
joins can retain this uncertainty. A justified strong/weak-update design is
separate work, not part of the count repair. Historical successful WCETs do
not establish completion of the new frontier.

The [frontier validation archive](../audit/2026-10-25/frontier-repair) contains
the passing full regression log, concrete-oracle comparisons and CLI logs.
Sixteen configurations generated certificates and passed independent replay:
four supported fixtures, two arbiters and two graph modes. Six LR configurations
returned explicit unknown with no certificate: `memory5` and `mainwhile` at
budget `2000`, and `constantloop` at budget `30`, each in both graph modes.
The CLI regression also checks `mainwhile` with the original graph at budget
`50`; this is distinct from the archived `2000`-transfer run.

The [count contract](LOOP_COUNT_CONTRACT.md) states the required relationship
to concrete edge traversals and the conditional simulation argument. It retains
the existing unfolding method, without adding a ranking-function engine.
Successful fixture checks do not establish soundness of every instruction,
memory operation, pipeline-state transformation or graph reduction.

## LP relaxation is intentional

The publication's flow model uses a network-incidence structure with independent
integer capacities. The mathematically valid total-unimodularity conclusion
concerns integral vertices and the existence of integral basic optima. The
article's Proposition 1 uses broader wording that needs this qualification;
not every feasible point is integral. The argument does not automatically cover
arbitrary coupled loop constraints. Fractional feasible points alone do not
refute the intended relaxation. See the corrected
[LP certificate argument](LP_CERTIFICATE_ARGUMENT.md).

The repaired checker does not assume integrality: it checks a primal/dual proof
for the continuous problem actually generated. The previous rejection failures
were missing dual-sign/domain checks and rounding in the acceptance predicate.
Regression tests include both an integral false optimum and a fractional false
optimum that the previous predicate accepted.

## Build and tests

Validated toolchain target: GHC 9.8.4, Cabal 3.10, GLPK 5.0, Linux x86-64.
`cabal.project` pins the compiler and Hackage index; `cabal.project.freeze` records
the resolved Haskell dependencies. Native GLPK and zlib development headers and
libraries must be installed separately. The default build enables optimization
level 1. On systems with a nonstandard GLPK prefix, pass
`--extra-include-dirs=PREFIX/include --extra-lib-dirs=PREFIX/lib` to Cabal.

```sh
cabal update
cabal build all
cabal test --test-show-details=direct
cabal run wcetac -- direct5 --datadir benchmarks/proof-audit/loop-bound --check
```

Tests import production modules. They cover exact LP acceptance/rejection and
native GLPK statuses, concrete enumeration for interval operations and must-cache
joins, instruction round trips and rejection, complete serialization and changes
to pipeline context that the historical equality ignored. These are component
regressions; they are not a proof of the whole analyzer.

## Benchmark procedure

The supplied `.s` files are the actual analysis inputs. This iteration does not
recompile the C benchmarks with a guessed compiler. For example, `data/fdct.c`
contains an accidental path and cannot currently serve as a reproducible C build.
Input equivalence to the original publication's assembly has not been established.

```sh
python3 scripts/benchmark.py \
  --binary "$(cabal list-bin wcetac)" \
  --output benchmark-results
```

The default matrix contains the 12 Table 6 benchmarks, LR/TDM and reduced/original
graphs. Each case generates its own certificate and launches a separate consumer
process. The runner records input and executable SHA-256 hashes, revision/working
tree status, exact commands, wall times, return codes, timeouts, certificate size,
WCET and complete logs. The destination must be new. Use `--benchmarks bs bsort`,
`--arbiters lr`, `--reductions original`, `--timeout 30` or `--jobs 2` for targeted
runs. The default per-process Haskell heap cap is 1024 MiB; change it with
`--heap-mb`. Complete replay certificates can require substantial decoded memory.
Concurrent timings are throughput diagnostics, not comparable performance
measurements. A failed or timed-out run remains in the results and returns failure.

`benchmarks/published-table6.json` transcribes the WCET columns of Table 6 in
*Certifying execution time in multicores*, Science of Computer Programming 111
(2015), pp. 505–534. Differences are reported as observations, never automatically
classified as a correction or regression: source revision, assembly, model and
measurement setup must first be reconciled. The 78% checking-time improvement and
2.33× size-reduction claims concern the historical checker and are not validated
by reference replay.

## Remaining obligations

1. Map the existing calculational derivations to implemented operations and audit
   their correspondence. This includes recovery changes, interval ordering,
   register joins, branch refinement, memory operations and widening. Reuse valid
   derivations; do not replace them with benchmark agreement.
2. Establish the meaning of instrumented iteration counts as upper bounds on
   concrete edge traversals. The frontier repair supplies an explicit
   [contract and proof outline](LOOP_COUNT_CONTRACT.md); complete the
   correspondence proof for its transformers, graph traversal and entry/return
   handling. Invariant closure alone does not establish this.
3. Establish that pipeline-state pruning preserves every relevant future timing
   behavior. Coarse cost-only equality and maximum-state selection remain in the
   analyzer. Equal elapsed costs need not imply equal bus/cache/pipeline futures.
4. Differentially validate supported instruction and timing semantics against a
   concrete reference. Unsupported encodings now fail closed; this may expose
   inputs that previously ran with silently changed semantics.
5. Recover a lightweight checker from explicit inductive-invariant obligations,
   including loops, reduction correctness and retained hybrid states. Compare it
   to reference replay on both accepted and deliberately damaged certificates.
   The complete transport currently repeats memory and pipeline objects; preserving
   their sharing is a separate way to reduce decoding memory without discarding
   semantic evidence.
6. Reconcile the original benchmark artifacts and hardware assumptions before
   reproducing publication tables. The fixed LR rate/latency and two-slot TDM
   model are intentional experimental settings; absence of explicit interleaving
   enumeration is not by itself a multicore-analysis defect.

These are separate from LP optimality. A correct LP certificate proves the optimum
of the generated model; a WCET guarantee additionally requires that the model
soundly bounds every permitted program execution on the specified architecture.
