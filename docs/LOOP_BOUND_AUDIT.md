# Loop-bound audit: concrete counts versus abstract stabilization

The recovered analyzer undercounts two small, terminating assembly programs.
Both execute their loop body five times; the analyzer records one traversal
and marks the exit infeasible. The public CLI then rejects the resulting LP
as `NoPrimalFeasible`. **These reproductions demonstrate incorrect internal
flow bounds, but do not demonstrate an emitted incorrect WCET certificate.**
No production code was changed for this audit.

This document preserves the **historical recovery baseline** and its artifacts.
The subsequent repair replaces stability-based flow counting with active
frontier unfolding; see the [count contract](LOOP_COUNT_CONTRACT.md) and
[reproduction notes](REPRODUCIBILITY.md#finite-flow-counts-and-coverage).
Its separate [validation archive](../audit/2026-10-25/frontier-repair) records
that frontier-only run, including its memory-dependent unknown cases. The later
[word-memory repair](MEMORY_UPDATE_CONTRACT.md) and its
[validation archive](../audit/2026-10-25/memory-repair) separately record completion
of `memory5` and `mainwhile` under the newer memory model.
Do not regenerate the baseline logs in place or interpret the counts below as
measurements of the repaired implementation.

The fixtures, independent concrete oracle, real-module analysis harness, logs,
and hashes are in
[benchmarks/proof-audit/loop-bound](../benchmarks/proof-audit/loop-bound).
Observations use the immutable recovery executable whose SHA-256 is
`8368e1722fed133b717cdd2f56082acc15a521e8ef3e1ce591b7b0f3a0ad1fe2`,
with LR arbitration and `--noreduce`. Every process completed below one second
under a 30-second timeout and `+RTS -M1024m`; that RTS limit bounds the Haskell
heap, not total process RSS. All 79 source-module hashes used by the separate
pre-LP harness match the recovery executable's recorded source manifest.

| Fixture | Concrete body traversals | Reported body traversals | Concrete / reported exit traversals | Public CLI |
| --- | ---: | ---: | ---: | --- |
| `direct5.s` | 5 | 5 | 1 / 1 | WCET 200; certificate emitted |
| `indirect5.s` | 5 | 1 | 1 / 0 | Rejected: LP has no primal feasible solution |
| `memory5.s` | 5 | 1 | 1 / 0 | Rejected: LP has no primal feasible solution |

`direct5` is a positive control: initialize `r0 = 5`, then decrement it while
`r0 > 0`. `indirect5` implements the following program with `r0 = x`, `r1 = y`
and an ARM conditional move for the inner assignment:

```c
x = 1;
y = 5;
while (x > 0) {
    y = y - 1;
    if (y == 0) x = 0;
}
```

`memory5` stores `y` in a stack slot and restores `r1 = 0` before each outer
condition. All initial values are concrete singletons. There is no integer
overflow: `y` takes the values 5, 4, 3, 2, 1, 0. The first four body traversals
leave `x = 1`; the fifth sets `x = 0`. This establishes the five traversals
without assumptions about abstract interpretation or pipeline timing.

The small [concrete oracle](../benchmarks/proof-audit/loop-bound/concrete_counts.py)
also executes the fixtures' instruction subset with concrete 32-bit values and
counts every CFG edge. It does not use WCETAC's arithmetic, joins, traversal
strategy or stopping predicates. It is not a general ARM emulator or a timing
oracle: its fixed prologue reserves the frame and its final return terminates
the trace; saved caller values are never read by these fixtures.

## Observed stopping mechanism

The [analysis harness](../benchmarks/proof-audit/loop-bound/AnalyzeLoopBounds.hs)
calls `Analyzer.Analysis.analysis` directly and prints its counts before LP
construction. For `indirect5`, body edge `(7,8)` and loop edge `(11,7)` have
count 1, although both concrete counts are 5. The exit edge `(11,12)` has
count 0 rather than 1. The corresponding `memory5` edges `(9,10)`, `(16,9)`
and `(16,17)` show the same discrepancy.

A separate diagnostic build adds only the saved
[printing patch](../benchmarks/proof-audit/loop-bound/trace-instrumentation.patch)
to temporary copies of `Chaotic.hs` and `ProgramFlow.hs`. Its trace identifies
the actual decision in `indirect5`:

```text
TRACE stableLoop=True edge=(11,7) existing=[(r0,reg=[1,1])] new=[(r0,reg=[1,1])]
TRACE continue-loop label=7 stableLoop=True stableFixpoint=False branch=True continue=False
```

The relevant code correspondence is:

1. `PipelineModel.regular` at the decode stage fills a task's stub from
   `names (taskInstr task)` only. `Arm.Instruction.names` for `Cmp r0,#0`
   contains `r0` and `CPSR`, not the independently changing `r1` or memory.
2. `ARM5StagePipeline.compareRegs2` removes `CPSR` and `R15` from that stub.
   Although its backward analysis preserves other entries supplied to it,
   there are no other progress variables in this particular stub.
3. `Chaotic.stabilizeLoop` compares the new and existing `Control.back` maps
   at a loop head. Here both contain only `r0 = [1,1]`, so it sets
   `stableLoop = True` while `y` still equals 4.
4. `ProgramFlow.fixpoint` returns `not (stableLoop || stableFixpoint) && branch`.
   It therefore stops further body traversal despite the feasible branch.
5. `ProgramFlow.iterations` increments edge counts during analysis visits,
   except when `DataStable` or `infeasibleNode` holds. Analysis visits cease
   before the concrete loop has completed; the resulting counts are not upper
   bounds for these fixtures.

The final invariant dump may show cleared stabilization flags because later
fall-through handling resets them. The diagnostic trace records the earlier
decision, before that reset.

## Relation to the manuscripts and remaining obligation

Thesis section 6.4, printed page 85, identifies the count before value-analysis
stabilization as an upper loop bound. Section 6.6.5, pages 118–119, stops loop
unrolling when the comparison's `segments` stabilize, even while the branch
remains enabled. Article section 4, page 517, repeats the relationship between
fixpoint iterations and loop bounds.

The thesis's `back` function on page 107 and `compareOps` on page 113 preserve
the supplied register environment. The executable applies analogous filtering
to a much smaller instruction stub. Thus the register-progress fixture exposes
a concrete proof-to-code distinction. The memory-progress fixture additionally
illustrates why register projections cannot by themselves establish stability
of the complete program state.

The earlier conventional interval example `[0,N]` is not used as an executable
counterexample here. The implementation advances a latest pipeline state as
well as accumulating invariant information; `direct5` confirms that it can
retain the required countdown frontier. The present counterexamples instead
record the actual projected-state stopping decision.

A repair requires a statement connecting concrete visits to the generated
capacity constraints: every represented terminating execution must satisfy
every reported edge bound. Equality of a comparison's projected operands is
insufficient. Merely making `stableLoop` harder to satisfy does not prove that
`DataStable`-based counting, merged paths, nested loops, or procedure contexts
preserve that property. No stabilization change is proposed in this iteration.
The audit does not establish whether an analogous undercount can also survive
LP feasibility checks on another program.

## Reproduction

From the repository root, inspect the preserved counts with the independent
oracle:

```sh
python3 benchmarks/proof-audit/loop-bound/concrete_counts.py \
  benchmarks/proof-audit/loop-bound/direct5.s \
  --analysis-log benchmarks/proof-audit/loop-bound/observed/direct5.analysis.log
python3 benchmarks/proof-audit/loop-bound/concrete_counts.py \
  benchmarks/proof-audit/loop-bound/indirect5.s \
  --analysis-log benchmarks/proof-audit/loop-bound/observed/indirect5.analysis.log
```

The positive control exits 0. The failing fixture prints the undercounted edges
and exits 1. Replace `indirect5` with `memory5` for the second witness.

To regenerate pre-LP evidence using the installed recovery dependencies:

```sh
ghc -XFlexibleContexts -isrc \
  -package-db /tmp/wcetac-cabal/store/ghc-9.8.4/package.db \
  -outputdir /tmp/wcetac-loop-audit-build -rtsopts \
  -o /tmp/wcetac-loop-audit-analysis \
  benchmarks/proof-audit/loop-bound/AnalyzeLoopBounds.hs
timeout 30s /tmp/wcetac-loop-audit-analysis \
  benchmarks/proof-audit/loop-bound/indirect5.s +RTS -M1024m -RTS
```

The package-database path is environment-specific. Run analysis in a temporary
working directory with absolute source paths to keep its generated GraphML and
debug files outside the checkout. Public CLI commands and exit statuses are
preserved in each `observed/*.result.json`; the immutable executable's original
path is recorded, not distributed as a binary artifact.
