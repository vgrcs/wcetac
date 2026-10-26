# Transfer charges and dynamic flow, model v6

Model v6 connects completed frontier executions to the LP through an explicit
transfer-cost ledger. It preserves every live configuration as in v5; cost
maxima are summaries used after exploration, never selectors of a continuation.
This document gives the composition argument for the analyzer's own clock.
Concrete hardware correspondence remains a separate premise.

## Two implementation failures

The previous charge and flow reconstruction had independently testable gaps.

1. From the ordinary loader's cold initial state under LR arbitration, executing
   the first instruction of `mov r0,#1; mov r2,#2; mov r3,#3; mov r4,#4`
   advances `simtime` from 0 to 11. Its completed task has `taskcycles = 7`.
   Other fetches can advance the global clock without increasing that task's
   residence counter by the same amount. Therefore the task counter alone does
   not establish local clock coverage.
2. A helper returns to a loop header at point 6. The actual return contributes
   one incoming traversal; two loop backedges contribute two more, supporting
   three outgoing traversals. The static LP retained the backedges but mapped
   the return to `-1`. Its equalities excluded the complete trace and forced
   the caller's eventual loop exit and tail counts to zero. Extending the tail
   by 60 distinct `mov` instructions produced an accepted old LP certificate of
   **135**, while the terminal simulator clock was **408** without reduction
   and **414** with reduction, under LR arbitration.

The second witness is an accepted bound below the analyzer's own complete
execution time. It is not a hardware measurement, and does not by itself
refute the manuscript's abstract semantics or LP relaxation theorem. It shows
that the implemented mapping did not meet those theorems' premises. An exact
LP certificate establishes the optimum of its matrix; it cannot correct an
omitted program execution.

The witness is retained in
[`shared-return-tail.s`](../tests/fixtures/timing/shared-return-tail.s).
[`TransferTimingTests`](../tests/TransferTimingTests.hs) and
[`TimingCompositionTests`](../tests/TimingCompositionTests.hs) preserve the
local and complete-program cases.

## Charge construction

For one simulated sequential transfer, let `t_0` be its input clock and
`t_1,...,t_m` its chronological instruction-completion clocks. Let `r_i` be
the task cost of the unique matching writeback at completion `i`. Define

```text
q_i = max(t_i - t_(i-1), r_i)
Q   = sum(i=1..m) q_i.
```

`Interpreter.chargeCompletions` checks one snapshot per requested instruction,
one matching writeback per snapshot, nonnegative task costs, nonnegative and
monotone clocks, endpoint-clock agreement, and representability of the sum in
`Int`. It computes sums through `Integer` to prevent silent overflow. The
snapshot order comes directly from sequential `collection`, independently of
sorting or joining invariant histories. Equal-syntax instructions within a
block remain outside the supported occurrence matcher.

Consequently, by addition and telescoping,

```text
Q >= sum(i=1..m) (t_i - t_(i-1)) = t_m - t_0,
Q >= sum(i=1..m) r_i.
```

These are **two independent inequalities**. They do not prove that `Q` covers
a hardware duration formed by adding missing library time to the simulator
clock. In particular, existing summary instructions such as `Printf (Con 10)`
increase the task counter without spending ten execution-stage ticks. The
remaining clock/hardware theorem must address these annotations and any effect
on subsequent arbitration phases. The new ledger retains their task charges;
it does not establish the annotations' correctness.

The current sequential transfer does not reset `simtime`: resource import,
complementary-path refinement, context updates and `Container.store` preserve
it. The returned endpoint is the input to the next transfer. The clock metric
ends at the modeled top-level return's writeback. A different hardware
completion/drain convention requires an additional correspondence argument.
For seeded states with nonzero initial time the theorem bounds elapsed time,
`terminal - initial`, rather than the absolute terminal timestamp.

## Collecting the ledger

`Frontier.exploreAlternativesWithTiming` maintains each continuation's complete
state and count vector separately. On a feasible transfer it records the actual
pair `e = (ipoint source, ipoint resolvedDestination)` and its charge `Q`.
It accumulates `C_e = max Q` over observations of that pair. Different return
destinations are different keys. If different transfers share a pair, the
count includes all their occurrences and the cost maximum covers each one.

Only counts from completed continuations contribute to `U_e`, their
componentwise maximum. Timing observations from a feasible prefix that later
becomes infeasible can increase a coefficient, never decrease it. Such pairs,
and unexecuted static return placeholders, receive zero capacity if no
completed execution uses them. Both maps have exactly the same key set.

No result is published until all pending alternatives finish or are proved
infeasible. Budget exhaustion or any unsupported live transfer gives an
inconclusive analysis. This is essential: maxima over a partially explored
frontier do not establish coverage. The ledger is write-only during exploration
and cannot affect successor selection or feasibility.

## Trace inclusion in the LP

`Analyzer.TimingLP` assigns one continuous variable `d_e` to each dynamic pair.
The actual entry comes from the frontier's initial label, not the first sorted
relation or address zero. With exit point `-1`, it generates

```text
maximize       sum_e C_e d_e
subject to     sum(e leaves v) d_e - sum(e enters v) d_e = b_v
               0 <= d_e <= U_e

b_entry = 1, b_exit = -1, b_other = 0.
```

Columns remain free at the solver/checker interface; `-d_e <= 0` encodes their
lower bound explicitly. A self-edge contributes zero to a conservation row
but retains its cost and capacity. Point identifiers remain mathematical
integers; no byte-PC interval or node-zero cost exception is needed.

Take any completed represented path and let `n_e` count its actual transfers.
Counting successive endpoints proves conservation: intermediate arrivals and
departures cancel, leaving one departure at entry and one arrival at exit.
The frontier count argument gives `0 <= n_e <= U_e`. Thus `n` is feasible in
the continuous relaxation even though it is an integer execution vector.

For every occurrence of `e`, `Q <= C_e`; hence

```text
elapsed(path) <= sum_occurrences Q <= sum_e C_e n_e <= B,
```

where the final inequality follows from the accepted exact dual certificate.
The same chain separately bounds the sum of retained task-cost observations.
The [LP certificate argument](LP_CERTIFICATE_ARGUMENT.md) supplies the duality
step. No assertion that every LP solution is integral is required.

The relaxation can combine return contexts or include bounded disconnected
circulations. These may increase `B`; they cannot invalidate inclusion of an
already represented complete trace. More precise context constraints would
need their own trace-inclusion argument.

## Transport, replay and scope

`TimingEvidence` contains the entry and dynamic-pair cost map. The certificate
serializes it alongside invariants and counts. Consumer replay regenerates all
of those fields from source before reconstructing the same LP and checking
the witness without optimization. Changes to the entry or cost map are detected.
Model v6 requires regeneration of earlier certificate packets.

The old `ILP.convert`, `maxCountAt` and static-node calculation remain available
for historical diagnostics and regression comparisons. Active certificate
generation and replay use `TimingLP.calculationTimed`; they do not call the old
PC/return-hook objective or `pairsToEdges`. Main-before-helper layout is no
longer required by this LP boundary.

The [validation archive](../audit/2026-10-26/timing-composition/README.md)
preserves the old accepted packets and failure logs, the full regression,
eight successful CLI generation/replay configurations, and explicit checks
for incompatible old evidence and insufficient exploration budgets. Its
[manifest](../audit/2026-10-26/timing-composition/manifest.json) binds these
records to their source and executable snapshots.

This argument closes the ledger-to-LP composition link for **completed
represented executions**, conditional on the active frontier and retirement
semantics. It does not prove that the source/CFG construction represents every
concrete execution, that all abstract machine transformers simulate the target
ISA, or that the pipeline clock upper-bounds real hardware time. It is a written
code-correspondence argument, not a mechanized proof. Regression witnesses
check its implementation boundaries; benchmarking is not its foundation.
