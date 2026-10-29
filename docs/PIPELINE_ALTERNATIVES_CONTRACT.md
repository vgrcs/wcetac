# Plural pipeline execution and evidence ownership

Model v5 makes the pointwise continuation semantics explicit and separates
live endpoints from chronological evidence. It implements a bounded reference
for the collecting-state design in thesis pp.138–139 and article §4.1, p.519.
The [related-work review](PIPELINE_RELATED_WORK_REVIEW.md) explains why this is
implementation correspondence with the published design, not a new semantics.

Model v6 retains these continuation rules and adds an explicit transfer-cost
ledger and dynamic-flow LP. See the
[timing composition contract](TIMING_COMPOSITION_CONTRACT.md). The v5 archive
below records the earlier revision; active certificates now use model v13.
Models v8/v9 retain this lifting and give every instruction the same resource
boundary, an address/serial occurrence identity and explicit control-transfer
handling, as described in that contract.
Model v10 preserves these rules and repairs register identity and per-occurrence
PC operands; v9 certificates require regeneration.
Model v11 shares ALU dependency and destination contracts and extends word/guard
dispatch, preserving this continuation design; v10 certificates require regeneration.
Model v12 repairs feasible sparse guard unions, preserving separate live paths
and the rule that joined histories are not resumed. See the
[guard contract](GUARD_PROJECTION_CONTRACT.md); v11 certificates require regeneration.
Model v13 uses exact common continuations when composing branch graphs, retaining
complete alternatives when a shared suffix cannot be factored on every path.
See the [local trace argument](ANALYZER_SOUNDNESS.md#exact-cfg-continuations-model-v13);
v12 certificates require regeneration. Live pipeline-state ownership is unchanged.

## What is an alternative?

A live alternative consists of a current pipeline configuration together with
its architectural registers, data memory, call stack, program continuation and
execution counts. In the implementation these fields span `PState`, `CPU`,
`Node`, `St`, and the frontier work item. A naked `PState` does not contain them
all. Two alternatives can have the same current cost and different futures.

The collecting representation is therefore a list of **complete alternatives**,
each with one current pipeline configuration. This avoids joining the outer
registers or memories before simulation and preserves their correlations.
It is a reference representation, not a claim that all sound abstractions must
preserve every correlation.

The old `Core.pipeline` list has also been used for chronological snapshots.
An arbitrary CPU containing such a list is not automatically a well-formed
collection of complete live alternatives. This change does not guess the role
of that list or turn a joined certificate invariant into a resumable CPU.

## Interfaces and ownership

In [Interpreter](../src/Analyzer/Interpreter.hs):

- `simulateAlternatives relation inputs` advances each complete CPU input in a
  fresh `SimContext`, with its own task state, resources and full instruction
  sequence. Outputs remain separate; they are not selected by elapsed cost.
- `PipelineExecution.executionLive` holds one final live endpoint.
  `executionHistory :: PipelineHistory` holds chronological completion
  snapshots, including the endpoint. History is not a set of simulation inputs.
- `collection` returns the final task, endpoint, history and ordered occurrence
  identities explicitly. No
  caller recovers the live endpoint by selecting an element of the history.
- `transfFrontiers` lifts the full relation transfer over complete `St` inputs.
  Each input gets its own return resolution, actual-PC check and `Container.store`
  call using only that input's source node. Accumulated destination nodes cannot
  influence its new call stack. An unsupported input makes the collection inconclusive; it is not
  silently treated as infeasible.
- `FrontierTransfer.frontierLive` contains the destination after branch-control
  normalization and call-stack updates. Its CPU context agrees with
  `Node.contexts`. `frontierEvidence` separately contains the snapshots needed
  for the certificate and timing extraction.

The per-input resource synchronization follows the existing transformer:
`PipelineModel.merge` imports that input's outer architectural registers,
shared data memory and instruction memory through `importResources`, also used
between instructions inside a block. It preserves pending tasks and their
flags. Model v9 removes the former blanket pending-infeasibility cleanup.
Only the selected conditional occurrence is specialized with the imported
comparison information and its original instruction PC; an already executed
guard buffer is reevaluated without charging EX again. No other alternative's
resources are copied. Correspondence of these stage and guard transformers
with the thesis remains a proof premise.

In [Frontier](../src/Analyzer/Frontier.hs), `exploreAlternatives` starts one work
item for each complete entry state. Inputs share the graph entry label and
active core; their resources and call stacks can differ. Counts start at zero
for the supplied graph, as in `explore`. `explore` is the singleton wrapper.
Every attempted relation transfer consumes the common analysis budget.
Finished alternatives contribute componentwise maximum counts, never their
sum. A remaining live continuation prevents a completed finite result.
Only the separately returned live node is resumed; evidence joins are write-only.

These interfaces check for a sequential relation with a separate boundary for
every control transfer. Equal instructions are supported: immutable fetch
addresses and issue serials distinguish their occurrences, targets, completions
and flush behavior. The full transfer also checks the source and active core.
They do not add support for threaded execution or an arbitrary joined CPU
domain. Low-level simulation does not itself compute loop bounds or
resolve CFG feasibility; those are responsibilities of the full transfer and
frontier layers.

## Conditional soundness of the lift

Let `gamma(a)` describe the concrete configurations represented by a complete
live alternative, including its relevant architectural and control context.
Fix the machine and arbiter configuration throughout the collection's execution.
Let `F(a)` be the set of live completions produced by one sound abstract
instruction/block transformer. The current implementation produces one
abstract completion per input; that completion can itself abstract multiple
concrete values. Define:

```text
gamma_set(A) = union { gamma(a) | a in A }
F_set(A)     = union { F(a) | a in A }
```

If `Post(gamma(a)) subseteq gamma_set(F(a))` for every input, then:

```text
Post(gamma_set(A))
  = union { Post(gamma(a)) | a in A }
  subseteq union { gamma_set(F(a)) | a in A }
  = gamma_set(F_set(A)).
```

Thus pointwise lifting preserves the per-input successor-containment property. Independent
`evalStateT` calls realize this construction: the previous input's final task or
remaining instructions cannot affect the next input. The endpoint/history split
keeps evidence accumulation outside this transition relation.

For execution counts, apply the [frontier induction](LOOP_COUNT_CONTRACT.md) to
each initial alternative. Its zero count vector is correct at the supplied
entry; each feasible transfer increments only that continuation's vector. If
all represented executions complete, the maximum of their vectors bounds every
represented trace. Discarding a path still requires a sound infeasibility
argument. Budget exhaustion establishes neither termination nor nontermination.

This proof is conditional on the per-input transformer, control-flow mapping,
completion checks and cost attribution. It does not discharge them. In
particular, a deterministic Haskell `step` function is not by itself a proof
that every concrete microarchitectural successor is covered. The
[whole-analyzer obligations](ANALYZER_SOUNDNESS.md) remain in force.

## Validation and limitations

[PipelineAlternativesTests](../tests/PipelineAlternativesTests.hs) exercises
production transfers with correlated register/memory alternatives, reversed
input order, sequential block histories, independently seeded loop bounds, and
an unfinished alternative after a completed one. The load fixture places a
sentinel in the other alternative's address to detect accidental resource
mixing. The count fixture has concrete loop lengths three and five and requires
five, not eight, body traversals.

A synthetic pair of entry configurations also exhibits a future-cost reversal
in the real LR pipeline transfer: the cold-cache input at time zero completes
later than the warm-cache input at time one. Both endpoints survive. This
demonstrates why current elapsed time alone is insufficient for choosing an
input, without claiming that these two entries are jointly reachable from the
CLI's default initial state or that an accepted whole-program WCET is unsafe.
Return tests preserve separate saved destinations/stacks and check that a bad
computed target cannot be silently discarded.

These regressions check implementation correspondence for the fixtures. They
do not replace the conditional lifting argument or prove the pipeline model.
The CLI regression continues to check certificate generation and reference
replay in a fresh process using the same analyzer. Model v9 serializes occurrence
identities and the issue counter and requires regeneration of earlier
certificates. The full model-v9 regression suite passes; the historical v5 records below
identify their own source snapshot.

The implementation performs no new state pruning, compact fixed-point
construction or clock quotient. Those remain later steps requiring derivation
from the thesis's domains, orders and abstract transformers. Historical model-v4 validation
records remain unchanged and are not evidence of testing this revision.

The [v5 validation manifest](../audit/2026-10-26/pipeline-alternatives/manifest.json)
identifies the source and executable; the
[full regression log](../audit/2026-10-26/pipeline-alternatives/regression.log)
records the passing checks, including the timing witness (cold 0 to 11, warm 1
to 9). The ordinary CLI still starts from its existing singleton initial state;
the plural entry interface is currently exposed through the library and tests.
