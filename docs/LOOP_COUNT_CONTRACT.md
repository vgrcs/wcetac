# Contract for edge counts obtained by loop unfolding

This document specifies the count obligation for the frontier repair of the
existing abstract execution and loop unfolding. It does not introduce a separate
ranking or recurrence engine. It is a specification and conditional proof
outline, not a completed soundness proof of the analyzer. The historical
counterexamples remain in the
[loop-bound audit](LOOP_BOUND_AUDIT.md); the wider assumptions are recorded in the
[proof-to-code map](PROOF_CODE_MAP.md).

## Quantity being bounded

Fix the parsed program, initial-state assumptions, supported machine semantics,
and control-flow graph. For a concrete execution prefix `t`, let

```
visits(t, e) = number of traversals of directed edge e in t.
```

A successful finite result `B` must satisfy

```
for every permitted concrete execution prefix t and every CFG edge e:
    visits(t, e) <= B[e].
```

In particular, every complete permitted execution must satisfy every capacity
constraint passed to the LP. The requirement concerns traversal occurrences,
not distinct states, pipeline cycles, solver iterations, or visits made by a
fixed-point worklist. Componentwise upper bounds need not all be attained by
one execution; losing that correlation can overestimate the LP optimum safely.

Each edge identity must match the graph consumed by the LP. Calls and returns
must be mapped to their actual caller/return edges before counts are combined.
A missing map entry is not evidence of zero traversals. `BottomL` and `TopL 0`
denote zero, not an unknown bound. A finite `TopL Int` must remain nonnegative;
overflow must reject the result rather than wrap to a smaller capacity.

`Semantics.pairsToEdges` sums bounds for dynamic return destinations that map
to one static return relation. This may overestimate when the destinations
belong to mutually exclusive paths, but cannot discard a required occurrence.
It rejects missing or ambiguous static mappings, negative counts and overflow.
The previous key-renaming operation could silently retain only one colliding
return count; that is not a valid aggregation rule.

## Accumulated invariant and current frontier

Two roles must remain distinct even if the implementation shares storage:

* **Accumulated invariant:** `I[p]` contains states observed at program point
  `p` across all processed histories. Its join or widening summarizes
  reachability. Stabilization can establish closure when transfers and orders
  are sound; it does not bound the number of visits to `p`.
* **Current frontier:** an abstract state together with its count vector
  represents the current position of one or more execution histories still
  being unfolded. Its register values, memory, flags, calling context and
  pending instruction effects must describe those histories. Alternative
  frontier states may be joined only by an operation that contains all of them.

The coverage invariant is: every concrete history not yet completed has a
represented pending continuation, and its counts are bounded by that
continuation's count vector. Completed histories have their own accumulated
count summary. For a feasible edge `e`, a sound abstract transition advances
the frontier and increments that edge's count once. If a transition is proved
infeasible for the entire input frontier, it contributes no traversal.

For example, `x = 1; y = 5; while (x > 0) { --y; if (y == 0) x = 0; }`
has unchanged tested value `x` through four body iterations. The current `y`,
or its memory location in the memory fixture, must continue to advance.
An unchanged projection onto `x` supplies no completion argument. Replacing
that projection by equality of an abstract full state also does not establish
a finite traversal bound: an abstract state can cover several concrete visits.

Historical pipeline snapshots are not automatically a separate frontier.
The repaired traversal requires one current pipeline state for each live
continuation. For a reduced sequential block, the final chronological snapshot
becomes the next live state; all block snapshots are retained as certificate
history. Accumulated invariant states are never read back into a live path.
This removes historical maximum-cost selection from the flow scheduler.
Correctness of each pipeline transfer, including its memory operations, remains
a premise; the separation does not establish it. The separate use of joined
history to extract timing costs also retains its own preservation obligation.

## Completion and unknown results

A loop invocation is complete only when every represented continuation has
either exited through a feasible exit or is proved infeasible. A false guard
discharges the particular continuation tested; it does not discharge another
pending branch, call, or loop entry. Exit states from earlier iterations must
remain represented if both continuation and exit were possible. The final
count summary is the componentwise maximum over all completed alternatives.

The following are **not** successful completion conditions:

* `DataStable`, `stableFixpoint`, or an unchanged `Control.back` projection;
* a resource limit, recursion limit, timeout, or count overflow;
* failure to represent an instruction, address, return target, or branch;
* a feasible LP or a successful replay of the same incomplete analysis.

If unfolding cannot establish completion within its supported semantics and
budget, it must return an explicit unknown/failure. Partial counts may be
diagnostic output but must not become finite LP capacities or an accepted
certificate. A repeated abstract frontier can justify stopping computation
with an unknown result; it is not by itself proof of concrete nontermination.
Complementing a branch flag must implement the guard's other successor, not
manufacture an exit because an invariant stabilized.

## Conditional prefix simulation argument

Let `(a, C)` represent a frontier: abstract machine state `a` and a vector `C`
of cumulative edge-count upper bounds. A concrete history ending in state `s`
with count vector `n` is represented when `s` belongs to the concretization of
`a`, its control location and call continuation agree, and `n <= C`
componentwise. Accumulated invariant evidence is stored separately.

The required premises are sound initial-state coverage, instruction and block
transfers, branch filtering, memory effects and return handling; enumeration
of every permitted CFG successor; and no removal of an active alternative
without a sound infeasibility or coverage argument. For reduced graphs, these
premises additionally require a concrete-to-reduced edge mapping. Subject to
those premises:

1. **Initialization.** Every allowed initial state has a frontier with zero
   traversal counts. Any synthetic entry edge is counted when traversed.
2. **Transition.** For edge `e`, sound transfer covers every concrete successor
   represented by the input. Incrementing `C[e]` gives
   `n + unit(e) <= C + unit(e)` for every such concrete traversal. If transfer
   proves the successor empty, it represents no traversal and needs no count.
3. **Alternatives.** Copying the incoming frontier/count vector and exploring
   both guards preserves every concrete choice. The implementation retains
   active alternatives separately. If a later implementation joins them, that
   join must preserve the union of their states and the componentwise maximum
   of their counts.
4. **Continuation.** Sequential code, another loop iteration and a callee all
   receive the current cumulative vector. Returning or exiting moves a
   frontier to its actual continuation; an early loop exit is retained while
   other paths continue. No invariant-stability test removes a history.
5. **Completion.** After all active histories finish, take the componentwise
   maximum of completed count vectors. Every concrete complete execution is
   represented, so its vector is bounded by this maximum. Its prefixes have
   no larger counts. Sound exhaustion also rules out an unrepresented infinite
   continuation; if exhaustion cannot be established, no finite result is
   returned.

This proves the counting construction conditional on those semantic premises.
It does not prove that all current transformers satisfy them. A budget is a
termination mechanism for the analyzer: it may stop the induction early with
an unknown result, never with the partial vector advertised as a bound. This
is the additional argument needed beyond reachability post-fixed-point closure.

## Composition rules

| Construct | Required count behavior | Active implementation |
| --- | --- | --- |
| Straight-line edge | Increment once for every represented feasible occurrence, even if its destination invariant is unchanged. | `Frontier.advance` calls `Interpreter.transfFrontier`, checks raw destination infeasibility and increments the actual edge. |
| Sequential composition | Carry incoming cumulative counts into the continuation; repeated execution of an edge adds occurrences. | `Frontier.walk` for `Seq` places both subgraphs on that path's continuation list. |
| Alternative paths | Start alternatives with the same incoming count vector; retain both feasible state alternatives. Distinct branch-local maxima need not be jointly realizable. | `Frontier.walk` for `Choice` enqueues two paths, using `ProgramFlow.compl` for the complementary guard. It does not join live paths. |
| Loop | Retain completed exits while continuing enabled frontiers. Include each back edge, body edge and actual exit occurrence. A failed test must not erase earlier counts or feasible exits. | `Frontier.walk` for `Rec (Leaf guard) body` enqueues the complementary continuation at every test and separately enqueues guard, body and the next iteration. Subsequent transfers check feasibility. |
| Nested loop | Each outer iteration carries its counts into a fresh inner invocation with the current entry state. Inner traversal counts accumulate across successive outer iterations. A shortcut `outer bound * inner bound` requires a uniform inner bound for every possible entry and context. | The same `walk` continuation list handles nested `Rec` graphs from `MOP.recursive`; no multiplication shortcut is used. |
| Procedure call | Preserve caller context, carry cumulative counts through the callee and resume the matching return. Successive calls add occurrences of shared callee edges. | `transfFrontier` reuses `Container.updateCallingContext`, `returnCallingContext` and `store`'s context updates. Unsupported `Iter`/recursive shapes fail explicitly instead of invoking the legacy `($$$$)` operator. |
| Completion | Combine counts only when all paths finish or are proved infeasible. | `walk` requires an empty continuation list at `Exit -1` with empty call contexts. It maximizes completed path counts, requires at least one completed path and waits for the worklist to empty. |
| Reduced graph | Establish counts separately for original and reduced edges, with a traversal-preserving mapping for each combined block. Neither a count map nor an edge index may be reused without that mapping. | `Analysis.accAnalysis` completes `explore` on the original graph, calls `IR.transform`, then completes a fresh `explore` on the reduced graph. `pairsToEdges` / `ILP.convert` map the resulting capacities. |

For a conventional loop entered once with `N` body iterations, the condition
can be evaluated `N + 1` times, the taken back edge `N` times, and the normal
exit once. The graph's own instruction/edge convention determines which of
these quantities belongs in each map entry. The test suite should compare
the same concrete edges, not assume that every loop-associated count equals
the number of body iterations. Early exits and multiple calls make this
distinction especially important.

## Correspondence and manuscript reuse

The active traversal is [Frontier.hs](../src/Analyzer/Frontier.hs): `explore`,
its local `walk` and `advance`, and `record`. `record` updates a separate
write-only evidence history; it does not update live path states. The public
entry point is [Analysis.analysisWithLimit](../src/Analyzer/Analysis.hs).
The reused state and legacy traversal definitions are in
[Certificate.hs](../src/Analyzer/Certificate.hs),
[Semantics.hs](../src/Analyzer/Semantics.hs),
[ProgramFlow.hs](../src/Analyzer/ProgramFlow.hs),
[Operators.hs](../src/Analyzer/Operators.hs),
[Compiler.hs](../src/Analyzer/Compiler.hs), and
[Container.hs](../src/Analyzer/Container.hs).
The pipeline boundary is
[PipelineModel.merge](../src/Analyzer/PipelineModel.hs), reached through
[Interpreter.transfFrontier](../src/Analyzer/Interpreter.hs). This transfer
does not invoke `chaotic` or `ProgramFlow.iterations`.

The thesis's flow map and natural-count order (section 6.4.1, printed
pages 82–83), transition instrumentation (pages 84–86), and sequential and
alternative composition (section 5.2.1, pages 62–64) supply useful structure.
Virtual unfolding and calling contexts (section 6.5) also remain useful.
Their reuse is conditional on the concrete-count coverage invariant above.
The assertion that the number of iterations before value stabilization is
itself an upper bound (page 85), and the segment-stabilization stopping rule
(section 6.6.5, pages 118–119), cannot discharge this obligation. The
[audited fixtures](../benchmarks/proof-audit/loop-bound) demonstrate why.

At the start of this repair, `ProgramFlow.iterations` suppressed increments on
`DataStable`; `fixpoint` stopped on `stableLoop || stableFixpoint`; and
`Operators.(++++)` returned `compl s` on that stop. These are historical
implementation facts, not the completion rule specified here. The legacy
operators explain the original traversal and remain useful correspondence
references. The graph generator is still constructed for visualization in
original mode, but its legacy execution function is not run. Passing a
certificate to the old `analysis ... (Just cert)` route is explicitly rejected;
public verification regenerates evidence through reference replay.

The public `--flow-budget N` option defaults to `10000` and limits attempted
relation transfers, including infeasible ones, separately for each analysis
pass. It does not assign a bound to any program loop. A reduced analysis can
therefore use up to that budget in each of its two passes. Exhaustion,
unsupported graph forms, and unfinished continuations produce an explicit
unknown/failure. Replay uses the same bounded analysis; failure to regenerate
complete evidence is rejection, not validation of the supplied partial bound.
The exact integrated behavior and tests are recorded separately from the
immutable recovery baseline.

The budget does not preempt computation inside a single legacy pipeline
transfer. External process timeouts and heap caps remain separate controls;
their exhaustion is not the explicit unknown diagnostic from `explore`.

The supported scope excludes complementary splitting without a `CtrVal` CPSR;
`Frontier.complement` checks this precondition. Model v9 removes the former
duplicate-instruction restriction. `Interpreter.collection` uses source position,
and issued pipeline tasks carry immutable fetch addresses and issue serials.
Completion and target matching distinguish identical instructions at different
positions and overlapping iterations at the same position. Control transfers
have their own boundary; reduction contracts only adjacent straight-line
relations and leaves branches, calls and PC-restoring returns separate.

The production frontend now represents a conditional self-target branch by an
empty-body loop. Definite exit, definite looping and uncertain inputs are
checked in both graph modes; any live infinite continuation prevents a finite
bound until budget exhaustion. The previous `CONTROL FLOW UNKNOWN` came from a
stale complementary guard result, not an accepted finite bound. An unconditional
self-target branch reports `LOOP BOUND UNKNOWN` before graph construction,
requiring a reachability argument rather than inventing an exit. General cycle
reconstruction remains open.
These repairs preserve the counting argument above but do not restore the
published fixed-point computation. That requires the thesis's domain orders,
joins, transformers and valid stabilization conditions; occurrence serials are
execution bookkeeping, not a new order for reachability or a traversal bound.
The model-v9 full regression suite passes, including independent CLI generation and replay.

## Acceptance evidence and remaining proof work

Required regressions compare actual per-edge counts against an independent
concrete oracle for direct, indirect-register and memory-progress loops,
branching bodies, nested loops and successive calls. Finite successful results
must dominate the oracle counts; exact equality is desirable but unnecessary.
Zero-iteration and exit edges need explicit coverage. Unsupported or
nonterminating cases must demonstrate bounded, explicit failure without a
certificate. Both reduction modes need checks where supported.

[LoopBoundTests.hs](../tests/LoopBoundTests.hs) exercises concrete-count
domination, reduced-block coverage, two feasible alternatives, zero iterations,
return aggregation and explicit failure cases. The
[CLI integration tests](../tests/CLIIntegrationTests.hs) check generation and
independent replay, rejection with an insufficient budget, and absence of a new
certificate on unknown results. A test timeout is treated as a test failure,
not as the expected unknown diagnostic.

**Frontier-only validation, commit `7c59b9c`.** The
[full Cabal regression suite passed](../audit/2026-10-25/frontier-repair/regression.log).
The [archived CLI run](../audit/2026-10-25/frontier-repair/cli-results.json)
records successful generation and independent replay for `direct5`, `indirect5`,
`branching5` and `nested3x2` under both LR and TDM arbitration and both reduction
modes: 16 configurations. The original graphs' positive edge counts
[exactly match the independent oracle](../audit/2026-10-25/frontier-repair/count-comparisons.json)
for these four inputs. The regression suite separately checks reduced-block
coverage and count domination, zero iterations, alternative-path maximum and
return-count summation. This does not imply equality of timing estimates:
under LR, the branching fixture gives 418 with the original graph and 424 when reduced.
Those figures are model outputs, not measurements of physical execution time.

In that model, `memory5` remained unknown at a budget of `2000` in both modes,
despite its concrete five body traversals. Corrected conditional moves waited
for CPSR and preserved both possible predicate outcomes, exposing uncertainty
from weak memory updates. Earlier prototype agreement depended on superseded
predicate behavior and was not evidence for that implementation. The later
[word-memory repair](MEMORY_UPDATE_CONTRACT.md) supplies a separate update and
commit argument instead of changing the loop completion rule.

The archived CLI run also records unknown with no certificate for `mainwhile`
at a budget of `2000` in both modes. Its smaller CLI regression uses the
original graph and a budget of `50`. That frontier retained a feasible
continuation because pipeline memory joins lost precision. Reporting unknown
was an intentional loss of coverage compared with the earlier recovery. Alongside
`memory5`, the constant loop failed explicitly at a budget of `30` in both modes,
giving six archived unknown/no-certificate configurations, all under LR.
More budget is not a general precision repair, and an unknown result does not
establish concrete nontermination. The
[independent oracle results](../audit/2026-10-25/frontier-repair/oracle-results.json)
separately record a repeating concrete state for the constant-loop fixture.
Integrated logs remain separate from the immutable historical audit artifacts.

**Word-memory model v3.** With the later memory repair, analysis and count tests
complete `memory5` with five body traversals and six condition checks, and
`mainwhile` with three body traversals, four checks and one return from `loop`
to `main`, in both graph modes. Completion still requires exhausting all feasible
frontiers; the old stability predicates have not been restored. The separate
[CLI archive](../audit/2026-10-25/memory-repair/cli-results.json) records 24
successful supplier/replay configurations: the preceding four positive
fixtures plus `memory5` and `mainwhile`, under both arbiters and graph modes.
Both constant-loop configurations still return explicit unknown without a
certificate. The [count comparison](../audit/2026-10-25/memory-repair/count-comparisons.json)
shows exact original-graph positive maps. Its
[expected counts](../audit/2026-10-25/memory-repair/oracle-results.json) come from
the independent singleton interpreter for five standalone fixtures and a
separately hand-derived one-call trace for `mainwhile`; the Python interpreter
does not support calls. Source identification and the complete regression run
are recorded in the [manifest](../audit/2026-10-25/memory-repair/manifest.json)
and [passing full regression log](../audit/2026-10-25/memory-repair/regression.log).

The earlier self-edge regression used parsed branch relations assembled into
an explicit structured CFG because the legacy `MOP` frontend did not reconstruct
that conditional self-targeting branch. Model v9 supersedes that limitation:
the production frontend constructs its empty-body loop and the current tests
exercise that path. Historical archives above retain their original snapshots.

These finite checks establish behavior on their fixtures. General correctness
still requires sound instruction and memory semantics, complete branch/return
coverage, frontier-preserving pipeline operations, safe count composition and
the graph-to-LP mapping. Exact LP certificate checking establishes optimality
for its input model; it cannot repair an underestimated capacity upstream.
