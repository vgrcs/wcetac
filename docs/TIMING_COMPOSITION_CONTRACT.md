# Transfer charges, dynamic flow and resource synchronization

This document records the ledger and flow repairs introduced from model v6
onward. Version-labelled repair and validation accounts below describe those
historical snapshots. The ledger still applies in **v21**: it preserves every
live configuration, and cost maxima are summaries rather than selectors of a
continuation. Its subject is composition of the calculated clock and LP charges.
The separate [scheduler](FETCH_TIMING_ARGUMENT.md) and
[LR envelope](LR_COMPOSITION_ARGUMENT.md) calculations establish actual complete
time containment for the supported blocking LR model. The
[calculational audit](CALCULATIONAL_PIPELINE_AUDIT.md) states their typed
interface and composition with this ledger. Physical-hardware applicability
is outside the current objectives.

Model v7 retains this ledger and removes automatic library substitutions at the
source boundary. Calls now use supplied bodies; unresolved targets give Unknown.
The internal pseudo-instruction charge observations below remain valid as
diagnostics, not as semantics for source-level library calls.
Model v8 additionally restores a common resource boundary for grouped and
separate instruction execution. Model v9 additionally distinguishes dynamic
instruction occurrences and preserves explicit control-transfer boundaries.
Model v10 additionally normalizes register identities and imports the PC operand
from the selected instruction occurrence.
Model v11 shares the admitted ALU forms across dependencies and writes, and
connects complement, bit clear and supported conditional copies to the existing
word/guard transformers.
Model v12 corrects the union of feasible sparse branch projections and gives
missing comparison metadata an explicit Unknown diagnostic. It preserves the
live-path ownership and timing composition here; see the
[guard contract](GUARD_PROJECTION_CONTRACT.md) for the derivation and scope.
Model v13 repairs CFG continuation factoring; the
[local trace argument](ANALYZER_SOUNDNESS.md#exact-cfg-continuations-model-v13)
preserves branch prefixes and endpoints while leaving this timing ledger intact.
The v6 archive below remains evidence for its recorded source snapshot, not a
validation record for later models. Default reference replay and opt-in local
checking remain distinct; the latter is described in the
[one-pass contract](ONE_PASS_CERTIFICATE_CONTRACT.md).

## Timing premise and state-dependent costs, model v18

The timing property is calculated from the incoming pipeline, cache and resource
state. It is not an intrinsic constant attached to an opcode. Thesis p.12
describes flow-, path- and context-sensitive timing; the constants `c_k` in
equation (7.5), p.148, are the derived program-label bounds held fixed during
LP optimization. The current implementation derives edge coefficients from
checked occurrence/context charges instead.

The article calls the chosen architecture timing-compositional (p.519) and
uses that premise when taking the maximum of local observations `{11,9,9,9}`
(p.520). This is a premise of the declared machine model. It does not eliminate
the collecting state domain: thesis pp.138–139 and article p.519 explicitly
retain all arriving hybrid states, even with that architectural premise.
Functional composition of the lifted state transformers and composition of
numerical timing bounds have different roles.

For TDM, completion is the first service slot at or after arrival, plus one
cycle. It is monotone in arrival, although the delay alternates between one
and two cycles. Translating every clock by an even integer translates the
completion by the same amount. These component facts justify the existing
phase-preserving quotient; they do not select a representative pipeline
alternative by its elapsed cost.

The [pipeline transformer contract](PIPELINE_TRANSFORMER_CONTRACT.md) connects
these facts to the stage/resource protocol and identifies its remaining
premises. Model v18 repairs premature control-target fetch: control resolution
must precede issuing its continuation. Changed cache/timing evidence requires
regeneration; the certificate model includes `control-fetch1`.

## Coordinated must-cache calculation, model v20

The thesis implements only must analysis for the LRU instruction cache
(pp.122–124). Its fetch rule (p.133) uses a guaranteed hit when available and
otherwise the abstract miss/service treatment. Cache and pipeline resources
are updated together, yielding one calculated continuation per complete input.
Incoming hybrid states at control-flow joins remain separate (p.138).

Model v20 restores that rule. The v19 may-residency field and automatic splitting
of unproved hits into two timed continuations were an experimental departure
from this argument, and are removed. Missing must information is not a proof
of concrete absence. The conservative timing treatment must be interpreted
through the declared timing abstraction and composition premise, rather than
an invented requirement that every concrete hit have identical abstract clock
coordinates.

The earlier four-MOV TDM observation remains specific to the explicit slot-based
scheduler. It did not demonstrate an unsafe accepted bound or invalidate the
LR-server abstraction. TDM's `arrival mod frame` is from the multicore resource
model (§8.5, p.176), not an intrinsic single-core pipeline mechanism. LR service
abstraction avoids enumerating cross-core instruction interleavings. Model v21
supplies the blocking LR envelope composition; general overlapping local
requests remain outside that result.

Each retained input still owns its full continuation and state-dependent charge.
The retirement ledger covers the calculated clock advance; those advances
compose by telescoping. Checked edge coefficients bound every retained local
charge, and the count/LP arguments remain separate. The [pipeline contract](PIPELINE_TRANSFORMER_CONTRACT.md)
records the timing-transformer correspondence premise needed to connect this
calculated execution to the admitted concrete model.

## Resource synchronization, model v8

The thesis specifies a least upper bound between top-level resources and store
buffers after every instruction (§6.3, p.77), places those joins inside the
pipeline transformer (§6.8.1, p.128), and defines
`dataFlow = updateCPU . FP# . updateHS` (§6.8.2, p.139).

The earlier implementation treated two boundaries differently. `isDone`
returned the retiring task with `taskMemory = join currentMemory taskMemory`.
Inside a `Cons`, `squash` imported that joined memory before the next
instruction. Across separate transfers, `update` exported it to
`Core.instrMem`, but `merge` resumed `PState.mem` without importing that field.
Additionally, the loader populated `PState.mem` without initializing
`Core.instrMem`. The observed grouped/separate cache difference established
inconsistent resource synchronization. It did not establish an unsafe bound:
the joined cache is not an untouched older snapshot, and different estimates
alone do not prove an underbound.

Model v8 preserves the retirement cache join and implements the same resource
export/import for every completed instruction:

- The loader initializes both global and pipeline instruction memory.
- `update` exports the completed task's registers, committed data memory and
  joined instruction memory into its own CPU.
- `importResources` imports those three resources and the CPU's analysis flags
  into the endpoint before the next instruction. It preserves the endpoint's
  pipeline coordinates, clock, targets, resource demand and busy-period state.
- Both `merge` and grouped `collection` use this import. Model v8 kept a
  separate graph-edge infeasibility cleanup; model v9 removes that blanket
  cleanup. Resource import does not clear pending task flags or alter calling
  contexts.

Write `H(C)` for importing the resources of CPU `C` into its live endpoint,
`P_i` for completing instruction `i`, and `U(C,(t,p))` for exporting its
returned task and endpoint through `update`. The common instruction boundary is

```text
F_i(C) = U(C, P_i(H(C))).
```

For feasible straight-line instructions with the same occurrence targets and
unchanged graph-edge control handling, grouped execution now applies these
same `F_i` operations in order. Parenthesizing `F_n . ... . F_1` differently
does not change the composition. Resource synchronization does not advance the
clock; identical completion observations therefore give identical summed
retirement charges. This is correspondence with the thesis's composition,
conditional on the reused instruction/pipeline transformers. It is not a new
independent foundation for their soundness.

Two scope distinctions matter. First, the outer pipeline lattice is a powerset
of hybrid states ordered by inclusion (thesis p.128). Replacing a singleton
hybrid state with one having a joined cache is not automatically extensive in
that outer order. The resource join belongs to the prescribed transformer;
its name alone does not prove arbitrary replacements sound. Second, graph-edge
normalization and pending guard flags from overlapping instructions can affect full CFG execution.
The common resource boundary alone does not establish general reduced/unreduced
trace equality. Model v9 addresses the specific occurrence and control-boundary
issues below, while full source/CFG correspondence remains a separate premise.

The model-v8 complete regression suite passed, including independent CLI generation
and replay. [`TransferTimingTests`](../tests/TransferTimingTests.hs) compares
complete serialized states, chronological histories and charges across all
partitions of selected straight-line sequences, including dependent reads and
writes and resumed continuations, under both arbiters. It also checks coherent
loader/global cache ownership and preservation of pending infeasibility flags
by the pure resource import. The original two-instruction fixture failed the
complete-state comparison before this repair. These checks support the stated
composition correspondence; they do not establish the separate machine or
whole-CFG premises.

## Instruction occurrences and control boundaries, model v9

An instruction's syntax is not its execution identity. Model v9 assigns each
issued task `InstructionOccurrence { occurrenceAddress, occurrenceSerial }`.
The address is its original fetch address, never its computed successor; the
unbounded integer serial comes from `PState.nextIssue`, advanced once for each
new fetch. Ready slots have no occurrence. An existing miss progressing to
decode does not allocate another identity. A branch may change `taskNextPc`
without changing either occurrence field.

`Interpreter.collection` computes source addresses from the relation's source
and the instruction's position, rather than the first equal instruction.
`selectOccurrence` selects the oldest pending occurrence at that address,
checks the opcode, and excludes already retired writebacks. If a new fetch is
needed, the actual fetch address must agree. Targets, completion matching,
retirement-charge attribution and flush preservation use the full identity.
Conflicting stage requests use issue serial order; addresses and branch
destinations cannot order overlapping loop iterations. Checks prevent a
requested instruction from overtaking an older pending occurrence.

Graph-edge entry no longer clears infeasibility from every pending task.
The thesis's in-order model has no branch prediction (§6.8, p.126); pending
instructions arise through sequential fetch ahead and pipeline overlap.
`prepareBranch` refreshes only the selected conditional occurrence from the
imported CPSR and its immutable source address plus four. If it already passed
EX through pipeline overlap, its buffered guard result is reevaluated through
the existing instruction transformer. That reevaluation preserves its stage, original cost
and pipeline clock; it is an abstract guard specialization, not another
execution-stage cycle. Other pending task metadata is preserved. Thus a
complementary path cannot reuse the preceding path's buffered guard result.

`IR.transform` now contracts only relations adjacent both in graph labels and
in physical instruction positions. It checks every instruction in an expression
for control transfers and keeps branches, calls and `Ldmfd` returns loading PC
as separate transfers. The public simulation boundary also requires control
transfers to stand alone. Consequently a retained straight-line block applies
the same per-instruction transformer sequence without moving guard selection
or call/return handling inside that block. For each eligible `Seq` contraction,
the export/import sequence is identical and allocation of occurrences is
unchanged by regrouping. The retained control boundaries keep guard selection
in the same place. The local composition result is associativity of those
common transformers, conditional on their individual correspondence with the
thesis; it is not an independent simulation proof.

The domain-theoretic argument remains the thesis's powerset lifting and
transformer composition (§6.8, pp.128,138–139). Occurrence fields are auxiliary
execution bookkeeping, not program values or a replacement for the domain
order. Their identity is preserved in state equality and certificate evidence.
The instruction transformers, including prescribed resource joins, compose in
source order; alternatives still combine by the collecting join. Neither issue
order nor elapsed cost selects one alternative as representative of others.
This does not introduce or establish a new fixed-point algorithm: the active
frontier remains bounded exploration, and complete correspondence of the
underlying stage/guard transformers and source CFG still requires proof.

The regressions cover identical additions at different addresses across every
grouping, exact endpoints/histories/charges, distinct serials, finite loops in
both graph modes, guard specialization and explicit control boundaries. A
self-targeting conditional branch now becomes an empty-body loop through the
production frontend. Definite exit, definite looping and uncertain inputs are
tested in both graph modes. A live infinite alternative prevents a finite
result until the budget produces `LOOP BOUND UNKNOWN`; the old stale-continuation
case produced `CONTROL FLOW UNKNOWN`. An unconditional self-target branch
instead reports `LOOP BOUND UNKNOWN` before graph construction: its reachability
must be resolved before a finite bound can be justified. This avoids the prior
graph-builder divergence without inventing an exit. General cycle reconstruction
remains open. The model-v9 full regression suite passes, including independent
CLI generation and replay.

## Register identity and operand import, model v10

The [local alias and PC argument](ANALYZER_SOUNDNESS.md#register-identity-and-pc-operands-model-v10)
identifies the input environment of each instruction transformer. Every spelling
of a physical register uses the same canonical array index, map key and hazard
bit. Reading, writing and forgetting projections are invariant under replacing
a name with its canonical form; canonicalization does not perform an abstract
join or choose between values.

The thesis's fetch rule (§6.8, p.133) places `address + 4` in the instruction's
buffer. `decodeOperands` now preserves that rule using immutable occurrence
identity, for both fresh decode and retries. Ordinary operands still read the
current imported register file; `R15` reads the occurrence address plus four.
Neither a later fetch nor the previous retirement can replace that operand.
Missing identity, unaligned addresses and unrepresentable increments yield
`Unknown`. `prepareBranch` uses the same checked address rule.

Thus each eligible grouped or separate transfer applies the same operand import
before the same instruction transformer, followed by the established resource
export/import. Associativity of this common composition still justifies the
permitted straight-line regrouping. The step supplies the operand environment
required by the existing transformer containment argument; it does not establish
the remaining dispatch, initialization or flag premises. PC comparisons remain
unsupported by the projection transformer, while explicit PC destinations and
returns retain their continuation checks. The active frontier, LR formulas and
completion convention are unchanged by that repair. The v10 full regression suite
passes, including PC operands across warm/cold fetches, decode retries, grouping
and repeated occurrences, plus fresh certificate generation and replay.

## Instruction effects at resource boundaries, model v16

Importing current resources at MEM is necessary but does not alone justify
exporting every operand buffer entry. A buffered read may predate another
instruction's metadata update. The [instruction-effect contract](INSTRUCTION_TRANSFORMER_CONTRACT.md)
therefore commits only actual writes and forgets historical load provenance in
buffered results. This preserves the numerical effects while preventing stale
source operands or comparison metadata from being restored. Fresh scalar loads
establish provenance from current memory. The common instruction boundary and
timing charge are retained; complete scheduler and timing correspondence remain
separate premises.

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
sorting or joining invariant histories. Model v9 matches each writeback to its
exact address/serial occurrence as well as its instruction syntax, so equal
instructions in one block contribute separate retirement charges.

Consequently, by addition and telescoping,

```text
Q >= sum(i=1..m) (t_i - t_(i-1)) = t_m - t_0,
Q >= sum(i=1..m) r_i.
```

These are **two independent inequalities**. They do not prove that `Q` covers
a hardware duration formed by adding missing library time to the simulator
clock. In particular, existing summary instructions such as `Printf (Con 10)`
increase the task counter without spending ten execution-stage ticks. The
ledger retains their task charges; it does not establish the annotations'
correctness. These diagnostic pseudo-instructions have been outside the
admitted source route since v7 and are not premises of the v21 LR theorem.

The current sequential transfer does not reset `simtime`: resource import,
complementary-path refinement, context updates and `Container.store` preserve
it. The returned endpoint is the input to the next transfer. The clock metric
ends at the modeled top-level return's writeback. A different declared
completion/drain convention would require its own argument.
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

## ALU transformer composition, model v11

The [ALU family table and local argument](ANALYZER_SOUNDNESS.md#alu-operand-coverage-model-v11)
identify the additional supported forms and their containment premises. For an
admitted instruction, `aluOperands` gives canonical dependencies and potential
destinations. Decode imports those dependencies using the v10 operand rule;
execution applies the appropriate word or guard transformer; retirement removes
obsolete constraints on the destinations before the usual resource update.
Predicated moves include CPSR and the old destination among the dependencies,
because either the assigned value or the previous value can be the result.

For any represented initialized input, exact signed complement followed by the
known-bit AND abstraction contains every concrete BIC result. Conditional copies
contain every concrete result when the comparison metadata covers all predicate
outcomes. Forgetting constraints on every potential destination weakens the
state, so it cannot remove a result even when that execution skips the write.
Canonical register access and the common per-instruction import/export then
compose these local results with the same resource transformer as earlier
models. Grouping a straight-line sequence changes only the parenthesization of
those transfers, subject to the existing explicit control boundaries.

The newly connected forms use the existing ALU cost path and retirement-charge
ledger. This extends value/dispatch coverage; it introduces no new timing rule
or hardware completion claim. Complete flags, ISA restrictions, initialization
and CFG correspondence remain premises. That repair left the bounded frontier
and then-deferred LR work unchanged. The full v11 regression suite passes,
including grouping partitions, both graph modes, independent certificate generation/replay and
v10 incompatibility. Branch-complement completeness remains a correspondence
obligation beyond these ALU checks.

## Transport, replay and scope

`TimingEvidence` contains the entry and dynamic-pair cost map. The certificate
serializes it alongside invariants and counts. Consumer replay regenerates all
of those fields from source before reconstructing the same LP and checking
the witness without optimization. Changes to the entry or cost map are detected.
Model v13 added `cfg-continuations1` to the retained guard,
ALU, register-alias, PC-operand, occurrence, control-boundary, resource-sync and
source-call markers. V12 and earlier packets require regeneration because
structured continuations and their execution evidence could change. That repair
added no task/state fields or binary tags. Its validation status is recorded with
the
[local trace argument](ANALYZER_SOUNDNESS.md#exact-cfg-continuations-model-v13).

The current model is v21. It binds the exact LR contract in
`certificateService` and requires v20 evidence to be regenerated. Its opt-in
local checker validates supplied closure/count evidence and reconstructs the
same charge/flow interface without reference replay or optimization. Current
validation is recorded in the [v21 audit](CALCULATIONAL_PIPELINE_AUDIT.md);
the historical archive below retains its original scope.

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
concrete execution or that all implemented machine transformers realize the
thesis's derived ISA semantics. Those component arguments and the v21
scheduler/LR calculation supply the separate interfaces for the declared model.
It is a written code-correspondence argument, not a mechanized proof.
Regression witnesses check its implementation boundaries; benchmarking is not
its foundation.
