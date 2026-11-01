# Conservative fetch timing in the sequential model

The [Rocq machine-event development](../formal/LR_MACHINE_EVENTS.md) now derives
the ordinary-segment scheduling equations and common ordered fetch/retirement
prefix from operational occupancy, arbitration and reservation rules. Its
cache/service product and retiming theorems mechanize the corresponding LR
clock argument. The local-emission proof now identifies each round's issued
and retired occurrences with the timestamp observation word. Live-snapshot
support derives successful expansion, and concrete/must cache lookups derive
the respective fetch-delay bits. The observed ordinary-segment theorem
composes them into a clock/envelope bound without separate whole-word,
classification-equality or snapshot-success premises. Its trace uses only the
issued prefix; the proved restriction preserves every emitted observation
without requiring future fetch classifications. Instrumentation
preserves existing finite runs over the derived events; it does not prove
pending-service completion or existence of a cache-consistent schedule.

The control metadata projection now proves fresh-fetch gating, flush
isolation and stopping at selected completion. Snapshot ownership distinguishes
old Done slots from the selected completion awaiting synchronization. Flush
discards ownership without undoing earlier fetch effects. The selected join
and subsequent continuation preserve the complete LR service state. Gated
rounds rebase Ready/old-Done cache copies to the current cache while preserving
live snapshot ownership. These facts require no producer-correctness premise.
The control-timing theorem now derives the selected phase and total completion
rounds from the scheduler, then composes cache-derived delay classifications
with LR service to derive endpoint coverage from entry coverage. Actual and
calculated suffix lengths can differ and need not be ordered. The isolated
stage rank 4/3/2/1 counts logical steps, not physical instruction cost.
The remaining task/resource-mask and ISA correspondence must connect reachable
execution to the local rules, including the first Haskell selection update
before flush and the ideal flush-before-drain projection. Compatible finite
schedules remain premises; arbitrary serialized vectors are not admitted.

This argument connects the coordinated must-cache calculation to a complete
execution-time bound for the current **phase-independent, blocking service**
configuration. It covers the admitted instruction subset, three pipeline
slots, unit decode/execute/commit stages and the existing control-flush rule.
The configured service bound is `d = 3`; the calculation below holds for a
fixed integer `d >= 1`. This is a service-event bound, not a constant cost
assigned to each instruction. This includes the current blocking LR
instantiation: its calculated previous finish is no later than the next
arrival, so the calculated recurrence gives `d = Theta + 1/rho = 3` for unit
requests. The reference service may finish earlier than its per-event bound.
A general LR contract instead gives absolute finish envelopes. The separate
[LR composition argument](LR_COMPOSITION_ARGUMENT.md) extends this scheduler
calculation to those histories using a joint envelope/proof-clock induction;
concrete blocking alone does not imply a per-event response bound of
`Theta + 1/rho`. That extension is implemented with exact rational service
parameters and outward integer rounding in model v21.
General overlapping-request LR construction is also outside this argument. The
optional phase-dependent TDM comparator is outside this theorem and is not
required for the LR route.

The thesis specifies must-only instruction-cache analysis on pp.122–124 and
the hit/otherwise-miss fetch rule on pp.133–134. It requires retaining every
incoming hybrid state on p.138. The article assumes a timing-compositional
architecture on p.519 and uses that assumption when extracting cost maxima
on p.520. Thesis p.72 describes the pipeline development as semi-formal;
determinism alone is not a derivation of timing containment. The following
scheduler calculation makes the relevant composition property explicit for
the implemented restricted model.

The initialization, scalar and cache-resource premises are supplied by the
[initialization contract](INITIALIZATION_CONTRACT.md),
[instruction-transformer contract](INSTRUCTION_TRANSFORMER_CONTRACT.md) and
[retirement/import argument](PIPELINE_TRANSFORMER_CONTRACT.md#retirement-and-import-resource-containment-model-v20).
In particular, all instruction-memory copies share the source-loaded image,
and a resource join may forget residency promises without adding false ones.

## Logical rounds and event times

A logical round is one application of `stepAlternatives`. It advances each
coordinate once; its elapsed model time can exceed one cycle when a new
instruction fetch requires service. Logical rounds are proof indices, not
new state fields or traversal counters.

The timed comparison below observes corresponding instruction completions,
with each execution using its own logical rounds. A concrete hit and a
calculated miss can occupy different internal stages after a primitive
update. The recurrence relates their completion observations; it does not
require equal stage labels after each update. The
[semantic interface](CALCULATIONAL_PIPELINE_AUDIT.md) distinguishes these
observations from primitive resource-transformer containment and states the
coherence used when continuing through annotations.

First consider an ordinary sequential segment starting with empty slots, and
number its issued instructions `i = 0,1,...`. Define:

- `I_i`: the round that issues instruction `i`;
- `D_i`: the round whose successful decode places `i` in EX;
- `W_i`: the round that completes `i` in WB;
- `h_i`: zero for hit handling, one for the extra FI completion round used by
  conservative miss handling;
- `R_i`: the canonical register resources reserved by `operators i`.

For existing predecessors, the stage rules give

```text
I_0 = 0,
I_i = max(I_(i-1) + 1, W_(i-3) + 1),

D_i = max(I_i + 1 + h_i,
          D_(i-1) + 1,
          { W_j + 1 | j < i and R_j intersects R_i }),

W_i = D_i + 2.
```

Terms with nonexistent predecessors are omitted. These are event recurrences
for the declared pipeline, not assumed durations of opcodes:

1. `priority` and the three slots permit one fetch per round. In-order WB
   releases a reusable slot for the next round, producing the issue equation.
2. A hit enters DI immediately. A miss takes one further FI completion round.
   Since `I_(i+1) >= I_i+1` and `h_i` is zero or one, younger instructions
   cannot become decode-ready before older ones. `stalled ... DI` selects
   the oldest ready occurrence. A successful decode reserves `R_i`; a
   conflicting reservation is released at the older WB and is available on
   the following round. These give the decode equation.
3. At most one instruction leaves DI per round. Unit EX and MEM transitions
   therefore cause no further reachable EX conflict; WB occurs two rounds
   after successful decode. This is the model's rule for all admitted
   ordinary instruction families, including word-memory operations. It is
   not an assertion about their latencies on other machines.

The resource sets are fixed by the instructions and aliases, not by numeric
operand values. The separately established scalar/guard containment argument
selects the same feasible architectural instruction sequence. Unsupported
effects and unresolved destinations produce Unknown rather than an accepted
timing result. Diagnostic library-duration pseudo-instructions are not in
this source-level theorem.

All recurrence operations are maxima and addition of nonnegative constants.
Induction on instruction order proves that increasing any `h_i` cannot
decrease any `I_i`, `D_i` or `W_i`.

## Fetch-prefix preservation

Comparing scheduler times is useful only if the cache analyses refer to the
same sequence of accesses. Here this follows from the three-slot scheduler,
rather than being inferred from equal retired instruction traces alone.

The recurrences imply `W_i >= I_i+3` and `W_i >= W_(i-1)+1`. Expanding the
issue equation gives

```text
I_(i+2) = max(I_i+2, W_(i-3)+3, W_(i-2)+2, W_(i-1)+1) <= W_i,
I_(i+3) >= W_i+1.
```

Thus, at ordinary retirement `i`, exactly the next two instructions have
also issued, whenever their opcodes exist. Their stages can differ, but the
issued address prefix cannot. An unavailable fetch-ahead word truncates this
prefix at the same place in both runs: the immutable image is the same,
`fetchInstrAlternatives` commits no access for an unavailable word, and no
later sequential word can issue past it.

In fact the issue equation gives `I_(i+3) = W_i+1`. A same-round fetch commits
before the retirement join (`cacheToContext` precedes `isDone`). Thus the
access/join order is `I_0,I_1,I_2,J_0,I_3,J_1,I_4,J_2,...`, where `J_i`
is the resource boundary at retirement `i`. This order was derived for
arbitrary hit/miss bits; it does not assume cache containment. We can now
induct over it to establish cache containment, using concrete cache identity
at `J_i` and the extensive abstract join there, and only then compare the
resulting hit/miss bits. This avoids a circular timing/cache argument.

Control instructions terminate a segment. If its final control instruction
has index `b > 0`, the preceding ordinary retirement has already issued
through `b+1`. At selection, `b` is therefore in the pipeline.
`deferControlFetchBy` prevents fresh issues; `flush` discards younger tasks
while preserving effects of accesses already issued. The fixed fetch prefix
for this segment ends at `b+1`, subject to the same image truncation. When
`b = 0`, only the control instruction itself issues.

The control instruction's own decode/WB equations still hold. Younger
instructions cannot win arbitration against it or reserve its resources
before it decodes; they cannot delay its unit EX/MEM stages. All older tasks
have retired when it is selected, so clearing demand during flush removes
no outstanding older dependency. Its computed PC becomes available at WB.
The next segment starts with that completed slot and otherwise Ready slots,
which has the same issue availability as the initial empty pipeline.

`PipelineControlTiming` makes the timing calculation precise for the ideal
schedule projection. At a later selection, the branch is at DI, EX or MEM;
the fetch-ready law excludes FI. Its remaining rank is respectively 3, 2 or 1,
and adding the completed prefix rounds gives `W_b+1`. An initial branch has
one issue round followed by rank 3 on a hit or rank 4 on a miss. The selected
guards do not depend on younger schedule entries. Connecting this projection
to Haskell still requires the first update-before-flush round and reachable
task/resource invariants; the stage count alone is not elapsed-time soundness.

The LR composition uses total rounds and the retained common request prefix.
It does not compare the suffixes separately. For example, weakening the first
fetch from hit to miss leaves the selected branch at MEM rather than EX when
its predecessor retires: suffixes take 1 rather than 2 rounds, while total
completion clocks increase from 8 to 10. Both configurations obey the same
declared fixed-service model. This is a regression witness, not an assumption
about all actual LR responses.

Consequently both cache histories contain the same ordered accesses and the
same resource-synchronization boundaries. This includes fetched instructions
later flushed; they are not silently removed from the cache history.

## From must facts to a complete timing bound

Use an ordinary concrete LRU cache for the reference resource state and the
declared coordinated scheduler for its timing. Along the common access
sequence, calculated cache-update containment and retirement-join
extensiveness preserve the concrete cache in the must concretization.
Therefore, at each issued access:

```text
abstract guaranteed hit => concrete hit,
no abstract guarantee  => concrete hit or concrete miss,
h_concrete <= h_abstract.
```

The second case does not assert a definite concrete miss. It permits the
abstract calculation to delay a hit using its conservative FI/service rule.
The recurrence proves that this permitted delay cannot improve the segment's
logical completion round.

For the configured blocking service, `timeToContext` advances the global
clock by one unless that round starts a miss, in which case it advances by
`d`. At most one fresh fetch occurs; an old FI stall completes without a
second access. All other coordinates advance once in the round, and the
clock jump supplies the remaining blocking delay. Thus, after round `r`,

```text
t(r) - t_entry = r + 1 + (d - 1) * M(r),
```

where `M(r)` counts all issued misses through that round, including any
whose tasks will be flushed. The fixed fetch prefix at the compared
retirement gives `M_concrete <= M_abstract`; the recurrence gives
`W_concrete <= W_abstract`. Since `d-1 >= 0`, the abstract segment's elapsed
time bounds the reference segment's elapsed time. The same conclusion holds
if the reference service completes sooner than its declared bound, because
each corresponding blocking round then costs at most `d`.

Control completion resets slot availability and supplies the checked
continuation. Induction over these segments proves, for every permitted
complete execution following a covered architectural trace,

```text
time(reference execution) <= elapsed(coordinated abstract execution).
```

This establishes the required no-improvement property for conservative
fetch handling in this restricted phase-independent model. It does not
postulate that cache containment alone orders timed hybrid states, and it
does not replace collecting union by a maximum-cost continuation.

## Transport through invariant checking

The recurrence applies to coherent histories originating at the loader. It
is not a characterization of arbitrary serialized task vectors. Steps,
ordered retirement, resource import and control flush preserve that history.
`prepareBranch` refreshes operands/projections without changing the selected
task's stage or timing property. Numeric widening may add feasible value
outcomes, but the sufficient `stateIncludedFor` check retains the exact cache,
scheduling, reservation and pending-task structure.

Initial inclusion and every program-derived edge's closure therefore allow
the history to continue through supplied annotations. Normalization changes
only the origin of clocks, ranks of occurrence names and irrelevant
metadata. The existing translation and renaming laws let successive local
representatives be lifted to one continuous timing history. No local
iteration or new certificate field is needed for this induction.
This uses coverage of a coherent continuation by the supplied annotation;
representation admission alone does not assert that every annotation is
reachable. The [semantic interface](CALCULATIONAL_PIPELINE_AUDIT.md) spells
out this distinction and the permitted numeric widening.

Compare **complete elapsed times**, rather than subtracting unrelated
concrete and abstract endpoint bounds. For example, an existing four-MOV
witness has retirement clocks `[4,5,6,8]` with all four initial promises and
`[6,7,9,10]` after forgetting one. The final retirement interval shrinks
from two to one, while complete time and accumulated charge increase.
The theorem neither requires nor uses per-edge elapsed-time monotonicity.

For the coherent abstract history, the existing ledger supplies
`q_j = max(t_j-t_(j-1), taskCost_j)`. Its differences telescope within that
one history. Checked arc bounds and edge maxima then give

```text
time(reference execution)
  <= elapsed(coordinated abstract execution)
  <= sum_j q_j
  <= sum_e C_e * n_e
  <= B.
```

The count evidence establishes the traversal capacities and termination;
source/CFG correspondence establishes flow conservation; exact LP duality
gives the last inequality. Fixed-point stabilization supplies no traversal
bound. The consumer checks the existing local obligations once, independently
of the producer's convergence and optimization.

## Validation and limits

`TimingRecurrenceTests` records actual issue, decode and WB events, compares
them with an independent evaluation of these recurrences, and checks the
fixed-service clock equation. It compares the final complete CPU with the
ordinary interpreter, exercises cache promise subsets and register-dependency
patterns, and preserves the nonmonotone-interval witness. These tests check
implementation correspondence; the quantified argument is the induction
above, not enumeration of those fixtures.

The argument depends on the stated stage durations, three slots, in-order
arbitration, canonical reservations, blocking service and flush protocol.
Changing these requires revisiting the recurrences. It does not cover a
phase-dependent service: in TDM, `d` varies with issue time and the clock
equation cannot use a constant `d-1`. Monotone completion of an individual
TDM request does not establish this whole-pipeline property. General timing
composition for that optional mode remains a separate obligation; a timing
reversal alone would still not demonstrate an unsafe accepted WCET bound.

The current Rocq extension now derives a selected control's phase and drain
from finite observed prefixes in `PipelineSelectedPrefix`, without requiring
future retirement of flushed younger instructions. `LRPrefixControl` proves
the matching cache publication/discard observation and preserves the LR block
through the resulting idle/control event suffix. The computed rank measures
logical remaining stages; it is not an instruction cost and does not imply
that independently timed actual/calculated suffixes are ordered. Connecting
these causal prefixes to the total timing theorem and to the complete source
task transition remains part of the
[mechanization boundary](../formal/LR_MACHINE_EVENTS.md#selected-control-from-finite-prefixes).
