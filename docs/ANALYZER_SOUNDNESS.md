# Whole-analyzer soundness obligations

The current analyzer has local mathematical arguments, regression witnesses and
explicit rejection gates. It does **not** yet have a complete proof that every
accepted result bounds every permitted execution. This document states that
target precisely and separates the links that still need proof. It complements
the manuscript [proof-to-code map](PROOF_CODE_MAP.md); it does not replace the
historical audit records or turn benchmark agreement into a theorem.
It describes the active [model-v6 implementation](../src/Analyzer/Serializer.hs).
Earlier memory/frontier archives identify their own models and remain historical
evidence, not validation of later source changes.
The [v4 validation manifest](../audit/2026-10-26/soundness-repair/manifest.json)
and [regression log](../audit/2026-10-26/soundness-repair/regression.log) identify
the preceding source snapshot. The subsequent
[plural-continuation contract](PIPELINE_ALTERNATIVES_CONTRACT.md) states the
v5 lifting argument and the separate live/evidence ownership rules.
The [v6 timing contract](TIMING_COMPOSITION_CONTRACT.md) adds the explicit
charge ledger and dynamic-flow composition argument.

## The claim to establish

Fix an assembly program `P`, an initial-state set `I`, a machine model `M`, and
a graph/reduction mode. The machine model must specify word arithmetic, memory,
flags, instruction effects, pipeline rules, cache behavior, arbitration and the
clock origin. A physical ARM implementation satisfies this specification only
after a separate hardware correspondence argument.

The desired result is:

> If the analyzer and certificate checker accept with bound `B`, every execution
> of `P` from `I` allowed by `M` terminates, and its elapsed time is at most `B`.

For a complete concrete execution `tau`, let `d(tau)` count actual transfer
occurrences. A sufficient proof chain for the active edge-variable LP is:

```text
initial-state coverage
  + sound instruction, memory, flag, cache and pipeline transitions
  + complete control-flow/return coverage
  + complete finite exploration
      => every concrete execution has a represented complete abstract path

represented path + correct count composition
      => d(tau) is bounded by the generated capacities

correct graph mapping and entry/exit equations
      => d(tau) is feasible for the generated LP

conservative timing charges and complete attribution
      => elapsed(tau) <= c^T d(tau)

exact feasible dual certificate with objective B
      => c^T d(tau) <= B
```

The final two inequalities give the time bound. They are different obligations:
an exact optimum for an incorrectly constructed objective is insufficient.
Integer optima or total unimodularity are not required for this upper-bound
argument. A continuous relaxation is acceptable if it includes every execution
vector and its objective bounds that execution's time.

Termination needs its own coverage premise. A completed finite worklist rules
out an infinite concrete execution only if every concrete step is simulated,
no feasible continuation was discarded, and no concrete divergence is hidden
inside one abstract transfer. An exploration budget by itself proves neither
termination nor nontermination. Exhaustion is an unknown result.

## Declared timing scope

The supplied article's experimental machine has a sufficiently large private
data memory, a shared instruction SRAM, blocking instruction requests, two TDM
slots and one slot allocated to each core. A request occupies one cycle; its LR
parameters are latency `1` and rate `1/2` (article §6.3, pp.530–531). This explains
why the implementation applies shared-bus arbitration to instruction-cache
misses rather than ordinary private data accesses. It does not justify using
that timing for a machine with shared data interference, variable-latency DRAM,
multiple outstanding requests or unsupported instructions.

[`PipelineModel`](../src/Analyzer/PipelineModel.hs) fixes those parameters. The
loader starts the modeled clock at zero; TDM's phase-sensitive calculation uses
that clock and the assigned slot. An arbitrary release phase is not implicitly
covered by a calculation for one initial phase. To claim that larger initial
set, analysis must include its phases or prove a separate phase-independent
upper bound.

The active pipeline still needs a concrete specification of stage occupancy,
hazard ordering, cache effects and branch flushes. The article's instruction
composition assumption (especially §4.1, p.519) is a premise to discharge for
this implementation, not a consequence of using the `Cost` class.

## Blocking bus-delay argument and executable gates

For a request with arrival `a`, previous completion bound `f`, request size one,
latency `Theta = 1` and rate `rho = 1/2`, article equations (19)–(20), p.528 give

```text
finish <= max(a + Theta, f) + 1/rho.
```

The supported blocking model requires `f <= a`. Consequently this expression
is `a + 3`. The current `sharedAccess` checks that premise and charges exactly
three LR cycles. It rejects overlapping requests instead of using the legacy
busy-period branch, whose stored finish did not match the displayed recurrence.
This restriction preserves the supported blocking calculation; it does not
implement general asynchronous LR service.

For TDM, let `s` be the core's slot and `p = a mod 2`. The first admissible
service start is `a + ((s - p) mod 2)`, and completion occurs one cycle later.
Thus the delay is one or two cycles. The implementation checks that the core
has a configured slot and evaluates that integer calculation. Clocks must be
finite, nonnegative integral values within `Int`; conversions to the existing
`Double` representation must be exact. Missing clocks, fractional values and
overlapping requests produce `TIMING UNKNOWN`. Stage charges, constant charges
and pipeline-clock increments check negative values and overflow.

A candidate invariant connecting this local rule to the scheduler is
`busytime <= simtime`. Initially both are zero. A new request receives those
values through `reset`; its miss becomes an `FI/Stalled` task, and
`timeToContext` advances the clock to at least that request's completion.
Other updates carry previous completion values. Establishing the invariant for
every permitted scheduling/flush transition, including the number and order
of requests issued in one step, remains a whole-pipeline proof obligation.
The runtime request gate ensures that a violation is rejected rather than
silently handled by a different service model.

[`TimingTests`](../tests/TimingTests.hs) enumerates both slots and all phases over
small clock ranges, comparing TDM with independently enumerated service slots;
it also checks LR's blocking delay and rejection at invalid/overflow/precision
boundaries. These are finite correspondence checks, not a proof of every
pipeline schedule or hardware service guarantee.

## Instruction values, memory and control flow

For each supported instruction, the necessary local property is concrete
successor containment under a declared concretization. Signed intervals here
represent sets of 32-bit bit patterns; signed and unsigned comparisons and
modular arithmetic must agree on those same sets. Constructors such as
`StdVal`, `RegVal` and `MemVal` do not justify different numeric meanings merely
because a generic join has different pattern matches.

The active [word transformers](../src/Analyzer/WordSemantics.hs) use known-bit
overapproximations for bitwise operations and explicit modular/signed shift
rules. The local arguments below establish containment under their input
contracts, without assuming endpoint monotonicity of AND, OR or XOR.
Register-controlled shift counts need the low byte of every
possible count; signed long multiplication must preserve both low and high
destination words. Unsupported or invalid operand forms must be rejected.
These local arguments must be connected to decoding, register aliases and the
actual instruction dispatch in
[`ARM5StagePipeline`](../src/Analyzer/ARM5StagePipeline.hs).

[`Arm.Register`](../src/Arm/Register.hs) now joins compatible numeric tags by
signed hull and projects them by signed intersection. At the register-file
join, an uninitialized marker combined with a numeric value yields the full
word range; an instruction cannot obtain zero merely by calling `fromValue`
on `Bottom`. Saved comparison projections represent constraints: a key missing
from one alternative cannot be retained as a constraint on their union.
The `CtrVal` relation flags are analyzer metadata, not a complete concrete ARM
CPSR representation. Their branch/refinement interpretation therefore still
needs its own simulation relation.

The [memory contract](MEMORY_UPDATE_CONTRACT.md) gives the initialized-word
containment argument for strong singleton stores, weak alternative-target
stores and committed-memory ownership. Its explicit alignment/address gates,
subword rejection, current-cell stack operations and load-provenance rules are
part of the scope. Uninitialized data is not a proof of a zero value; the
loader's explicit root-return sentinel is an initial-state convention. These
facts do not establish the entire register lattice or arbitrary ABI behavior.

Control-flow coverage must match the instruction result. A syntactic return
edge cannot justify ignoring a different loaded `PC`. The active
`transfFrontier` checks the feasible completed instruction's singleton `R15`
against its resolved destination, using the explicit zero sentinel for the
root exit. An ordinary `Ldmfd` without `PC` is a data transfer, not a return.
Retirement also distinguishes a PC read as an operand from the successor PC:
ordinary instructions preserve their sequential `taskNextPc`; explicit PC
writes and branches use their computed singleton destination. Otherwise an
operand snapshot could silently redirect execution when copied back.
These gates reject mismatches; complete parsing, CFG construction, branch and
calling-context correctness still need a correspondence proof.

## Local containment arguments for repaired values

The following arguments quantify over all valid input intervals, rather than
only the test samples. They are mathematical reviews of the functions just
named, not mechanically checked proofs of their compilation or of every
instruction calling them. Let `U = 2^32`, `H = 2^31`, and let `signed(w)` be the
two's-complement interpretation of a word. A valid interval `(l,u)` denotes
`{w | signed(l) <= signed(w) <= signed(u)}`. Inputs are initialized numeric
values unless the uninitialized case is explicitly discussed.

1. **Modular interval arithmetic.** Partition the mathematical integers into
   bands `[-H + kU, H-1 + kU]`. Within one band, signed word conversion is the
   monotone translation `z -> z-kU`. `machineRange` checks whether its endpoints
   lie in the same band; if so, converting them covers every intervening
   result. Otherwise it returns the full signed word range, which also covers
   every result. Addition and subtraction use the exact real-interval endpoint
   bounds; multiplication uses the minimum/maximum of the four rectangle
   corners. Absolute value includes zero when its input crosses zero. These
   mathematical ranges contain every integer result, so composing them with
   `machineRange` establishes modular result containment.

2. **Bitwise operations.** For an unsigned interval, all bits above the highest
   differing endpoint bit have one common prefix. Allowing every lower bit to
   vary therefore contains the interval. `knownBits` records forced-one bits
   `must` and possible-one bits `may`; signed intervals crossing zero are split
   into their two unsigned pieces, then combined by intersecting `must` and
   unioning `may`. For every represented word, `must` is a bitwise subset of
   that word, which is a subset of `may`. The AND/OR/XOR formulas follow their
   one-bit truth tables, so preserve this property for every operand pair.
   Finally, if the sign bit may be one, the least signed result sets it and
   leaves other optional bits zero; if the sign bit need not be one, the
   greatest result clears it and sets the other possible bits. These are
   exactly the signed hull endpoints used by `bitwiseWord`. Discarded bit or
   operand correlations can enlarge this hull, but cannot remove a result.

3. **Shifts.** For `0 <= n < 32`, left shift is multiplication by `2^n` modulo
   `U`, already covered by the modular argument. A logical right shift is
   monotone in unsigned order: splitting at the signed discontinuity, shifting
   each piece and taking their signed hull covers every result. Arithmetic
   right shift is signed floor division by `2^n`, a monotone function.
   Counts at least 32 yield zero for logical shifts and sign replication for
   arithmetic right shift. `registerShiftWord` enumerates every possible count
   modulo 256; a contiguous range of at least 256 integers contains every such
   residue. Since `256` divides `U`, this is the low byte even for negative
   signed representatives. The immediate dispatch separately enforces the
   supported textual ISA ranges: LSL `0..31`, LSR/ASR `1..32`. This is a
   value-result argument; it does not cover flag-setting variants or carry-out.

4. **Signed long multiplication.** Products of signed 32-bit operands fit in a
   signed 64-bit integer. The four endpoint products bound every operand pair.
   The low word is reduction modulo `U`; the high word is signed
   `floor(product/U)`, which is monotone and fits the signed 32-bit range.
   `multiplyLong` applies those two constructions. The pair of independent
   output intervals contains every concrete low/high pair, even though it
   forgets their correlation. Dispatch reads both operands before writing the
   two distinct canonical destinations. The argument assumes defined operand
   combinations of the declared instruction subset; it does not legalize
   architecturally unpredictable register combinations.

5. **Numeric tags and register alternatives.** Erasing a supported numeric tag
   leaves the same signed interval; `StdVal`/`CharVal` denote singletons.
   Numeric union is their signed hull, and numeric intersection is their exact
   interval intersection or guard `Bottom` when disjoint. Inclusion comparison
   is endpoint inclusion. These facts lift cellwise to initialized register
   files. At the separate register-alternative boundary, an uninitialized
   possibility combined with a numeric interval yields the full word range,
   so no possible word is lost. Two uninitialized markers remain a marker and
   cannot be numerically extracted. This is deliberately different from the
   empty-set `Bottom` used for infeasible guard projections; one global bottom
   law is not being asserted. Tag erasure proves numeric containment, not the
   validity of every retained provenance link during later refinement.

6. **Comparison metadata and predicated writes.** Interpret each relation bit
   as a may-property and each saved projection map as a conjunction of numeric
   restrictions, with a missing key meaning no restriction. OR of relation
   bits covers the union. For a key common to two maps, numeric hull covers
   both restrictions; dropping a key absent from either map avoids introducing
   a restriction on that alternative. The infeasibility flag can remain set
   for a union only when both inputs are infeasible. These justify the relevant
   `Control.join` rules under this interpretation. Given predicate-outcome
   coverage, `conditionalMove` retains the assigned value for a definitely
   taken write, the old value for a definitely skipped write, and their
   register-alternative union otherwise. Consequently it contains both
   concrete outcomes, including an uninitialized skipped destination.

7. **Forgetting obsolete projections.** A non-flag-setting write changes a
   register without changing the earlier comparison result. The old comparison
   constraint on that register no longer describes its current value. Deleting
   the destination from every saved projection weakens those conjunctions and
   cannot remove a state. `memoryInstr_` applies this forgetting to both the
   register file and pending stubs before retirement; predicated writes may
   forget even on a skipped outcome, which loses precision safely. The same
   argument justifies removing a load-origin link after an overlapping store.
   Correct identification of written registers and memory aliases remains a
   dispatch/ownership premise.

The flag argument does not treat `B` and `C` routing bits as hardware flags;
their preservation depends on the separate frontier protocol. Nor does it prove
that every `Cmp`/branch case constructs and consumes the required may-relations.
Canonical aliases, special registers, implicit flag updates, ISA operand
restrictions and instruction decoding belong to that remaining correspondence
work. The tests exercise these local lemmas and selected dispatch cases; the
general mathematical claims above come from the stated arguments.

## Path preservation and counts

The [count contract](LOOP_COUNT_CONTRACT.md) gives the conditional induction:
each active work item represents concrete prefixes and their cumulative edge
counts. Feasible transfers increment counts; alternatives retain their own
states and continuations; only completed paths contribute to the final
componentwise maximum. Nested iterations and successive calls compose actual
traversals rather than using abstract stabilization as an execution bound.

`Frontier.advance` requires one current pipeline state for each live path.
Sequential `Cons` execution returns an explicit final endpoint and separately
records every timing snapshot. Accumulated history is not fed back into the live
machine. This is why the old `merge` operation's selection of a maximum-cost
state must not be cited as an active pruning defect in this traversal. Any
future merging of live alternatives would need a complete-state simulation or
dominance theorem; equal elapsed costs alone do not supply one.

Model v5 exposes pointwise transfer and exploration over collections of complete
live alternatives. Each includes its own resources and call context; history
is returned separately. The low-level singleton adapter still requires one
state or identical copies: an ambiguous raw `Core.pipeline` list with joined
outer resources is not a collection of complete continuations. State equality
compares complete fields and ordered task slots. Register retirement uses the
current task's sequential post-state,
following the same ownership distinction as committed memory; it does not join
an overwritten register with its previous value.

The history still has a different obligation: retain all timing observations
needed by the LP, including branch destinations and call contexts. Exact state
comparison or structural deduplication can justify dropping an identical copy;
a scalar-cost comparison cannot establish equivalence of future states.
Reduced blocks also need an occurrence-preserving mapping back to source
instructions. The rejection of duplicate equal instructions in a `Cons` block
records an implementation limit, not a theorem about arbitrary reduced CFGs.
Dynamic occurrence identity remains open as well. A self-targeting conditional
branch can leave overlapping tasks with equal instruction syntax; the legacy
flush/matching logic can confuse their operand snapshots. The actual-PC gate
rejects the observed taken/complement destination mismatch as `CONTROL FLOW
UNKNOWN`. That rejection does not prove general occurrence correctness or full
self-loop support, even when a structured CFG is assembled explicitly.

There was also a concrete cache-propagation failure below the frontier. Start
with a full 1024-entry LRU cache ordered `0..1023` from youngest to oldest.
Fetching `1023` is a hit and should make it youngest; then fetching `1024`
should evict `1022`. The old `cacheToContext` looked for a hit task at `FI`,
although `fetchInstr` emitted it at `DI`, so the recency change was lost. The
next cache state incorrectly reported `1022` as a must-hit. This is a failed
cache containment property, not merely a difference in precision.

The repair identifies a newly issued fetch from the before/after task-stage
transition and commits its cache post-state, including hits and accesses whose
tasks are subsequently flushed. A previous miss progressing to decode is not
a new access and cannot replay an old snapshot. Ambiguous simultaneous fetches
are rejected. [`PipelineStateTests`](../tests/PipelineStateTests.hs) preserves
the concrete-LRU witness. This fixes that propagation case; it is not a proof
of the complete cache-transfer, speculation or pipeline-timing semantics.

## Timing-to-LP composition, model v6

The old node objective reconstructed charges through `ILP.convert`,
`maxCountAt`, PC ranges and return hooks. A cold first instruction advances
the simulator clock by 11 but records task cost 7, falsifying the proposed
local task-charge coverage lemma. More seriously, a return into a loop header
was absent from the static flow equalities. The resulting LP could force the
caller's tail counts to zero. A complete regression program received an exact
old LP certificate of **135**, below its terminal simulator clock of **408**
(**414** reduced) under LR arbitration. This supersedes the earlier audit's
statement that no accepted timing underbound had been demonstrated: the witness
is an internal underbound relative to the analyzer, not a hardware measurement.

Model v6 replaces that active mapping with an explicit ledger. Each retirement
is charged `max(clock advance, retired task cost)`; sequential charges are
summed, and the maximum transfer charge is recorded by its actual source and
destination. Dynamic return destinations are retained. The LP directly
multiplies those coefficients by matching edge counts, with nonnegative
capacities and flow conservation from the actual main entry to the root exit.
It no longer depends on `d0 = 1`, node-zero timing exceptions, inferred PC
ranges, or static return-to-exit edges. Helper-before-main layouts are supported
by this boundary. Legacy node-mapping helpers remain for diagnostics.

The [timing composition contract](TIMING_COMPOSITION_CONTRACT.md) gives the
argument: local clock differences telescope; a completed represented path's
dynamic counts satisfy the generated flow constraints and capacity bounds;
cost maxima bound every occurrence; and exact LP duality supplies the final
upper bound. No benchmarking premise is needed for these implications. The
consumer regenerates and compares the ledger as part of reference replay.

This closes composition for the represented simulator executions, conditional
on the frontier and retirement correspondence arguments. The pipeline clock
still needs a concrete timing simulation theorem, including startup, drain,
speculation, hazards and external-function summaries. In particular, summary
durations currently change task costs without equivalent clock delays. The
new charge bounds clock time and task-cost sums separately; their maximum does
not establish an unproved combined physical-time model.

## Status of the chain

| Link | Present argument or enforcement | What remains |
| --- | --- | --- |
| Input and initial states | Internal encoding checks, explicit initial return sentinel and unsupported-form rejection. | Complete parser/loader/decoder and initial-state correspondence. |
| Word values and flags | General local containment arguments for modular arithmetic, bitwise operations, shifts, long multiplication, numeric joins, predication and constraint forgetting; finite regression checks of implementations. | Discharge their initialization, provenance, flag-coverage and dispatch premises; connect aliases and ISA semantics to the same concretization. |
| Word memory | Local strong/weak containment argument and committed-state contract. | Full transfer/pipeline ownership proof and declared initialization/calling conventions. |
| Control flow | Source/destination checks, actual-PC consistency, unsupported-shape rejection. | Every permitted branch, call, return and reduction must preserve traces. |
| Counts and completion | Prefix-simulation argument under sound transfers; no stability-based completion; explicit unknown on incomplete exploration. | Discharge its transfer/CFG premises and rule out hidden divergence. |
| Bus timing | Blocking LR/TDM formulas and checked request/clock domain. | Hardware service premise and scheduler invariant; arbitrary release phases are not implicit. |
| Pipeline/cache timing | Separate live paths, exact state identity, sequential retirement and fetch-transition cache propagation. Explicit retirement charges cover the represented clock. | Concrete stage, cache, hazard, flush and summary-duration simulation; hardware completion convention. |
| LP construction | Actual dynamic endpoints, actual entry, checked cost/capacity maps and nonnegative flows. A telescoping/counting argument connects completed represented paths to the objective. | Discharge source/CFG and machine-timing premises; mechanize implementation correspondence. |
| LP witness | [Exact duality argument](LP_CERTIFICATE_ARGUMENT.md) for the generated matrix; unsupported domains rejected. | Mechanized code correspondence and trustworthy upstream model. |
| Consumer and transport | Complete source/model-bound evidence and independent-process reference replay. | Producer and replay share the analyzer; this is not the published independently justified one-pass checker. |

The mathematical work is to discharge these premises against the active code,
or shrink the accepted language/model until they are established. Regression
oracles preserve counterexamples and check correspondence at chosen boundaries.
They support that work without replacing its quantified statements.

## Remaining work in dependency order

1. **Specify and cover the accepted machine transitions.** Fix the initial-state
   and ISA subset contracts, including PC operands, aliases, flag effects,
   library/pseudo-instruction effects and data initialization. Complete the
   instruction-dispatch and saved-projection argument using the local numeric
   lemmas, rather than reproving those arithmetic facts from tests. Instruction
   occurrences must be distinguished where equal syntax can overlap.
2. **Establish pipeline simulation and time coverage.** Prove that scheduling,
   retirement, cache accesses and flushes preserve all relevant concrete states
   and elapsed time under the blocking/private-memory assumptions. Establish
   the service premise and allowed initial TDM phases, including how library
   duration annotations affect clocks and future request phases. The v6 ledger
   already covers each represented simulator-clock advance.
3. **Prove trace and count mapping.** Connect parsed source to the structured CFG,
   complementary branches, calls/returns and reduced blocks. Discharge the
   frontier induction's premises, entry/exit conventions and count aggregation.
   An actual-PC mismatch gate helps reject unsupported paths, but cannot prove
   that the CFG included every permitted path in the first place.
4. **Discharge the composition premises.** The v6 dynamic-flow and retirement
   ledger argument supplies trace feasibility and charge attribution for
   completed represented paths. Connect its trace/clock premises to the source
   and hardware semantics; mechanize the arithmetic, map and transport
   correspondence where feasible. The exact LP duality argument then closes
   the concrete upper-bound chain.

Mechanized correspondence for the implementation and a smaller one-pass
semantic checker are subsequent assurance tasks. Reference replay does not
obviate the four obligations above, and a one-pass checker is not a prerequisite
for proving the currently implemented reference algorithm sound.
