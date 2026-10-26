# Whole-analyzer soundness obligations

The current analyzer has local mathematical arguments, regression witnesses and
explicit rejection gates. It does **not** yet have a complete proof that every
accepted result bounds every permitted execution. This document states that
target precisely and separates the links that still need proof. It complements
the manuscript [proof-to-code map](PROOF_CODE_MAP.md); it does not replace the
historical audit records or turn benchmark agreement into a theorem.
It describes the active [model-v12 implementation](../src/Analyzer/Serializer.hs).
Earlier memory/frontier archives identify their own models and remain historical
evidence, not validation of later source changes.
The [v4 validation manifest](../audit/2026-10-26/soundness-repair/manifest.json)
and [regression log](../audit/2026-10-26/soundness-repair/regression.log) identify
the preceding source snapshot. The subsequent
[plural-continuation contract](PIPELINE_ALTERNATIVES_CONTRACT.md) states the
v5 lifting argument and the separate live/evidence ownership rules.
The [v6 timing contract](TIMING_COMPOSITION_CONTRACT.md) adds the explicit
charge ledger and dynamic-flow composition argument.

The foundation remains the thesis's calculational abstract interpretation:
derived transformers overapproximate `alpha . F . gamma`, and the fixed-point
argument establishes reachability containment (T §3.7, p.38; §6.6.4.1, p.102).
An independently constructed simulation relation is not a prerequisite for
this argument. The implementation review checks correspondence with those
derived operators and their composition.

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

The thesis already specifies the pipeline model and its transformers in §6.8,
pp.126–139: stages, resource associations, hazards, clock progression, flushing
and instruction-completion lifting. The remaining obligation is to establish
that the active implementation realizes those definitions, and to resolve
specific details delegated to the prototype, such as `memoryInstr` on p.136.
This is a correspondence audit against the existing semantics. The article's
instruction-composition premise (§4.1, p.519) must likewise be connected to the
active implementation.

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

Model v7 preserves library/helper calls as ordinary source instructions and
analyzes their supplied bodies within the supported ISA subset. The former
name-based substitutions could replace a function returning `4` with an
unchanged `r0 = 8`, invalidating subsequent branch refinement. Missing or non-code
targets now produce `CONTROL FLOW UNKNOWN` instead of a zero-offset branch;
`bx` is explicitly unsupported rather than classified as an annotation.
No source-level library timing or value summary is assumed. Internal summary
constructors remain diagnostic facilities, outside that source-call guarantee.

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
CPSR representation. The [guard projection contract](GUARD_PROJECTION_CONTRACT.md)
establishes the local initialized `CMP` calculation and sparse branch-union
argument. General initial flags, other flag-setting instructions and the
complete `Control` lattice remain outside that result.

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
their preservation depends on the separate frontier protocol. The model-v12
[comparison audit](GUARD_PROJECTION_CONTRACT.md) checks the initialized operand
invariant and the selection of saved elementary relations. It does not prove
every source/CFG composition or all flag-setting instruction semantics.
Model v10 addresses canonical aliases and the supported PC operand rule below.
General special-register behavior, implicit flag updates, ISA operand
restrictions and instruction decoding remain correspondence work.
The tests exercise these local lemmas and selected dispatch cases; the
general mathematical claims above come from the stated arguments.

## Register identity and PC operands, model v10

The earlier register equality was not reflexive for `SL`, and its ordering
distinguished aliases that equality identified. Consequently array access,
ordered maps, hazard bits and projection invalidation could disagree about
which register an instruction reads or writes. `canonicalRegister` now maps
`SL/FP/IP/SP/LR/PC` to `R10/R11/R12/R13/R14/R15` and fixes every other name.
Equality and ordering compare these canonical identities. Array access,
stub updates, encodings and hazard bits use the same function; saved projection
maps use the resulting equality/order. Register ranges normalize their endpoints
before enumeration, and multiple-register transfers normalize before ordering,
duplicate detection and writeback-overlap checks. Constructor enumeration and
binary tags are preserved. Source procedure-entry recognition also identifies
equivalent register spellings.

Let `k` denote canonicalization. For every register name `r`, `k(k(r)) = k(r)`;
for all names `r,s`, `r == s` and `compare r s == EQ` hold exactly when
`k(r) = k(s)`. Interpret a register environment over these canonical physical
keys, with `gamma(R)` assigning all spellings of a key its one represented value
set. For every such environment `R`, name `r` and abstract value `v`,

```
read(R, r) = read(R, k(r))
write(R, r, v) = write(R, k(r), v)
forgetProjection(R, r) = forgetProjection(R, k(r)).
```

These are representation invariances: canonicalization neither changes a
physical register value nor adds an abstract join. With the same identity at
every read, write, hazard and dispatch boundary, substituting an alias leaves
the corresponding derived instruction transformer unchanged. In particular,
forgetting a written register removes every saved constraint on that physical
register, whatever spelling the comparison used. This argument is for states
constructed through the canonical access boundaries; it does not justify
silently collapsing contradictory duplicate entries in an arbitrary malformed
state. General instruction-dispatch correspondence remains an obligation.

The PC defect has a separate witness. For `mov r0, pc` at address zero with
global `R15 = 0`, fetch saved `R15 = 4`, but decode replaced that buffer value
with zero and execution wrote zero. This demonstrates an operand-transformer
mismatch, not an accepted WCET underbound. The thesis's fetch definition
(§6.8, p.133) stores `pc + 4` in the instruction buffer. Model v10 uses the
immutable occurrence address to preserve exactly that convention:

```
operand(R, o, r) = singleton(address(o) + 4), if k(r) = R15
                  read(R, k(r)),            otherwise.
```

For every supported occurrence `o` and register environment `R`, fresh decode
and decode retry apply this same operand import. The address must be aligned
and adding four must be representable; a missing occurrence or unsupported
address yields `Unknown`. Later fetches, retired PCs and repeated executions
at the same address cannot change this operand. Ordinary operands still come
from current resources when a decode hazard clears. Thus the buffer supplies
the inputs of the existing derived instruction transformer; its containment
argument composes with this import and the existing per-instruction resource
boundary. No separate simulation framework or different physical ARM PC
convention is introduced.

An operand PC remains distinct from the computed successor. Explicit PC writers,
branches and returns retain retirement and actual-destination checks; this does
not add arbitrary computed-jump support. Comparisons involving PC give a specific
`SEMANTICS UNKNOWN`, because the existing projection transformer does not
support them. General flag effects, initialization and complete ISA/CFG
correspondence remain open. The frontier remains bounded exploration and LR
work remains deferred.

The v10 full regression suite passes, including exhaustive register identity
laws, alias accesses and projection forgetting, PC operands across fetch/decode
conditions and grouping, explicit unsupported cases, fresh certificate generation
and replay. `cabal check` and whitespace checks pass. These checks preserve
witnesses and exercise correspondence; the arguments above supply the general
claims under their premises. Certificates carry
`register-alias1:pc-operands1`; v9 packets require regeneration despite unchanged
state fields and wire tags.

## ALU operand coverage, model v11

The previous dispatch admitted register-form `MVN` through encoding and
dependency tracking but had no execution case. `BIC` and `MOVLT` also lacked
parts of the dependency/execution/write-set path. These are demonstrated
coverage gaps; they do not by themselves establish an accepted unsafe WCET
bound. Model v11 supplies the missing transfers and shares `aluOperands` from
`Arm.Instruction` between register dependencies, stage validation and
written-register identification.

The following table describes this ALU contract, not the entire accepted ISA.
`R` denotes a canonical numeric register; `K` denotes a word constant. Source
encoding must separately preserve each form in the internal `Word64` format.

| Family | Admitted operand forms | Abstract result or condition |
| --- | --- | --- |
| `ADD`, `SUB`, `RSB` | `R, R, R/K` | Existing modular interval arithmetic. |
| `AND`, `ORR`, `EOR`, `BIC` | `R, R, R/K` | Known-bit operations; `BIC` uses AND after complement. |
| `MUL` | `R, R, R` | Existing modular product. |
| `SMULL` | `Rlo, Rhi, R, R`, with distinct canonical destinations | Existing low/high word product. |
| `MOV` | `R, R/K`; existing immediate LSL/LSR/ASR and register LSL/ASR forms | Existing copy/shift transformers. Immediate LSL uses `0..31`; LSR/ASR use `1..32`. |
| `MVN` | `R, R/K` | Signed interval complement. |
| `MOVEQ`, `MOVNE`, `MOVLT`, `MOVGE`, `MOVLS`, `MOVHI` | `R, R/K` | Existing may-relation metadata and conditional value union. |
| `CMP` | `R, R/K`, excluding PC | Existing signed/unsigned relation and projection transformers. |

`CPSR` is implicit comparison/control metadata, never a numeric operand or
destination in this table. Other shifted ALU forms and `MOVCS`/`MOVCC` remain
unsupported. PC reads retain the occurrence-local rule; admitting a numeric PC
destination does not add a CFG edge or arbitrary indirect-control support.
The existing singleton successor and source-destination checks still apply.

For every valid signed interval `I = [l,u]`, word complement has signed meaning
`signed(~x) = -1 - signed(x)`. This is an order-reversing bijection of
`[-2^31, 2^31-1]`. Consequently

```
gamma(complementWord(I)) = {~x | x in gamma(I)}
complementWord([l,u]) = [~u,~l].
```

The complemented endpoints are word representations compared in signed order.
The equality holds also at the sign boundary and for the full word interval;
there is no assumption that ordinary bitwise operators are endpoint-monotone.
For all valid intervals `A,B`, define
`clearBitsWord(A,B) = bitwiseWord WordAnd A (complementWord B)`. Exact complement
containment and the existing known-bit AND argument imply

```
{x AND (~y) | x in gamma(A), y in gamma(B)}
  subset gamma(clearBitsWord(A,B)).
```

This remains valid when the operands refer to the same register: forgetting
that correlation can enlarge the result, but cannot omit it. Source operands
are read from the input stub before the destination is overwritten.

For predicated copies, assume the existing comparison metadata includes every
possible predicate outcome. `EQ/NE` select equality/inequality, `LT/GE` select
signed less-than/greater-or-equal, and `LS/HI` select unsigned
less-or-equal/greater-than. The register-source and constant-source forms use
the same `conditionalMove`: a definite write takes the source value, a definite
skip retains the old destination, and uncertainty joins them. Thus every
concrete selected result is represented, including an uninitialized skipped
destination. Dependencies include CPSR and the old destination; destinations
include every possible written register. Removing those destinations from
saved projections after execution weakens obsolete constraints, as in the
earlier forgetting argument, even when a predicated write was skipped.

These value arguments compose with canonical alias access, occurrence-local
operand import, and the common per-instruction resource transformer. They do
not establish the comparison metadata premise, complete ISA restrictions,
initialization, CFG mapping or hardware timing. Bounded collecting exploration
and the deferred LR work are unchanged. The new instructions use the existing
ALU cost path; no additional timing formula is introduced.

The full v11 regression suite passes: it checks operand contracts and explicit
unsupported forms, concrete complement/BIC results and predicate outcomes,
aliased destination forgetting, PC operands and repeated instructions across
grouping/fetch conditions, source execution in both graph modes, and independent
certificate generation/replay with v10 incompatibility. `cabal check` and
whitespace checks pass. Certificates add `alu-forms1` and require regeneration
of v10 evidence; no state fields or binary tags change. These regressions test
implementation correspondence and preserve witnesses; the quantified claims
above follow from the arguments. That v11 validation did not exhaust `BNE`,
`BLT`, `BLE` and `BLS` complementary paths; the following audit addresses those
local guard cases without claiming complete source/CFG correspondence.

## Backward comparison and sparse guards, model v12

The [guard projection contract](GUARD_PROJECTION_CONTRACT.md) follows the thesis's
calculated backward interpretation through `pairs`, `compareRegs2`, feasibility
bits and branch selection. For initialized supported operands, the signed and
unsigned projections contain every feasible pair. A fresh comparison admits
at least one signed and one unsigned relation. An empty saved map after writes
or a control join means no remaining restriction when the relation bit is set;
it does not establish infeasibility. The earlier hand-built `CtrVal bottom`
example did not contradict this invariant or the calculational method.

Compound branches previously used map-key union for disjunction. That can import
a restriction absent from another feasible component. The contract exhibits
two valid comparison results whose `Control.join`, followed by `BGE`, yielded
a saved `back` map excluding a feasible operand value.
`joinFeasibleProjections` selects components with enabled relation bits and
combines them using `Map.intersectionWith join`. Each retained interval contains
both restrictions; absent keys impose no restriction. This proves containment
of the concrete union under the sparse-constraint interpretation. The ordinary
stub operations and existing guard-feasibility definitions are unchanged.

The finding concerns saved projection correspondence. The active collector
does not resume joined invariant histories, and the branch stores `back`
without assigning it to architectural registers. Thus this witness does not
demonstrate a discarded active execution or accepted unsafe WCET bound.
The less precise architectural state can instead make exploration fail to
finish. Complete `Control` domain/order/lattice laws remain open before the
published fixed-point algorithm can be restored.

A branch reached without comparison metadata now reports
`SEMANTICS UNKNOWN: conditional branch requires comparison flags`, including
speculative execution before the transfer-boundary check. This replaces a
partial pattern exception and introduces no new initial-flag semantics.
Complete initialization, ISA/CFG composition and pipeline correspondence remain
obligations. The [manuscript review, M9](MANUSCRIPT_REVIEW.md#m9-correct-two-steps-in-the-guard-presentation)
corrects the intersection-abstraction justification and the pair-projection
wording on thesis p.111 while preserving its sound approximation direction.

The full model-v12 regression suite passes, including real-CMP guard/projection
checks, source branches in both graph modes, certificate generation/replay and
v11 incompatibility. `cabal check` and whitespace checks pass. Certificates add
`guard-projections1`; v11 evidence requires regeneration despite unchanged
state fields and binary tags. The
[contract](GUARD_PROJECTION_CONTRACT.md#validation-and-evidence-version) records
the test scope; these checks support implementation correspondence and do not
replace the containment argument.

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
future merging of live alternatives must follow a justified abstract join or
another derivation preserving the required state and timing coverage; equal
elapsed costs alone do not supply that justification.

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
Model v9 replaces syntax-based identity with immutable fetch addresses and
issue serials. Source position selects the instruction; its full occurrence
identity selects targets, completions and flush survivors. Conflicting stage
requests use issue order, and retirement cannot skip an older pending task.
Repeated equal instructions no longer require a blanket `Cons` rejection.
The occurrence data is execution bookkeeping, not a program value, domain
coverage order or cost-based selection rule.

A self-targeting conditional branch previously exposed stale comparison
metadata and produced `CONTROL FLOW UNKNOWN` at the actual-PC gate. Model v9
refreshes the selected guard's comparison information and immutable source PC;
an already executed guard buffer is reevaluated without advancing time or
adding another execution-stage cost. The frontend now represents conditional
self-target loops with an empty body. Regressions exercise definite exit,
definite looping and uncertain inputs in both graph modes; a live infinite
alternative remains until budget exhaustion. This repairs stale continuation
handling, not a previously accepted timing underbound. General source CFG
construction and complete branch semantics remain separate proof obligations.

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

## Resource synchronization, model v8

The thesis requires top-level resources and pipeline buffers to synchronize
after every instruction (§6.3, p.77; §6.8, pp.128,139). Previously a grouped
transfer imported the retiring task's joined cache before its next instruction,
whereas a separate transfer resumed the endpoint cache without importing the
exported instruction memory. That is an inconsistent realization of the
specified boundary, not a demonstrated timing underbound. In particular, the
retirement operation already joined current and buffered cache information;
it did not simply restore an untouched older snapshot.

Model v8 retains that join, initializes `Core.instrMem` in the loader, and uses
one `importResources` operation for registers, shared data and instruction
memory at both boundaries. Grouped execution exports each completed task
through `update`, then imports those resources before continuing. This import
preserves pipeline coordinates, clocks, targets, demand and busy-period state.
Model v9 removes the former blanket graph-edge infeasibility cleanup; pending
flags survive import and only the selected conditional occurrence is refreshed.

The [composition argument](TIMING_COMPOSITION_CONTRACT.md#resource-synchronization-model-v8)
identifies the common instruction transformer. Its regrouping result concerns
feasible straight-line instructions with unchanged graph-edge control handling;
it is not a claim that all original and reduced CFG executions coincide.
The local cache join is part of the prescribed resource transformer. Replacing
one hybrid state by another is not automatically an upper bound in the outer
powerset lattice merely because a cache component was joined.

## Occurrence and control composition, model v9

The [extended composition argument](TIMING_COMPOSITION_CONTRACT.md#instruction-occurrences-and-control-boundaries-model-v9)
states the occurrence invariants and the selected-guard specialization.
`IR.transform` now requires graph-label and physical-address adjacency for
contraction and leaves all branch/call/PC-return expressions separate. The
simulation interface enforces those same control boundaries. Regrouping an
accepted straight-line sequence therefore composes the same instruction and
resource transformers, without relocating guard selection or context changes.

This is correspondence with the thesis's powerset lifting and composition,
conditional on the reused machine transformers. It neither proves every
source/CFG mapping nor restores the fixed-point algorithm. The active frontier
still uses bounded exploration; a recovered fixed-point computation must use
the declared domain orders, joins and derived transformers, with valid
stabilization conditions. Auxiliary issue serials are not a termination
argument. The model-v9 full regression suite passes, including independent CLI generation and replay.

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
on the frontier and retirement correspondence arguments. The remaining timing
work is correspondence with the thesis's derived pipeline transformers,
including startup, drain, speculation and hazards. Internal summary durations
change task costs without equivalent clock delays; model v7 no longer generates
these summaries from source calls. The charge bounds clock time and task-cost
sums separately; their maximum does not establish a combined physical-time
model for those diagnostic pseudo-instructions.

## Status of the chain

| Link | Present argument or enforcement | What remains |
| --- | --- | --- |
| Input and initial states | Internal encoding checks, explicit initial return sentinel and unsupported-form rejection. | Complete parser/loader/decoder and initial-state correspondence. |
| Word values and flags | Local containment arguments for word operations, numeric joins, predication and constraint forgetting; canonical aliases, occurrence-local PC, v11 ALU forms and v12 initialized comparison/sparse-guard union. | Discharge initialization, provenance, other flag-setting instructions, complete `Control` lattice laws and remaining ISA/dispatch premises. PC comparisons remain unsupported. |
| Word memory | Local strong/weak containment argument and committed-state contract. | Full transfer/pipeline ownership proof and declared initialization/calling conventions. |
| Control flow | Source/destination checks, actual-PC consistency, occurrence-aware guard specialization and explicit control-transfer boundaries in reduction. | Complete correspondence of permitted branches, calls, returns and source CFG construction. |
| Counts and completion | Prefix-simulation argument under sound transfers; no stability-based completion; explicit unknown on incomplete exploration. | Discharge its transfer/CFG premises and rule out hidden divergence. |
| Bus timing | Blocking LR/TDM formulas and checked request/clock domain. | Hardware service premise and scheduler invariant; arbitrary release phases are not implicit. |
| Pipeline/cache timing | Separate live paths, exact state and occurrence identity, issue-ordered conflicts, sequential retirement, fetch-transition cache propagation and common per-instruction resource synchronization. Explicit retirement charges cover the represented clock. | Complete correspondence with the thesis's stage, cache, hazard and flush definitions; hardware completion convention. External summaries are outside the current source-call scope. |
| LP construction | Actual dynamic endpoints, actual entry, checked cost/capacity maps and nonnegative flows. A telescoping/counting argument connects completed represented paths to the objective. | Discharge source/CFG and machine-timing premises; mechanize implementation correspondence. |
| LP witness | [Exact duality argument](LP_CERTIFICATE_ARGUMENT.md) for the generated matrix; unsupported domains rejected. | Mechanized code correspondence and trustworthy upstream model. |
| Consumer and transport | Complete source/model-bound evidence and independent-process reference replay. | Producer and replay share the analyzer; this is not the published independently justified one-pass checker. |

The mathematical work is to discharge these premises against the active code,
or shrink the accepted language/model until they are established. Regression
oracles preserve counterexamples and check correspondence at chosen boundaries.
They support that work without replacing its quantified statements.

## Remaining work in dependency order

1. **Specify and cover the accepted machine transitions.** Fix the initial-state
   and ISA subset contracts, including remaining special-register and flag effects,
   supplied function bodies and data initialization. Extend the alias, PC
   operand, v11 ALU and v12 comparison arguments to the remaining accepted
   dispatch and complete source/CFG compositions. Complete the `Control` domain
   laws and flag-setting coverage using the local numeric and projection lemmas,
   rather than reproving those facts from tests. Connect the
   repaired address/serial bookkeeping to the intended instruction trace.
2. **Establish pipeline correspondence and time coverage.** Check scheduling,
   retirement, cache accesses and flushes against the thesis's calculated
   transformers under its blocking/private-memory assumptions. Connect their
   time interpretation to the allowed initial TDM phases. The v6 ledger already
   covers each represented simulator-clock advance. Any future external-call
   summaries would need their own derived value and timing effects; model v7
   instead analyzes supplied bodies.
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
