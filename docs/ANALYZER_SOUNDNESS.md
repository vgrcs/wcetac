# Whole-analyzer soundness obligations

The isolated Rocq development now has a complete byte-level acceptance
theorem for a narrower [collecting numeric model](../formal/COLLECTING_PROFILE.md):
three pipeline slots, interval registers, both outcomes of uncertain must-cache
fetches, cold initialization and independently bounded local-memory service.
It connects actual completed rounds to checked invariants, counters, flow and
an exact LP bound, and excludes infinite rounds and nonterminal deadlocks.
No producer or optimizer correctness premise is used. This theorem is separate
from v21's forced-miss/LR calculation described below. Format-3 decoding,
array refinement and `--profile collecting-numeric --verify` are implemented.
The opt-in profile uses independent typed program/local-model files and a
separate extracted consumer; v21's status and default route remain unchanged.
See [usage](COLLECTING_NUMERIC_USAGE.md) for the supported file interface.
The same numeric machine is now reachable through `--profile collecting-assembly`:
verified lexing, Menhir parsing, complete consumption and loading connect a
restricted assembly file to that theorem. Its separate profile checks image
base and named entry explicitly; a nonempty image must start at the entry.
See [assembly usage and proof boundary](COLLECTING_ASSEMBLY_USAGE.md). This
frontend does not extend the accepted control-flow, memory or LR semantics.

Model v21 follows the thesis's coordinated must-cache and pipeline calculation.
The v20 repair removed the experimental v19 may-residency field and automatic hit/miss
splitting, while retaining complete input alternatives at control-flow joins.
The earlier claim that a matching-concrete-clock interpretation was required,
and that the experiment completed the soundness chain, is withdrawn. That
interpretation changed the proof obligation instead of first establishing the
published timing abstraction's implementation correspondence.

The analyzer has written component arguments for initialization, scalar and
memory effects, control flow, invariant closure, traversal counts and exact LP
checking. The assembled WCET claim uses the declared timing-abstraction and
composition premises described below. Restoring the published transformer form
is implementation alignment, not a new proof obtained from benchmark results.
The [fetch-timing derivation](FETCH_TIMING_ARGUMENT.md) supplies the scheduler
and cache-prefix calculation. The [LR composition argument](LR_COMPOSITION_ARGUMENT.md)
extends it to all blocking response histories admitted by the supplied LR
finish-envelope guarantee, without a fixed individual-response premise.
Neither argument covers the optional phase-dependent TDM mode.
The [v21 calculational audit](CALCULATIONAL_PIPELINE_AUDIT.md) makes their
resource-event and completion-observation interfaces explicit, derives
coherence preservation under supplied numeric widening, and records the
proof-to-code assessment. It identifies documentation clarifications without
an executable or certificate-model change.
This document complements the [proof-to-code map](PROOF_CODE_MAP.md).
The [Rocq development](../formal/README.md) now mechanizes generic invariant
closure and its immutable array refinement, count/progress bounds, checked
count-to-flow projection, exact sparse flow checking, LR service/history
arguments and network-matrix TU, including existence of an integer flow
attaining the objective accepted by the exact sparse checker. The optional
`--formal-components` route executes its extracted numerical checks alongside
the v21 consumer. That LR/reference route is not yet a mechanized whole-machine
acceptance theorem: its source/ISA/cache/pipeline instantiation and broader
format-3 interface remain
open. The proof project's completion table and generated assumptions report
distinguish proved components from those outstanding connections.
The current modular iteration adds reusable semantic/service interfaces,
phase ordering, contiguous live ownership, exact-cache capacity preservation,
operand lifetime, source-aligned numeric retirement, actual snapshot provenance
and coordinated LR clock/history translation.
The build enforces transitive separation of generic checking, independent LR
mathematics and integrality. The [formal proof boundaries](../formal/README.md#implemented-proof-boundaries)
state what these establish: maximal public numeric executions terminate with
the independent sequential result under the explicit pending-service contract.
Their completed-round projection also covers open public prefixes without
inventing completion. Actual finite prefixes now derive complete issue,
decode and retirement observations for an entry-aware residual scheduler,
including nonempty pipelines and open requests. Typed program/model decoding
is proved separately.
Independently scheduled timing, invariant/count/charge instantiation and the
typed numeric WCET consumer remain open. The new entry-phase witness shows why
empty-start scheduling theorems need an adapter for nonempty annotations.
The new startup theorem handles the first retirement of an admitted canonical
entry seed, while the snapshot adapter derives computed must-table support
without equating concrete and abstract cache values. Local blocking transitions
also preserve their publications under coordinated clock/request/departure
translation. The complete comparison through successive retirement observations
and its certificate-checker instance remain open.
No new verified acceptance route is exposed.
The [2026-11-01 consumer audit](../audit/2026-11-01/pcc-consumer/status.json)
records the arbitrary-certificate trust boundary and the new projection,
invariant-array and local LR-envelope checks.
The separate [LR embedding development](../formal/LR_EMBEDDING.md) proves
representation adjunctions, service-derived local transformer containment and
fixed-point coverage without a checker premise. It connects finite FIFO
histories to the admitted local service relation and composes whole finite
blocking schedules under explicit arrival/idle alignment. This establishes an
LR semantic component; pipeline/cache correspondence and operational completion
remain distinct from those theorems.
The [machine-event extension](../formal/LR_MACHINE_EVENTS.md) now mechanizes
cache-derived requests, the exact-LRU/must-cache product and retimed clock
containment. Its operational scheduler derives ordinary-segment recurrences
and the common ordered fetch prefix. Local emission now derives the complete
observation word, live-snapshot support proves successful expansion, and cache
transitions derive the fetch classifications. The observed ordinary-segment
theorem composes these local facts into clock/envelope containment; its LRU
corollary discharges cache laws and rounding. Restriction to the issued prefix
preserves the observations without classifying unobserved future fetches.
Adding the observations preserves existing finite runs over the derived events;
it does not establish pending-service completion.

The control extension proves the gate/flush metadata projection, selected
snapshot ownership and stop-on-completion. A retained old Done slot owns no
live snapshot; the selected Done retains ownership until synchronization.
Discarding younger ownership preserves already committed cache effects.
Gated idle slots import the current cache; only live snapshot ownership,
not every inert slot copy, remains unchanged during the driver.
The boundary derives its join operand and retains the entire concrete LR state
for continuation. Driver/retirement composition requires cache and timing
coverage at the end of the elapsed driver rounds. Its isolated 4/3/2/1 stage
rank counts logical transitions, not physical time or constant instruction
cost. The subsequent control-timing theorem derives endpoint coverage from
entry coverage, LR service and compatible cache/schedule observations. Its
selected phase follows from the ordinary schedule; the ideal drained suffix
and prefix together give the total completion rounds. The common resource
word retains already issued younger accesses, and selected retirement retains
LR history. The LRU corollary discharges cache laws and outward rounding.
This comparison orders whole segment endpoints: the Haskell witness finishes
at clocks 8/10 with suffixes of 2/1 rounds, so ordering each suffix would be
false. The [control-timing audit](../audit/2026-11-01/lr-control-timing/status.json)
records these semantic results and source regressions.

This semantic development is independent of producer correctness. Reachable
task/resource-mask invariants, actual stage/ISA correspondence,
cache-consistent schedule existence, and correspondence between the ideal
flush-before-drain projection and Haskell's first selection update before
flush remain explicit obligations. Finite service runs do not prove that a
pending request completes; the paper's precise maximal-busy-period connection
also remains separate.
The pending/prefix proof extension now derives departure witnesses from the
explicit pending LR service guarantee, FIFO and positive sizes; arrival-only
ownership is stable as prefixes extend. It also constructs calculated
cache/scheduler prefixes without future completion records. Frame admission,
normalization, numeric instruction containment and signed backward comparison
projections are mechanized separately. Their statements and open adapters are
listed in the [formal completion table](../formal/README.md#implemented-proof-boundaries).
These results reduce the component obligations; the unified machine instance,
actual-prefix timing correspondence and fully verified consumer remain open.

The executable ordinary-round extension now derives LR request ordering,
arrival/clock alignment and finite-run containment from a three-slot numeric
core, rather than supplying a compatible service schedule. Pending completion
uses the explicit service guarantee and observable actual departure events;
waiting states recompute their successor. This closes that connection for the
initial non-PC ordinary fragment. Full machine preservation, control/flags/data
memory, terminal-state progress, source/CFG correspondence, charges and the
complete extracted consumer remain open. See the
[round audit](../audit/2026-11-01/machine-blocking/status.json) and the
[executable-round boundary](../formal/LR_MACHINE_EVENTS.md#executable-ordinary-blocking-rounds).

It describes the [model-v21 implementation](../src/Analyzer/Serializer.hs),
including the frontier/reference route and the opt-in `--one-pass` local
certificate route. Their different discovery and checking obligations are
stated in the [local certificate contract](ONE_PASS_CERTIFICATE_CONTRACT.md).
Earlier memory/frontier archives identify their own models and remain historical
evidence, not validation of later source changes.
The [v4 validation manifest](../audit/2026-10-26/soundness-repair/manifest.json)
and [regression log](../audit/2026-10-26/soundness-repair/regression.log) identify
the preceding source snapshot. The subsequent
[plural-continuation contract](PIPELINE_ALTERNATIVES_CONTRACT.md) states the
v5 lifting argument and the separate live/evidence ownership rules.
The [v6 timing contract](TIMING_COMPOSITION_CONTRACT.md) adds the explicit
charge ledger and dynamic-flow composition argument.
The [v20 pipeline contract](PIPELINE_TRANSFORMER_CONTRACT.md) distinguishes the
coordinated must-cache calculation from collecting control-flow alternatives,
records the control-fetch repair, and states the intended timing correspondence.
Version-labelled sections below retain the findings and limits at those
historical revisions. The current assembled status is the v21 table near the
end of this document.

The foundation remains the thesis's calculational abstract interpretation:
derived transformers overapproximate `alpha . F . gamma`, and the fixed-point
argument establishes reachability containment (T §3.7, p.38; §6.6.4.1, p.102).
An independently constructed simulation relation is not a prerequisite for
this argument. The implementation review checks correspondence with those
derived operators and their composition.

## The claim to establish

Fix an assembly program `P`, an initial-state set `I`, a machine model `M`, and
a graph/reduction mode. The machine model must specify word arithmetic, memory,
flags, instruction effects, pipeline rules, cache behavior, the supplied
service guarantee and the clock origin. The LR route does not need an arbiter
implementation. Physical-hardware applicability is outside this work's objectives.
The target is the specified machine model.

For the proof-carrying route, the desired result quantifies over every supplied
certificate `C`, independently of how it was constructed:

> If `check(P, M, C)` accepts with bound `B`, every execution of `P` from `I`
> allowed by `M` terminates, and its elapsed time is at most `B`.

There is no producer-correctness premise. The Haskell fixed-point solver, LR
analysis and optimizer may all be untrusted. The proof obligations concern the
consumer's initial-state, transition, timing, count and optimization checks and
the semantic lemmas that justify their composition. A local transformer used
by both producer and consumer belongs to this proof because the consumer uses
it. A producer-only discovery heuristic does not. LR service soundness connects
accepted timing evidence to the independently specified model; it does not
require proving that a particular producer computes that evidence correctly.

The current extracted component kernel has not yet replaced the Haskell
source/CFG and machine-semantic checks. Those consumer operations remain part
of the current trust boundary until the final acceptance theorem is
instantiated. See the [formal project's trust boundary](../formal/README.md).

For a complete concrete execution `tau`, let `d(tau)` count actual transfer
occurrences. A sufficient proof chain for the reference route's edge-variable
LP is:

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

Termination needs its own coverage premise. Completed frontier exploration rules
out an infinite concrete execution only if every concrete step is simulated,
no feasible continuation was discarded, and no concrete divergence is hidden
inside one abstract transfer. An exploration budget by itself proves neither
termination nor nontermination. Exhaustion is an unknown result.
For the v14 local route, checked invariant closure establishes reachability
coverage; separate affine count inequalities and control progress establish
finite traversal bounds and termination. A stabilized invariant worklist alone
does not establish either of those latter properties.

## Declared timing scope

The supplied article's experimental machine has a sufficiently large private
data memory, a shared instruction SRAM, blocking instruction requests, two TDM
slots and one slot allocated to each core. A request occupies one cycle; its LR
parameters are latency `1` and rate `1/2` (article §6.3, pp.530–531). This explains
why the implementation applies shared-bus arbitration to instruction-cache
misses rather than ordinary private data accesses. It does not justify using
that timing for a machine with shared data interference, variable-latency DRAM,
multiple outstanding requests or unsupported instructions.

Model v21 makes the LR parameters independent semantic inputs through
[`LRService`](../src/Analyzer/LRService.hs), with exact rational latency and
rate and one service unit per fetch request. The default remains `1, 1/2`.
The certificate records that contract and the consumer checks it against its
own inputs. LR requestor identity does not impose a TDM slot, and its local
state quotient permits every common integer clock translation. The loader
starts with an empty service history at clock zero. TDM remains an optional
comparator with its own assigned slot and initial-phase premise.

The thesis already specifies the pipeline model and its transformers in §6.8,
pp.126–139: stages, resource associations, hazards, clock progression, flushing
and instruction-completion lifting. The [pipeline contract](PIPELINE_TRANSFORMER_CONTRACT.md) records the active
implementation correspondence, including details delegated to the prototype,
such as `memoryInstr` on p.136. Model v20 uses the thesis's deterministic
abstract fetch classification per input and preserves distinct input hybrid
states. Must absence is not asserted to be definite concrete cache absence.
This is a correspondence audit against the existing semantics. The article's
instruction-composition premise (§4.1, pp.519–520) is an assumption of this
declared model. The implementation must preserve the state and resource
protocol used by that argument. Thesis pp.138–139 explicitly retain all hybrid
states at joins; the architectural premise does not authorize replacing them
with the single state having the largest local timing property. Instruction
times are state-dependent observations; LP coefficients summarize those
observations after analysis.

The model is in order and has no branch prediction (T §6.8, p.126). Sequential
fetch ahead and overlapping pipeline stages can place a later instruction in
the pipeline before an earlier transfer completes. Control-hazard flushing
handles the pending instructions when a control transfer redirects execution.
The explanations below use these terms for the implemented behavior.

## Blocking bus-delay argument and executable gates

For a request with arrival `a`, previous LR completion envelope `v`, request
size one, latency `Theta >= 0` and rate `rho > 0`, article equations (19)–(20),
p.528 give

```text
finish <= max(a + Theta, v) + 1/rho.
```

The calculated blocking stream requires `V <= A`. Its rounded completion is
therefore `A+d`, where `d = ceiling(Theta+1/rho) >= 1`. `sharedAccess` checks
that calculated-state premise and uses exact outward rounding; the default
contract gives three cycles. Unsupported overlapping calculated envelopes
produce Unknown. This does not implement asynchronous pipeline requests.

Concrete blocking alone does not imply `v <= a` for the actual stream: a
previous request can finish sooner than its LR envelope. The
[joint envelope/clock induction](LR_COMPOSITION_ARGUMENT.md#joint-envelope-and-clock-induction)
maintains both actual time and the actual stream's envelope below a proof-only
clock which advances by one per ordinary round and by `d` per true miss.
The fixed issued-prefix and must-cache arguments then compare that clock with
the calculated history, including its extra conservative misses. This supplies
whole-execution domination from the absolute LR guarantee even when an actual
response exceeds `d`. The service history persists across calls and controls;
no additional certificate fields or other-core interleavings are needed.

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
Other updates carry previous completion values. The pipeline contract gives the ownership/progress induction through the
permitted scheduling and flush transitions, including at most one fresh
request per step. The calculated hit and conservative service branches preserve that protocol.
The runtime request gate ensures that a violation is rejected rather than
silently handled by a different service model.

[`TimingTests`](../tests/TimingTests.hs) enumerates both slots and all phases over
small clock ranges, comparing TDM with independently enumerated service slots;
it also checks LR's blocking delay and rejection at invalid/overflow/precision
boundaries. `LRServiceTests` checks exact contract operations, and
`LRCompositionTests` checks envelope histories and their scheduler composition.
These are finite correspondence checks, not the foundation of the general
induction or a proof that a particular scheduler supplies the input guarantee.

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
finish. Complete `Control` domain/order/lattice laws remain open for restoration
of the published componentwise fixed-point algorithm. The v14 route below uses
collecting union instead; it does not assert those legacy laws.

A branch reached without comparison metadata now reports
`SEMANTICS UNKNOWN: conditional branch requires comparison flags`, including
execution through pipeline overlap before the transfer-boundary check. This replaces a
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

## Exact CFG continuations, model v13

The original [three-diamond source witness](../tests/fixtures/control-flow/consecutive-branches.s)
stopped with a source-label mismatch; two consecutive diamonds suffice to expose
the defect. `MOP.parallel` previously selected the first label reachable in both
expanded arms. `IR.cut` then removed leaves by numerical address, retained later
`Choice` guards after their predecessors had disappeared, and sometimes left the
first component of a sequence untrimmed. This is a demonstrated CFG construction
mismatch and coverage failure, not a demonstrated accepted unsafe WCET bound.

The replacement `prefixBefore j graph` has three internal outcomes: every
completed finite prefix has reached the boundary, none has reached it, or the
split is partial or unsupported. It compares source labels with `j`, without
using address order:

- At a leaf starting at `j`, return the empty prefix; otherwise retain the leaf.
- In a sequence, stop when the first component reaches `j` on every completing
  path. Otherwise continue into the second component only if no first-component
  path has reached `j`. A partial split cannot be followed by a common suffix.
- At a choice starting at `j`, remove the whole choice and its suffix. For an
  earlier choice, retain its guard and split both arms; both must have the same
  boundary status. The complementary-guard protocol is preserved.
- A recursive component is kept intact, or split immediately before its guard.
  A point inside its body is not assumed to occur on every execution. No loop
  head is discarded and no new loop construction rule is introduced.

For a well-formed acyclic represented graph, structural induction gives the local
property: a successful split preserves exactly its instruction/guard prefixes
through the first entry at `j`, and every such prefix ends at `j`. The sequence
and choice cases compose prefix languages by concatenation and union,
respectively. This is a graph-language argument; the existing abstract guard
transformers and machine-state joins are unchanged.

For a recursive component the splitter preserves the whole loop. Its completed
finite traces compose with the following continuation; an infinite execution
remains inside that same loop. Factoring does not establish loop termination or
a finite count. The existing frontier must still complete its exploration before
reporting a bound.

`MOP.parallel` considers shared labels but factors only a candidate with
successful splits of both arms. Under the premise that `j` has the same
continuation in the incoming relation graph and context, reattaching that
continuation once preserves complete traces and endpoints. A later valid
candidate is also admissible: earlier shared instructions can remain in both
syntactic arms while each execution traverses them once. When no candidate
qualifies in the ordinary forward case, both complete arms remain inside the
choice. Existing loop-exit `break` handling is unchanged and is outside this
local correspondence argument. In particular, a shared reachable label on only
some paths cannot cause an early-exit path to acquire another arm's suffix.

The executable correspondence checks compare the original relation graph's
paths with normalized and reduced structured paths, including instruction
occurrences, selected guard edges and terminal endpoints. They cover consecutive
and nested branches, unequal and empty arms, and graph-level terminal paths.
Source checks cover every route through two and three diamonds, nested unequal
arms and empty arms. The original witness also undergoes fresh certificate
generation and independent-process replay in both graph modes, with its final
registers checked against the hand-calculated result.

The full model-v13 regression suite passes, including 15 graph fixtures in both
graph modes, 38 additional source runs, prefix/loop preservation checks, fresh
certificate generation/replay and v12 incompatibility. `cabal check` and
whitespace checks pass. The model adds `cfg-continuations1`; v12
certificates require regeneration, with no transport fields or tags changed.
These checks support the local trace argument rather than proving general CFG
coverage. General call-context reconstruction, arbitrary cycles, multiple
source returns, unsupported concurrent structures and the complete source/ISA
mapping remain open. A separate source witness with distinct early returns
still gives an unfinished-continuation Unknown; graph-level terminal tests do
not establish source-return coverage. Fixed-point restoration was deferred in
v13; the restricted v14 construction below supplies a separate collecting
fixed-point route. LR work remains deferred.

## Collecting invariants and local certificates, model v14

The opt-in `--one-pass` route separates the producer's collecting fixed-point
discovery from a consumer that checks explicit local obligations. Its full
[contract](ONE_PASS_CERTIFICATE_CONTRACT.md) defines the state, count and
timing meanings. The existing frontier/reference route remains available.
This change does not assert that the legacy componentwise `Control`, register
or memory containers now implement complete lattices.

The new invariant domain is the powerset of complete abstract alternatives at
control locations and calling contexts, with empty set and union. Finite sets
are its implementation representation, not a separate claimed complete
lattice. Complete canonical identity distinguishes pipeline configurations.
The producer adds alternatives until closure; resource exhaustion yields
Unknown. The consumer independently reconstructs the source control graph,
checks initial coverage, computes every required local successor once and
checks inclusion in the supplied target annotation. It accepts post-fixed
invariants, including nonleast ones. It does not run the producer worklist or
compare its output with a regenerated certificate.

`InvariantState` normalizes absolute clocks by a common multiple of the
configured two-cycle TDM period, preserving phase, relative ages and elapsed
charges. Materialization supplies a nonnegative representative before local
execution. Live issue serials are replaced by order-preserving ranks while
retaining occurrence addresses and references. Presentation-only `busyPeriods`
are projected away. The target table is limited to three distinct occurrences;
the state still retains all architectural resources and live pipeline slots.
The normalization argument is conditional on the admitted timing and issue
rules, and does not guarantee a finite reachable state set.

Each local instruction has a limit of 256 pipeline microsteps. Exceeding that
limit is Unknown, never evidence of infeasibility. Thus a certificate cannot
hide an unbounded scheduler run inside one local closure obligation. This
limit is unrelated to a program loop bound or an instruction timing estimate.

The independent count witness gives every annotation a vector `B(v)` and
advertises a global vector `U`. All counters start at zero. Every local edge
must satisfy `B_i(u) + increment_i <= B_i(v)` for every counter, and every node
must satisfy `0 <= B_i(v) <= U_i`. Induction proves the bound for every covered
prefix. Arithmetic is exact over `Integer`; checked conversions protect the
existing LP interface. The initial producer obtains these vectors by
topological propagation on a DAG. It may unfold source loops into state
partitions; general affine register/count relations and compact cyclic
certificates are not implemented.

Count invariants alone permit zero-increment cycles. The admitted structured
control compiler supplies the additional progress property: a recursive
continuation must pass through its guard transfer, so an infinite covered
path cannot consist solely of uncounted forks. Every coverage reference is
checked against those control locations. Finite all-prefix counts then exclude
infinite covered executions, conditional on source/CFG coverage and the absence
of hidden divergence inside an admitted machine transfer.

The consumer checks local timing charges and reconstructs the flow/cost
obligations from that evidence before exact LP validation. `FlowCertificate`
validates supplied dense endpoint/column indices and directly checks network
balances, capacities and signed dual equalities. It does not rebuild or
optimize a generic LP in the consumer. It shares the local
machine transformers with the producer, but does not repeat invariant discovery
or count production. Its counter work is `O((V+E)*(K+1))` over explicit
annotations, arcs and dimensions, with integer bit costs additional. The source
compiler has at most two successor obligations per annotation, so this is
linear in its explicit count-table and graph size. Local state/transfer sizes,
transport and source construction still contribute work.

The result is a restricted return to fixed-point generation and local checking,
not a claim that the historical compressed checker or its measured performance
has been reproduced. The source/initialization, accepted-transformer,
pipeline/cache and timing correspondence premises below remain open. Existing
v13 test records remain evidence for v13; v14 validation must identify its own
source snapshot and execution results.

## Invariant-domain admission, model v15

The [domain contract](INVARIANT_DOMAIN_CONTRACT.md) states the carrier and
sufficient inclusion argument used by the local checker. Normalization now
checks every retained register file, shared memory, instruction cache and task
operand buffer. It enforces architectural register positions, supported control
bits and projection keys, valid signed intervals, aligned load provenance, and
the modeled memory/cache shape. These checks also apply to terminal annotations
with no incoming references. Numeric widening and valid nonleast invariants
remain admissible.

The v14 witness appended an unreachable terminal annotation containing an
invalid interval. That annotation passed local checking despite failing its own
inclusion predicate. The v15 admission check closes this representation gap;
it is not evidence of a previously accepted unsafe WCET bound. The inclusion
argument does not replace the separate initialization, transformer, CFG and
timing correspondence obligations. The default remains reference replay.

The model identifier advances to v15 with `domain-admission1`; v14 certificates
require regeneration although the transport layout is unchanged. Historical
validation records retain their original model identifiers.

## Entry coverage and instruction effects, model v16

The [initialization contract](INITIALIZATION_CONTRACT.md) specifies the concrete
entry set independently of the abstract loader. Register assignments and
sequential singleton memory writes establish coverage at the admitted `Program`
boundary, with the explicit PC, SP, return-sentinel, cold-cache and empty-pipeline
conventions. Numeric CPSR initializers and conflicting PC/SP bindings are
unsupported. Image footprints use mathematical integers before address
conversion. Byte packing uses positions 0, 8, 16 and 24, and new images clear
stale instruction caches. This does not prove arbitrary source directives or
hardware startup conditions correspond to that `Program`.

The [instruction contract](INSTRUCTION_TRANSFORMER_CONTRACT.md) maps the supported
families to the calculated scalar, register, backward-guard and memory effects.
The value arguments compose with a repaired frame rule: operand buffers contain
reads as well as results, so only actual instruction writes may replace the
current architectural register values. Newly written buffered results forget
historical load links; fresh loads establish provenance from current memory.
Selected branch projections additionally rely on the documented occurrence,
guard-preparation and flushing protocol. No elapsed-cost selection is involved.

A source witness loaded 5 into R0, compared it, and then stored 3 to the same
address while ADD/MOVEQ/CMP retained an older buffer. Old retirement restored
invalidated load provenance. The repaired path preserves R0's numerical 5 and
the stored 3 without restoring that link. This is a metadata correspondence
defect, not an exhibited unsafe WCET. The audit also found SWI accepted with no
exception-handler effect or timing contract. Source preparation and the stage
entry points now give explicit Unknown for that unsupported instruction.

These arguments supply specific initial-state and local transformer premises
to fixed-point induction. Complete source/CFG correspondence, pipeline scheduling
and cache/timing correspondence remain open; the whole-analyzer theorem is not
claimed complete. Model v16 adds `initialization1:instruction-effects1`; older
certificates require regeneration and reference replay remains the default.

## Path preservation and counts

For the frontier/reference route, the [count contract](LOOP_COUNT_CONTRACT.md)
gives the conditional induction:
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
of complete cache transfers, sequential fetch ahead or pipeline timing.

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
source/CFG mapping nor restored the fixed-point algorithm in v9. The reference
frontier still uses bounded exploration; the v14 local route instead uses
collecting fixed-point closure and separately checked counter invariants.
Any componentwise fixed-point extension must use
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
reference consumer regenerates and compares the ledger as part of replay.
The v14 local consumer checks each supplied charge against its local transfer
and validates the count/flow witness without rerunning frontier exploration.

This closes composition for represented calculated executions. Connecting that
ledger to permitted concrete executions uses the pipeline timing abstraction
and composition argument, including startup, sequential fetch ahead and hazards.
The v20 pipeline contract records that correspondence separately from clock
telescoping. The selected final instruction defines program completion; trailing
fetched tasks are flushed. Internal summary durations
change task costs without equivalent clock delays; model v7 no longer generates
these summaries from source calls. The charge bounds clock time and task-cost
sums separately; their maximum does not establish a combined physical-time
model for those diagnostic pseudo-instructions.

## Status of the chain, model v21

| Link | Argument or enforcement | Scope and further work |
| --- | --- | --- |
| Input and initialization | v17 source layout/relocation and byte-hull containment compose with v16 entry coverage, image bounds, bindings and cold must caches. | Additional layouts and entry conventions need their own interpretation. |
| Values, flags and memory | Scalar containment, backward guards, current-memory effects, actual-write retirement and provenance forgetting, with operand reservations and ordered MEM/commit ownership. | Unsupported ISA/flag forms and unsupported handler contracts give Unknown. |
| Control flow | Independently checked source occurrences and CFG coverage; actual-PC checks; computed control targets retire before continuation fetch. | Unsupported recursion and control shapes give Unknown. |
| Pipeline and cache | Must-only fetch, extensive retirement join, fixed issued-prefix proof and collecting continuations connect cache containment to conservative timing in the phase-independent mode. | The proof uses the three-slot, in-order, unit-stage and control-flush rules; altered pipeline designs need a new recurrence. |
| Timing | The max-plus scheduler, common fetch prefix and joint absolute LR envelope/clock induction prove whole-execution domination for the supplied blocking LR contract. Model-aware normalization, retirement charges and telescoping transport it to checked costs. | The contract's service guarantee is an explicit premise. General overlapping local requests and optional TDM whole-pipeline composition remain outside this result. |
| Invariants and counts | Immutable initial/local closure supplies fixed-point induction; separate affine count inequalities and control progress supply traversal bounds. | Architectural invariant stabilization is not a count bound. The count producer requires an acyclic annotation graph. |
| LP and consumer | Checked capacities/flow constraints contain represented traversal vectors; edge coefficients cover their calculated charges; exact dual evidence bounds the objective. | This composition depends on the upstream calculated timing interpretation. Local checks remain separate from discovery and optimization. |

The cache-domain calculation establishes guaranteed-hit facts. A missing
promise may receive conservative abstract timing under the intended composition
argument; it does not establish a concrete miss. The implementation must agree
with that calculated operator. Neither a larger collecting implementation nor
a smaller benchmark state count establishes this correspondence by itself.

For the normalized local checker, the clock/occurrence quotient and sufficient
annotation inclusion must compose with the same coordinated transformer. The
checker preserves cache/scheduling structure exactly in coverage checks; it
does not independently widen caches or discard pipeline alternatives. The
thesis's discussion of history-sensitive unfolding does not permit deriving
counts from invariant stabilization. Separate count evidence supplies that part
of the current architecture.

## Subsequent work

The retirement/import audit is complete at the resource level. The
[boundary argument](PIPELINE_TRANSFORMER_CONTRACT.md#retirement-and-import-resource-containment-model-v20)
identifies current and historical copies, proves
`gamma(C) subset gamma(C join S)` over their common instruction image, and
establishes export/import transport and normalization commutation. Loading,
read-only instruction effects and exact image coverage preserve that common
image along checked reachable annotations. No synchronization defect or
unsafe certificate was established; the prescribed join remains unchanged.

The [scheduler calculation](FETCH_TIMING_ARGUMENT.md) and
[LR envelope induction](LR_COMPOSITION_ARGUMENT.md) complete that connection
for the supported blocking LR mode. The scheduler recurrence
first establishes a fixed cache-access/retirement-boundary order for arbitrary
hit/miss choices. Cache containment then gives pointwise conservative fetch
choices; monotonicity of the recurrence and the joint clock/envelope bound give
whole-execution timing domination. Exact scheduling coverage and clock/issue
renaming transport a coherent history through immutable annotations. The
charge ledger, checked counts and exact dual witness complete the conditional
upper-bound chain for this subset.

The optional TDM mode needs its own whole-pipeline timing-composition argument:
its phase-dependent delays do not satisfy the fixed-service clock equation.
The result above neither changes that mode's execution rules nor establishes
an unsafe bound for it. Extending the service or instruction subset requires
checking the stated premises again. The written derivation is not a
machine-checked verification of the implementation.

Separating modules and certificate components supports independent local
checking. Independently summarizing value, cache and pipeline analyses may
reduce some representation costs but lose correlations and introduce additional
pipeline uncertainty. A staged variant needs sound summary interfaces and a
comparison against the coordinated result; it is not an automatic cure for
state explosion. Compact count evidence remains a separate development task.

Physical-hardware applicability is outside the project objectives. No defect
in the thesis's LR composition argument follows from the experimental v19 TDM
observation. The guarantee being pursued remains conditional on the explicitly
admitted source, machine and service abstractions.

## Source correspondence, model v17

The [source correspondence contract](SOURCE_CORRESPONDENCE_CONTRACT.md) states the
accepted symbolic source/linker interpretation and the preservation argument.
The implementation fixes directive byte counts, string escapes, common storage,
relocation and metadata occurrence identity, then validates source relations and
structured CFG coverage independently of the certificate. Unsupported source
layouts give Unknown. The v20 pipeline contract connects this source argument
to the coordinated must-cache/pipeline calculation; physical-hardware applicability is not
an objective.

## Mechanized proof status: executable ordinary rounds and open machine integration

The written model-v21 argument above is distinct from the ongoing Rocq
implementation proof. The extracted component route still reports that
machine-semantic instantiation remains open; it does not certify a whole
source execution merely because count and LP checks succeeded.

The recent extensions prove these additional connections:

- A selected control's phase and remaining scheduling rounds are derived from
  finite past observations. Updating before discarding younger work preserves
  the selected scheduling observation, emitted cache events, global cache and
  selected snapshot. Its local drain emits one final synchronization, without
  hypothetical completion of younger work or loss of previously issued effects.
- Pending LR completion now applies to growing arrival streams without a fixed
  finite global catalogue. FIFO and positive sizes turn sufficient completed
  owner service into a departure witness; the explicit pending-service contract
  supplies that service. Stable request IDs now give exact equality between
  the owner-prefix block and the computed partition block, identifying its
  deadline with the existing max-plus recurrence.
- Coherent departure observations with unique IDs identify one immutable event
  for each request. Every matching observed departure is covered by the local
  LR service transition and the calculated abstract transformer, including
  nonleast incoming abstractions. Completion is derived before constructing
  the local service horizon; no final busy-period completion is assumed.
- Numeric and B/BL retirement includes the mandatory architectural PC update
  and identical computed task target. One immutable typed image supplies the
  instruction and its effects. Expected continuation equality only filters the
  calculated result; it does not establish CFG alignment, image membership or
  a correct call stack.

- One executable ordinary numeric core now derives instruction effects,
  operands, reservations, exact-cache access and retirement from three slots
  and an immutable image. The stored sequential PC is checked against the
  occurrence address plus four. Waiting states retain the incoming core;
  resume recomputes its successor rather than trusting supplied preparation.
- Generated request histories establish fresh global LR identities, arrival
  alignment, prior completion and owner FIFO. Pending service gives bounded
  resume; finite runs inherit the LR abstraction theorem. Computed cache event
  words also inherit coordinated must-cache and clock/envelope coverage. The
  cache shadow follows the generated actual word, not an independently
  scheduled abstract machine.

Stronger common-core semantic well-formedness, control/flags/memory integration,
source/typed-image/CFG and cache-key correspondence, separately scheduled
actual/calculated timing alignment, coordinated normalization and
machine-to-count/charge/flow interpretation remain open. Terminal states are
not yet defined by the new core: image exhaustion can continue idle ticks, so
finite-prefix timing does not establish program termination. The external
service contract and departure trace admission remain explicit; arbitrary
representation admission alone does not establish the proof history invariant.
Global LR request IDs remain separate from local occurrence IDs. The paper's maximal-period relation is
separate from the explicit pending-service model condition and the proved
bounded local service horizon. The format-3 consumer and final arbitrary-certificate
acceptance theorem are not yet instantiated.

The representation-preservation extension now proves closure of the existing
ordinary-core admission predicate under successful preparations and public
transitions. It also preserves the global and saved-cache age/value conditions
and composes these facts with the generated LR history. This applies to arbitrary
admitted input representations, independently of reachability or producer origin.
Stronger phase ordering, operand/snapshot provenance, full cache representation,
source exits and progress remain open. The
[preservation audit](../audit/2026-11-01/machine-preservation/status.json) records
this narrower closure result separately from the timing and acceptance claims.

The finite-program extension adds a restricted ordinary typed-program profile
with an independently constructed dense image and explicit drained exit. It
derives preparation totality, cursor preservation, strict logical-work progress
and completion using the LR pending-service result. Public executions preserve
an Await-phase invariant, so a pending request cannot be treated as a completed
program and polling cannot masquerade as an execution step. The natural rank
is a termination argument, not a timing charge or a loop-count certificate.
The [finite-program audit](../audit/2026-11-01/machine-program/status.json) records
the explicit service premises and narrow profile. At that termination stage,
source/CFG and architectural correspondence, richer instructions, abstract
timing, count/charge/flow instantiation and full consumer acceptance remained
open. The current modular results are summarized near the start of this document.
Runtime Haskell and
the extracted component route are unchanged.

The [formal proof map](../formal/README.md) and
[executable-round audit](../audit/2026-11-01/machine-blocking/status.json) record
the exact declarations, assumptions and validation evidence. The producer,
optimizer and default consumer behavior are unchanged by these proofs.
