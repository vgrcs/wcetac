# General CFG transition contract and implementation correspondence

Status: implementation in progress. This document governs the new CFG profile;
it does not promote that profile or supersede the existing verified straight-line
consumer. Its first acceptance gate is **not yet discharged**: branch preparation
refinement, unified comparison/branch scheduling and their correspondence proofs
remain open.

## Authority and separate semantic levels

The sources are thesis section 6.8, pp.126–139, equations (6.29)–(6.40), and the
actual definitions cited below. The thesis specifies five logical stages, an
in-order non-predicting pipeline, data dependencies waiting for writeback, and
control flushing. `Coord` has N task slots; N is not the number of stages. The
existing implementation uses three task slots. Three slots must not be described
as a three-stage architecture.

The new formal profile retains the independently declared local-memory contract
of `COLLECTING_PROFILE.md`. Concrete instruction caches are exact LRU caches;
abstract must information covers possible concrete hits and misses. It does not
import the LR or TDM timing route. The Haskell v21 forced-miss calculation and
its service timing are not identical to this collecting profile. Comparing their
individual schedules is not a valid equivalence test.

Three operations must remain distinct:

1. A concrete round executes stage effects and publishes machine changes.
2. An abstract round covers those concrete outcomes, preserving coordinated
   resource/cache/pipeline alternatives and their timing observations.
3. Selecting a CFG guard refines an abstract resource environment. Re-evaluating
   an already computed abstract guard buffer under that refinement is bookkeeping,
   not another execution of concrete EX. It requires a concretization proof.

The Haskell implementation is evidence about implementation behavior, not the
specification by fiat. A discrepancy is repaired or given a correspondence proof;
no extra drain, stall or restricted execution universe is inserted to avoid it.

## Round and instruction-boundary order

- Arbitration and resource availability use the incoming round state. A slot
  retiring in the round is not available for issue in that same round.
- Fetch uses the incoming fetch cursor and publishes its instruction-cache access
  exactly once. An occurrence retains its instruction address. PC operands use
  that address plus four, not the fetch cursor or the retired PC.
- DI imports current dependency-safe operands. Structural and data stalls retain
  the task and the relevant elapsed work; a stall is not an unsupported operation.
- Slot updates are computed from the common incoming context, not by folding the
  newly written architectural state through the remaining slots.
- Publish time and cache effects of the updated vector before control flushing.
  Flushing removes task ownership; it cannot undo a completed cache access.
- Publish resource releases and architectural effects in the declared commitment
  order. General-purpose registers receive only the retiring instruction's writes;
  the existing numeric convention writes the wrapped retired PC into R15 separately
  from the fetch cursor.
- While a selected control occurrence is pending, gate fresh target fetches. At
  its WB completion, use its calculated target; the CFG continuation is checked
  against this result and does not supply an early fetch address.
- A selected-instruction transfer stops on that occurrence's completion. It retains
  residual configurations unless control-flush rules have actually made them idle.
  It is neither whole-program simulation nor a drain at every CFG boundary.

This order specifies the intended correspondence. In particular, helper calls
sequenced in a regression are not evidence that the corresponding operations are
permitted to bypass incoming-state arbitration in one physical round.

## Correspondence inventory

| Rule | Thesis basis | Haskell | Rocq status / outstanding obligation |
|---|---|---|---|
| Five stages; N task slots | §6.8.1, (6.30)–(6.34) | `Arm.Pipeline`, vector of three tasks | `MachineRoundCore` uses three slots; `RoundOldDone` represents synchronized WB. Preserve stage/resource exclusivity in the extended model. |
| Common-context simultaneous updates | (6.36), §6.8.2 `regular` | `nextAlternatives`, `applyAlternatives` | Numeric preparation exists; integrate comparison/branch into the same operation. |
| Saved PC operand | §6.8.2 `fetchInstr` | `occurrencePc`, `decodeOperands` | Existing occurrence and register lemmas; preserve through new task forms. |
| Data dependency until WB | Fig.6.13(b), `regular DI` | resource blocking, `cpsrToContext` | Flag inventory and gate proved; actual scheduling/commit preservation still required. |
| Comparison flags | §6.7 comparison transformers; §6.8 resources | comparison execution, buffered writeback | `MachineComparisonCommit` proves checked retirement; successful guards must follow from the unified invariant. |
| Selected guard refinement | backward comparison and branch interpretation, §§6.7–6.8 | `prepareBranch`, `setCompl`, `executeInstr` | Recent helpers use concrete flags and DI-entry restrictions. Need a refinement theorem for actual abstract buffers, not a new concrete re-execution rule. |
| Cache publication before discard | cache resources in (6.34)–(6.36) | `cacheToContext` before `flush` | Prefix publication proofs reusable; instantiate with executable control rounds. |
| Control hazard / target at WB | Fig.6.13(c) | `deferControlFetchBy`, `flush` | Isolated driver and retirement checks exist; derive first-selection projection and target gating. |
| No lost older work | in-order semantics and data dependencies | `waiting` age checks in `stepAlternatives` | Guarded checks are not preservation proofs. Prove valid transfers satisfy them. |
| Completion with residual state | (6.39)–(6.40), selected WB observation | `completeAlternatives`, `keep` | Generalize closure while keeping live configurations. Empty-boundary adapters alone are insufficient. |
| Collecting alternatives | (6.37)–(6.38), powerset union | incoming pipeline alternatives | Direct hit/miss containment exists for the formal numeric profile; extend it without pruning by elapsed cost. |
| CFG location vs issue identity | program-point indexing in §6.8.1 | explicit occurrence identity | Renaming lemmas reusable. `PositionedProgram` source-index increment remains straight-line-only. |

The thesis's deterministic conservative-miss timing argument is not silently
substituted for the chosen direct-containment profile. Conversely, hit/miss
splitting in that profile is not claimed to reproduce every v21 intermediate
abstract state.

## Guard preparation: phases and required interpretation

`prepareBranch` currently performs the following selected-occurrence updates:

| Input task | Update | Required unchanged observations |
|---|---|---|
| Fetched | Import selected register environment, CPSR and saved PC operand | phase, allocation timing, occurrence, source instruction, snapshots |
| Decoded | Same import | same frame |
| Stalled Data | Same import, retaining stall reason | same frame and pending work |
| Stalled Structural | Same import, retaining stall reason | same frame and issued cache effects |
| Executed | Import environment and recalculate abstract result buffer | existing EX allocation and elapsed time; no new EX round |
| Ready / Done / nonselected | No preparation | entire slot |

The added `ControlFlowTests` regressions check this frame for the five handled
forms, alongside the existing selected-result test and grouped/separate execution
witnesses. Constructed phase fixtures test helper behavior; they are not claimed
to prove reachability of every fixture.

The missing theorem must quantify over concrete executions represented by the
selected/refined annotation. For each such execution, recalculated guard results
must still contain its branch effect, with the same timing and ownership frame.
It must not assume that new arbitrary flags replace historical concrete flags.
The older DI-only adapters remain restricted until this theorem and the executable
phase mapping justify their use.

## Classification of recent helpers

- `CollectingBranchBoundary`: conditional continuation after a proved drained
  control boundary; not a general CFG-edge transformer.
- `ControlRoundCharges`: timing composition under explicit operational observation
  and progress premises; labels cannot be supplied as authoritative certificates.
- `ControlBranchRetirement`: checked three-slot isolated completion; not proof that
  all selected entries are isolated or that earlier work may be discarded.
- `BranchControlEffects`: effect calculation and isolated EX/MEM suffix; not a
  model of all phases handled by abstract guard preparation.
- `BranchFlagDependencies`: branch-decision stability; does not equate current
  registers with saved operands or permit flushing older arithmetic work.
- `MachineComparisonCommit`: actual-slot checked publication and architectural
  composition. Cursor, operand and oldest-occurrence checks are still preservation
  obligations. `machine_comparison_then_branch` spans a publication boundary;
  it is not same-round forwarding or a new decode scheduling policy.

Retain these proved results, but do not import them into an acceptance theorem
with unproved scheduler facts disguised as admission assumptions.

## Failure meanings and integration gates

| Situation | Meaning and required behavior |
|---|---|
| Resource unavailable / older dependency pending | Genuine stall; retain represented execution and its timed successor. |
| Unsupported instruction, service profile or address | `Unknown`; obligation remains open. |
| Invalid certificate references, false coverage, malformed encoding | `InvalidEvidence`; no certified bound. |
| Invalid concrete representation / violated provenance check | Diagnose at the appropriate boundary; prove preservation for admitted executions. Do not remove that execution as infeasible. |
| Guard has no represented satisfying valuation | Empty successor only with the calculated infeasibility justification. |
| Work budget exhausted | `Unknown`; never convergence or a traversal bound. |

Before the first gate can close, all phase mappings above need declared
concretizations and a preparation-refinement proof, and the unified round must
have one instruction/effect/resource inventory including the intended unconditional
branch form. The present `order_instruction` subset does not itself supply that
unconditional constructor. Its extension must update architectural proofs and
source admission together, not classify a new parser constructor as supported.

Subsequent gates are machine-invariant preservation, collecting CFG closure,
independent count-to-flow/timing composition, and finally the extracted consumer
acceptance theorem. No count bound is used to obtain invariant closure. No new
CFG capacity theorem is inferred from the straight-line `5 * count` lemma.

## Architectural fixed-point instance and refinement

`OrderLocalClosure.v` instantiates the existing `Invariant` interface with the
calculated ordering/value domain and backward comparison transformers. Unlike the
older `order_check` scan, each derived successor has a supplied, bounds-checked
coverage reference; the checker does not search all annotations for a match.
Unknown transfers fail validation and are not interpreted as empty successors.
A missing instruction is a terminal obligation only at the declared exit.

Its accepted table denotes a pre-fixed predicate of the monotone collecting
functional `initial union post`. The existing fixed-point induction theorem gives
coverage of the least reachable semantics. The finite table is evidence for a
predicate, not itself asserted to be a complete lattice. Nonleast annotations
are accepted. Counts, pipeline timing and inference are excluded by an audited
transitive dependency boundary.

`order_local_refined_successor` establishes the relevant refinement fact: if a
selected interval/flag annotation is included in a checked row, its concrete
successors remain covered by that invariant. `order_local_recalculation_contains`
shows that recalculating its abstract results still covers those successors.
Neither theorem introduces an additional transition or elapsed-time charge.
They do not assert optimality or syntactic equality of old/new result buffers.
Selection must use the saved/evolved comparison interpretation, as established
by `AssemblyControlSegments`, not a stale condition on overwritten values.

Tests accept a self-loop with no traversal bound and a sound nonleast invariant;
they reject missing backedges, omitted complementary outcomes, false infeasibility,
invalid references and false exits. This deliberately makes no termination claim.
The instrumented checker visits the explicit rows and coverage entries once.
Pipeline phases, cache snapshots, publication and elapsed frames are not yet
instantiated by this architectural result. The first pipeline integration gate
therefore remains open. There is no new public executable or certificate version.

## Clock-free collecting pipeline closure

`CollectingLocalClosure.v` now instantiates immutable local fixed-point validation
for the existing numeric round relation. The older `CollectingInvariant.v`
instance remains available; it uses absolute clock bounds and the straight-line
program interface. The new instance compares configurations without accumulating
absolute elapsed clocks in invariant rows. It retains slots, phases, operands,
cache snapshots, occurrence names and pending effects. It does not yet normalize
occurrence names or remove the request counter.

An independently supplied entry region defines the initial predicate. Kernel-derived
round alternatives are conservatively reified and checked against supplied coverage
references. Sufficient inclusion and successor containment establish a pre-fixed
predicate; fixed-point induction covers every reachable state. Finite tables encode
predicates in the powerset semantics, and need not be least invariants. Unsupported
round computation fails validation rather than returning an empty successor set.

`pipeline_local_closure_and_charge` pairs configuration coverage with the existing
completed-round elapsed-charge inequality. Charges remain outside the invariant
coordinates. No traversal bound, producer convergence or optimization is required.
Tests retain both uncertain fetch outcomes, reject missing/incorrect references and
false terminal claims, and accept closure including idle rounds after retirement.
Such idle closure deliberately establishes neither termination nor a WCET bound.

Status: **machine invariant interface instantiated for the existing numeric round
relation**. Loader initialization into the independent entry region, unified branch
rounds, normalized convergence, progress and general CFG timing acceptance remain
open. In particular, this is not a proof that every admitted nonterminal state can
step. No new public consumer profile or executable is exposed.

## Branch decode: saved address and pending older effects

The branch DI helper in `MachineComparisonCommit.v` no longer requires the
architectural cursor to equal the decoded occurrence address. That check had
conflated decode with architectural retirement. Instruction lookup and target
calculation use the immutable occurrence address. An older live comparison (or
unclassified older instruction) produces `BranchWaitForFlags`, not absence of a
successor. Older non-flag arithmetic may remain live. Invalid branch semantics
or an unsupported target produces `BranchDecodeUnsupported` separately.

Supported DI decode has a progress theorem when flag dependencies are clear and
both branch addresses are nonnegative. Its target is stable under the already
formalized retirement prefix of older non-flag work, even when that work changes
registers and the architectural cursor. This is only target stability: saved
registers cannot replace the eventual committed register file, and older effects
must not be flushed. The sequential CMP/branch architectural composition theorem
now explicitly requires cursor agreement at the architectural boundary instead
of imposing it on all decode decisions.

`BranchDecodeValues.v` relocates the existing value annotation to the saved
occurrence address and invokes the existing calculated successor transformer.
Its containment theorem covers decoded targets for every represented state,
including uncertain guard outcomes. It introduces neither a new domain nor a
pipeline-draining premise. This is a decode-observation transformer, not a full
round transformer or an architectural retirement step.

Regressions cover all three slot positions, older arithmetic versus comparison,
unknown older instructions, negative targets, distinct architectural/fetch/saved
PCs, and preservation of target selection across an older register update.
Status: **decode transformer containment and conditional progress proved**.
Unified comparison/branch rounds, their invariant preservation, and their lifting
to the clock-free collecting CFG checker remain open. The helper changes do not
change Haskell scheduling or expose a new consumer profile.

## Collecting comparison publication with live slots

`CollectingComparisonCommit.v` now lifts the comparison retirement component to
the existing joint architectural/pipeline concretization. Calculated comparison
partitions determine successor value/flag annotations; the selected MEM slot
becomes retired, while other slots, cache state, fetch cursor and occurrence/request
counters remain intact. The pipeline register file preserves committed general
registers and receives only the retired PC update. In particular, a task's older
operand snapshot never replaces unrelated current registers. The value and
pipeline interpretations remain conjunctive; no new abstraction is introduced.

Containment covers every successful concrete comparison publication represented
by an input annotation. Separately, `comparison_retirement_ready` expresses the
scheduler obligations (phase, instruction, operand provenance, architectural cursor
and oldest occurrence order) without assuming a successful result.
`machine_comparison_commit_progress` derives an actual publication from those
facts. The combined coverage/progress theorem requires them explicitly. They are
not yet derived from the full machine invariant and must not be inferred merely
from abstract transfer success. Thus there is no claim that every represented
state in an arbitrary annotation is ready to retire.

Regressions cover negative/zero/positive comparison partitions, a younger live
branch, unrelated register changes, separate retired/fetch PCs, preserved cache
and counters, and subsequent calculated backward/fallthrough branch outcomes.
A concrete fixture also discharges the readiness premises and obtains progress.

Status: **comparison publication transformer proved**, with a separate conditional
progress theorem. Publication is a component of simultaneous round update, not an
extra execution step or independently charged instruction. Whole-round integration,
invariant-derived readiness and general CFG coverage remain open; the existing
numeric consumers and public certificate formats are unchanged.

## Comparison retirement inside common-input rounds

`ComparisonRound.v` integrates comparison publication with the ordinary three-slot
round operations. A comparison in MEM is selected from the incoming slots; all
other stage updates and issue arbitration use that same incoming core. Publication
then combines their outputs through `machine_round_publish_preparation`. It does
not advance stages over the already committed comparison state or add a second
publication/time step. One `order_program` supplies comparison semantics and the
ADD/SUB numeric projection; the parameter record's numeric image is not a second
authoritative program.

The executable extension currently handles a retiring comparison alongside ordinary
numeric advancement, waiting branch DI, branch miss-FI advancement and supported
numeric fetch. The pending-writer theorem derives the branch flag stall from the
actual older comparison in the slots. New flags become available at the next
boundary. The live-slot visibility theorem reuses ordinary arbitration's proof
that fresh issue never overwrites an incoming active slot. General registers come
from the current committed file; numeric EX results remain buffered. Cache changes
from a concurrent fetch survive comparison publication.

Timing is one existing `local_round_step`, labelled by the combined fetch events
and miss result. There is no independent CMP latency added to that round. Tests
exercise simultaneous CMP retirement/numeric EX/branch stall, next-boundary flag
capture, buffered writes, incoming reuse priority, cold/warm fetch with preserved
cache effects, and explicit unsupported or invalid cases.

This remains a **partial executable round extension**, not a completed machine
invariant instance. Comparison fetch/decode/EX and other branch phases return
`Unknown`; they must not be treated as infeasible paths or a restriction on the
intended semantics. The component readiness checks still need invariant-derived
success, and the combined round still needs collecting containment and progress.
The existing numeric consumers are unchanged; no new certificate format or public
CFG profile is exposed.

## Comparison phases and shared resource keys

The comparison route now also prepares fetch, miss-FI, DI and EX rounds before
retirement. This supersedes the earlier restriction to incoming MEM comparisons.
`comparison_pipeline_prepare` dispatches pre-publication rounds and comparison
retirement through the same arbitration and publication operations. Pre-publication
rounds preserve architectural state and committed registers. DI captures current
operands only when selected and resource-clear; EX preserves those operands into
MEM. Comparison flags remain unobservable until retirement, where the existing
publication calculation reads that immutable snapshot. No extra task field or
extra time step is introduced for this delayed calculation.

`comparison_round_keys` supplies canonical resource keys for ADD/SUB, comparisons
and ordering branches. Decoded comparisons reserve their source register and flag
resource. Both numeric DI and comparison DI now consult the same inventory;
unknown live reservations block decode rather than being treated as empty.
`comparison_round_clear_excludes` proves exclusion of every occupied requested
key. This is a resource decision theorem, not yet the complete operand-provenance
preservation argument.

`CollectingComparisonStages.v` proves that these resource decisions agree for
represented concrete and abstract slots. Its stage containment theorem constructs
a corresponding concrete result for each represented state, covering advancing
and stalled DI, miss-FI and EX cases. It reuses interval operands, collecting slot
interpretation and existing capture/phase lemmas. It needs neither reachability
nor traversal bounds nor a new abstract domain.

Regression traces run a comparison from cold initialization through retirement,
checking that flags appear only at retirement and the cache/request counters are
updated once. Additional cases cover current-register capture, aliases in hazards,
unknown reservations and preservation of interval operands through EX.

Status: **pre-retirement comparison stage containment and stage progress proved**;
an executable cold comparison trace now reaches retirement. Remaining obligations
include collecting fetch and whole-round composition, invariant-derived readiness,
numeric retirement in the combined route and remaining control phases. This is
not a completed general CFG consumer or an end-to-end WCET acceptance theorem.
The numeric consumer defaults and certificate formats remain unchanged.

## Acceptance milestone: countdown invariant, without traversal evidence

The organizing target is now the complete loop
`0: SUB r0,r0,#1; 4: CMP r0,#0; 8: BGT 0; 12: exit`.
Completion requires value/cache/pipeline invariant stabilization without count
inputs, followed by independent initial-inclusion and local-closure checking.
A concrete execution test, a finite trace, or a bound on the number of test
rounds does not satisfy that target.

`CfgRound.v` connects the existing operations into an executable transition that
handles this program's arithmetic, comparison and conditional branch. There is
no special loop instruction, backedge case or traversal bound. Kernel-derived
slot selection dispatches retirement, and the existing common-input publication
combines stage effects. Arithmetic checks buffered writes and the retired PC
against `order_next`; comparisons reuse the existing checked publication.

At branch DI the existing `branch_decode_effect` calculates a saved control
decision; the task result buffer stores its target. EX advances the buffered
decision without rereading flags. Fetch is redirected only at branch retirement.
This is a representation of the previously calculated branch decision, not a
claim that hardware makes the target visible at DI. Its complete correspondence
with the existing control projection remains to be proved. Retirement checks
agreement with the current architectural branch semantics. That defensive check
is not a substitute for proving saved-decision stability.

Selected pending control gates fresh fetch. Slot updates and cache publication
precede flushing; selected-control admission checks that no older work is lost.
These operations retain the shared slot representation. They do not drain at
ordinary CFG boundaries. The successful-step architectural theorem allows either
an unchanged architectural state or one `order_step`. It does not yet establish
that all intended executions can continue through the defensive checks.

`CfgCountdownTests.v` executes the complete countdown from `r0=3` and observes
retirement PCs `[4;8;0;4;8;0;4;8;12]`, nine instruction occurrences and a drained
exit. The same transition handles `r0=1` and a complementary forward branch.
Tests also detect inconsistent buffered writes, stale branch targets and control
selection that would discard older work. The test runner has a finite diagnostic
budget; this is not producer iteration fuel or count evidence, and must never
be used as such.

Current status against the milestone:

- Complete countdown execution through the integrated transition: demonstrated.
- Architectural correspondence of successful transitions: proved.
- Value/cache/pipeline collecting transformer for that full transition: pending.
- Count-independent normalized invariant stabilization: pending.
- Independent local checking of the resulting countdown invariant: pending.

The next work must advance those last three items on this same program. Existing
component proofs should be reused where needed; their number is not a completion
criterion. Existing consumers, certificate formats and defaults are unchanged.

### Count-independent collecting closure witness (2026-11-13)

The next three executable items above now have a diagnostic implementation.
`CfgCollecting.v` lifts the integrated countdown round to existing interval,
backward-guard, must-cache and collecting-pipeline operations. Unknown cache
residency produces both hit and miss alternatives. All stages read the common
incoming state. An unsupported alternative propagates `Unknown`; it is never
removed as infeasible. Architectural retirement synchronizes GP intervals with
kernel-derived architectural successors. Its intended interpretation requires
coherent concrete architectural and pipeline GP files; this requirement still
needs initialization and preservation proofs.

`CfgLocalClosure.v` pairs the architectural annotation with a finite pipeline
annotation, preserves architectural PC across occurrence normalization, and
instantiates the executable immutable local checker. Product inclusion is proved
to preserve the declared coherent interpretation. **This does not yet instantiate
the concrete reachability theorem:** whole-round containment, progress, and
normalization correspondence for this integrated CFG transition remain open.
The declared exit is terminal only with reusable pipeline slots.

`../ocaml/producer/cfg_closure_demo.ml` is an untrusted worklist producer. It grows a
collecting set by union, using existing inclusion to reuse covering entries,
until its queue is empty. There is no iteration budget or traversal-count input.
It then freezes annotation and coverage arrays; the extracted checker computes
all local successors again and checks supplied coverage references without
search. The demonstration covers:

| Independently supplied entry/problem | Annotations | Local obligations |
| --- | ---: | ---: |
| Countdown, `r0` in `[1,3]` | 145 | 152 |
| Same entry covered by nonleast `[1,4]` evidence | 149 | 160 |
| Stationary positive loop, decrement zero | 113 | 120 |

The stationary variant's checked graph contains a cycle. This test deliberately
separates invariant stabilization from termination: it supplies no count proof
and obtains no termination or WCET verdict. Missing successor references and
out-of-range references are rejected. Each local annotation and successor
obligation is visited once by the checker (domain and arithmetic costs separate).
Producer inclusion search is linear in the existing table per proposed state;
no producer complexity or general convergence result is claimed.

The witness uses cache capacity three for the three instruction addresses. It
retains request identities, pending phases and saved snapshots. Consequently it
does not resolve convergence when misses recur indefinitely: any quotient of
inert request identities still needs an interpretation-preservation argument.
Clock accumulation is absent from these invariant configurations; elapsed-charge
and timing composition are not certified by this diagnostic.

After compiling the proof dependencies, run in the pinned environment:

```sh
OPAMROOT=/tmp/wcetac-formal-opam opam exec --switch=wcetac -- \
  python3 formal/test_cfg_closure.py /tmp/wcetac-loop-build \
  --report /tmp/wcetac-loop-build/cfg-closure-tests.json
```

The regular `formal/build.py` also runs this extraction test. Existing verified
consumers and defaults are unchanged. Current status: executable CFG collecting
stabilization and abstract local closure demonstrated; product inclusion proved;
**whole transformer proof and machine invariant instantiation remain open**.

### Integrated containment proof progress (2026-11-13)

`CfgCollectingSound.v` now proves containment for generalized fetch (both cache
outcomes), saved branch decisions through FI/DI/EX, numeric/comparison slot
updates, all three simultaneous slots, cache/event publication, and control
flushing. `acfg_prepare_nonretiring_contains` connects these to the complete
executable preparation when no task retires. This includes live pipeline work;
it is not a drained or serialized boundary theorem. Structural selection is
proved to agree between represented concrete states and abstract slot shapes.
The statements quantify over arbitrary represented states, not producer traces.

The round-assembly theorem explicitly assumes containment of the retirement
argument and next architectural state when one is supplied. It does not hide a
proof of retirement in that assumption. Completing `acfg_prepare` containment
requires discharging those premises from `cfg_retirement`, followed by coherence
preservation, total progress under admission and normalized-CFG correspondence.
The successful-result hypotheses still do not exclude concrete stalls or failed
defensive checks. No verified CFG consumer verdict is enabled by these results.

Proof work exposed and repaired a private-register mismatch. A represented
numeric task can contain extra buffered writes, even if the producer normally
never creates them. The concrete numeric commit applies those writes, whereas
the first abstract retirement preserved private keys unchanged. Abstract numeric
retirement now applies its buffered effects before overlaying independently
calculated GP intervals and the retired PC. Comparison and branch retirement
continue preserving private keys, following their concrete operations. The
`acfg_commit_registers_contains` theorem covers the overlay; regression witnesses
check both concrete and abstract publication of an extra CPSR-key write. No new
execution rejection or producer-reachability admission condition was introduced.

### Retirement and complete-round containment (2026-11-13)

The retirement premise in the previous assembly theorem has now been discharged.
`acfg_retirements_contains` derives a covering retirement alternative directly
from the architectural successor transformer and the concrete buffered commit.
It covers numeric, comparison and branch retirement, including private buffered
keys. It preserves the exact retired occurrence and PC and covers its cache
snapshot. No producer-origin or reachability premise is used.

`acfg_prepare_contains` now proves containment for the **complete integrated
round**, including rounds with retirement and live work in the other slots.
The theorem derives the matching abstract slot/control choices and combines
retirement with simultaneous publication and flushing. Both transfer calls must
succeed. Every concrete successful result is represented in the abstract output;
unsupported abstract alternatives are still propagated rather than discarded.

The architectural/pipeline GP-file coherence premise is established by
`cfg_initial_gp_coherence` and preserved by
`cfg_prepare_preserves_gp_coherence` for every successful round. Thus it is an
inductive property of executions from those initial states, not a condition
requiring annotations to originate from the producer.

No executable transition, admission rule, normalization policy, default consumer
or traversal-count interface changed in this iteration. There was no departure
from the agreed plan. Status: **integrated successful-round transformer proved**;
GP coherence initialized and preserved. Still open are progress under the full
admission invariant, remaining machine preservation and the normalization bridge
needed by the normalized immutable fixed-point checker. This does not yet prove
that a failed defensive check cannot occur in an admitted execution, nor does it
authorize a verified CFG WCET verdict.

### Occurrence-coordinate correspondence (2026-11-13)

`CfgOccurrenceNames.cfg_rename_prepare` proves that the complete integrated CFG
transition commutes with an order-preserving renaming of occurrence identities.
It covers issue, comparison dependencies, branch decisions, arbitration,
retirement, common-input publication and flushing. Both successful and `Unknown`
results commute; the proof is not limited to successfully executed traces.
Architectural state and source addresses are unchanged, and event identities
are renamed consistently with their owning tasks.

The general theorem requires preservation of order on the current live/fresh
support and successor compatibility at the fresh counter. Canonical rank alone
need not preserve successor outside its support. `cfg_normalize_prepare` therefore
reuses the existing `round_extend_names` rule for the newly created identity and
proves that this extension agrees with canonical normalization on the incoming
state. The premise is that each live name precedes the fresh counter. It is a
structural well-formedness obligation, not a new executable admission test;
its preservation for the integrated CFG transition remains to be discharged.

`cfg_normalize_architecture` confirms that renaming preserves registers, fetch
cursor, caches, service state and request counter. No clocks, pending delays or
cache effects are removed, and repeated source addresses retain distinct live
occurrences. The regression suite runs the countdown with normalization before
every round, checks all four stored branch phases, retains corrupted-target
`Unknown`, and demonstrates why collapsing names is invalid: it can hide an
older comparison's flag dependency.

No transition or normalization policy changed. Current status: complete-round
renaming correspondence proved with the explicit freshness premise. Connecting
repeatedly canonicalized successors to the immutable invariant checker, proving
freshness preservation, and the remaining admission/progress arguments are still
open. No new verified CFG consumer verdict is exposed.

### Freshness established for CFG prefixes (2026-11-13)

`CfgFreshness.v` discharges the live-before-fresh premise of the preceding
normalization theorem. Every initial core is fresh, and
`cfg_prepare_preserves_freshness` proves preservation by the complete integrated
round. Retained tasks keep their identity; newly issued tasks use the previous
fresh identity while publication increments the counter; retirement and flushing
do not introduce another live identity. The result covers arithmetic, comparisons
and branches, without draining or an additional executable admission check.

`cfg_normalize_preserves_freshness` proves that canonical occurrence renaming
also preserves the property. `cfg_prefix_names_bounded` establishes it throughout
any finite prefix of successful machine steps from initialization, using ordinary
reflexive-transitive closure, not a traversal bound. Consequently,
`cfg_prefix_normalization_correspondence` applies the complete-round normalization
theorem at every such prefix endpoint without requiring a separate freshness
assumption from the caller. Freshness does not assert uniqueness or full machine
well-formedness; those remain distinct properties.

`CfgFreshnessTests.v` also proves preservation through the diagnostic countdown
runner when normalization is performed before every round, checks allocation
after renaming an empty core with a large fresh counter, and rejects the logical
freshness claim for a task whose identity equals the purported fresh counter.
The runner's fuel is confined to tests; neither preservation nor normalization
proof uses a loop count or iteration limit.

Status: freshness initialization, preservation and prefix correspondence proved.
No executable transition, consumer admission or normalization policy changed.
The successful-prefix relation does not imply that every nonterminal state can
step. Canonical successor coverage for immutable fixed-point checking, remaining
machine preservation and progress are still open; no new WCET verdict is exposed.

### Normalized invariant checker instantiated (2026-11-13)

`CfgCanonical.v` completes the successor-normalization bridge. Canonical rank
is invariant under order-preserving renaming, and a successful CFG round uses
only prior live names, the current fresh name and its successor counter. The
support fact is derived from the previously proved transition equivariance:
a map fixing those names cannot change the input or its result, so an unrelated
output identity would contradict equivariance. This reuses the round proof
rather than introducing another implementation of stage execution.

`cfg_normalized_successor` proves that executing a canonically renamed input and
then canonicalizing its successor yields the same configuration as canonicalizing
the original successor. Freshness supplies the extended-map order argument and
is preserved by the existing theorem. Architectural state, cache/service state,
buffered effects and request counters remain intact.

`CfgCheckedInvariant.v` now instantiates the existing powerset/fixed-point
validation theorem with the normalized CFG annotations:

- Concretization covers coherent, fresh concrete states through normalized
  occurrence coordinates; admission does not require producer origin.
- Sufficient inclusion preserves that interpretation.
- Every successful nonterminal concrete successor is covered by a kernel-derived
  abstract successor, then by the checked reference in the immutable table.
- The declared terminal test is architectural exit plus reusable slots, and is
  proved to agree between each annotation and its represented states.
- Accepted tables are pre-fixed points and cover the least reachable semantics
  of this successful-step relation. Nonleast tables are permitted.

The entry region is supplied independently of the evidence. A separate theorem
in `CfgCheckedInvariantTests.v` proves that the countdown entry includes every
initial `r0` in `[1,3]`, with the declared initial values of other registers and
flags. `cfg_checked_reachability` is quantified over arbitrary evidence; it
assumes neither producer convergence correctness nor traversal bounds.

**Precise limit:** the step relation contains successful `cfg_prepare` calls
before the independently declared drained exit. The theorem establishes concrete
successful-prefix coverage. It does not yet prove that every admitted
nonterminal state can make a step, exclude infinite execution, validate charges,
or establish WCET. Those require the remaining progress/preservation and
count/timing/LP composition arguments. The public verified WCET route is unchanged.

The extracted demonstration still uses the same checker and worklist, with
145 annotations/152 obligations for the countdown. Its status text now reports
proved concrete prefix coverage while explicitly withholding progress,
termination and timing certification. No semantic or admission policy changed;
this iteration follows the agreed domain/fixed-point approach.

### Progress audit and numeric buffered effects

`CfgProgressTests.v` makes the remaining progress gap explicit. A normalized
annotation with a MEM task for `SUB r0,r0,1`, architectural `r0` in `[1,3]`,
and buffered result `99` passes representation admission. It contains a fresh,
GP-coherent concrete state with `r0=3`. The abstract transfer returns two cache
alternatives, but the concrete transfer returns `Unknown RoundInvalidTask`.
This state is not asserted reachable. Thus representation admission plus the
current concretization cannot justify universal progress; successful-prefix
coverage remains valid. No execution is discarded by this diagnostic theorem.

`CfgBufferedEffects.v` proves an execution invariant addressing this example:
every numeric task in MEM has the result obtained by evaluating its instruction
on its saved operands. The proof covers the integrated slot updates, fresh
issue, simultaneous publication and control flushing. In fact, every successful
round establishes this property, without assuming it on its input. Initial
empty slots satisfy it, and it holds throughout successful execution prefixes.
The counterexample provably violates this invariant.

This is a proved machine invariant, not an added certificate field, producer
provenance requirement or admission restriction. It is one ingredient of the
planned independently justified well-formed machine universe. **It does not yet
establish operand provenance:** a correct computation from stale saved operands
can still disagree with architectural retirement. Saved-operand coherence,
branch-decision coherence, ordering and local progress remain to be composed.
The existing fixed-point checker and its interpretation are unchanged in this
iteration; no stronger progress or WCET claim is made.

### Operand protection during simultaneous decode and retirement

`CfgOperandProtection.v` adapts the existing numeric operand-provenance argument
to the unified CFG round, using the shared `comparison_round_keys` inventory.
A successful dependency check protects each of its general-register keys from
all retirement writes in that round. The proof covers arithmetic, comparisons
and branches through their architectural effects, and follows publication and
control flushing via the existing integrated-round register theorem.

The actual arithmetic/comparison decode transition supplies the guard premise:
`cfg_slot_base_decode_source` extracts it from a DI-to-EX slot update, rather
than accepting a producer-supplied assertion. `cfg_base_decode_operands_current`
then shows the saved required registers agree with the post-round register
file, even when another instruction retires simultaneously. Entire snapshots
need not be equal; unrelated registers may change. The PC operand retains its
separate immutable-occurrence rule; this theorem concerns keys below R15.

Tests exercise independent arithmetic decode alongside retirement, a dependent
decode that waits, comparison capture alongside an unrelated write, and alias
handling in the reservation check. No draining, extra serialization, admission
restriction or scheduling change was introduced.

**Remaining:** this establishes correct capture across the decode round. The
existing numeric-only lifetime theorem cannot directly be applied to the unified
CFG machine. Resource separation between already decoded live tasks must be
established for these rounds and composed with the frame argument to preserve
operands through EX/MEM. Saved branch decisions and full progress remain open.
The frame theorem assumes successful retirement; it does not by itself prove
that the defensive retirement checks succeed. No stronger WCET result is exposed.

### Resource separation and base operand lifetime

`CfgResourceSeparation.v` completes the base-instruction operand lifetime
composition for successful integrated CFG execution. It follows EX/MEM tasks
back through actual input slots, simultaneous publication and control flushing.
Fresh fetches cannot create EX/MEM tasks; surviving MEM tasks retain their EX
operands; newly decoded base EX tasks carry the actual successful resource guard.

Every successful round establishes disjoint resource sets between a base EX
task and a MEM task with known resources. Here base means arithmetic or
comparison through the shared `comparison_round_keys` inventory. The theorem
is not asserted for branch EX tasks: branch decode uses a different older-flag-
writer gate, whose decision-stability obligation remains separate.

The resource separation theorem and the preceding capture theorem now compose:

- Initial empty slots satisfy base operand consistency and resource separation.
- Successful rounds preserve required saved general-register values through
  DI-to-EX capture and EX-to-MEM execution, including simultaneous retirement.
- GP architectural coherence is preserved alongside these properties.
- `cfg_prefix_base_operand_invariant` establishes the combined invariant for
  every successful execution prefix from any independently initialized file.
- `cfg_comparison_progress_from_operands` derives the previously explicit
  comparison operand-agreement premise. Supported source, correct PC and oldest
  retirement remain explicit premises; this is not whole-round progress.

The stale-operand witness from the progress audit is proved to violate the new
invariant, even though its numeric buffer is internally correct. Tests preserve
execution overlap for disjoint arithmetic tasks, stall a shared-source decode,
and account for shared flag reservations between comparisons. There are no
loop-specific rules, supplied schedules, draining or new admission restrictions.

**Remaining:** branch-decision/flag lifetime, the ordering and control invariants
needed for progress, composition into the independently justified machine
universe, and the final count/timing/LP connection. This milestone establishes
base operand lifetime along successful prefixes; it does not assert that every
next step succeeds or that accepted CFG evidence already certifies WCET.

### Branch decision lifetime in the integrated rounds

`CfgOccurrenceOrigin.v` derives live occurrence origins from executable slot
updates, fresh issue, publication and flushing. An occurrence either survives
from an input task or comes from the single fresh fetch. Freshness therefore
preserves identity coherence: the same occurrence number cannot denote different
instruction addresses. This is not a monotone program-address premise and does
not prevent repeated fetches of a loop instruction. Identity coherence alone
is weaker than unique task occupancy; that distinction remains explicit.

The same origin argument preserves an existing branch's older-writer gate.
Surviving older occurrences already passed the gate, while the fresh fetch is
newer than the existing branch. `CfgBranchDecision.v` connects this fact to the
actual retirement selection: an older retiring instruction cannot write flags;
a retiring occurrence of the same identity denotes the branch itself and also
does not write flags. Hence a branch whose gate passed observes unchanged flags
across the successful round, including simultaneous decode/retirement.

The composed invariant states that every EX/MEM branch holds the target computed
from the current architectural flags and retains its older-writer clearance.
Initialization and successful-round preservation establish this invariant along
arbitrary successful CFG prefixes. No compatible retirement schedule is supplied.
EX-to-MEM preserves the saved decision; flushing preserves the invariant for
survivors and does not erase published cache or elapsed effects.

`cfg_branch_retirement_progress` now derives successful branch retirement from
this invariant plus MEM phase, oldest-occurrence selection and architectural-PC
agreement. It does not assume successful retirement. Those ordering/PC premises
still require the complete machine invariant before whole-round progress can be
claimed.

Regression witnesses cover branch decode alongside older arithmetic retirement,
EX/MEM target preservation and publication, waiting for an older comparison,
using its subsequently published flags, countdown prefixes and exclusion of a
stale buffered target. The existing execution rules and annotation admission
are unchanged. Remaining work is the full scheduling/ordering and progress
argument, composition with normalization and the checked invariant universe,
and the count/timing/LP acceptance theorem.

### In-order phase preservation and oldest retirement

`CfgPipelineOrder.v` adapts the existing ordinary numeric pipeline ordering
proof to the integrated arithmetic/comparison/branch transitions. Each survivor
retains its occurrence and follows the existing phase progression. A DI-to-EX
transition carries the actual oldest-decode selection. The proof follows the
three physical slots through publication and control flushing; fresh fetches
enter no later than DI and carry the next fresh occurrence identity.

Initialization and successful-round preservation establish:

- Older occurrences are at least as advanced in phase as younger occurrences.
- All live EX tasks have the same occurrence identity; likewise for MEM tasks.
- Freshness is preserved alongside these properties.

These properties imply that every live MEM task satisfies the existing
`comparison_retirement_oldest` check. Thus
`cfg_ordered_branch_retirement_progress` removes the independently assumed
oldest-retirement premise from the previous branch-progress result. This is an
ordering of instruction occurrences, not addresses: backward edges and repeated
instruction addresses are explicitly permitted and tested.

**Precise limits:** per-phase serial uniqueness alone does not establish unique
physical occupancy or commitment. The architectural PC must still be connected
to the oldest task's saved instruction address through source-cursor/control
preservation. No such equality is inferred from phase order. Whole-round
progress, normalization/universe composition and timing/count/LP acceptance
remain open. No scheduling, draining or admission policy changed.

### Architectural cursor relation and local update laws

`CfgCursorPath.v` defines the proof relation needed to connect architectural PC
to the ordered live instructions. An empty queue requires architectural PC to
equal the fetch cursor. A nonempty queue starts at architectural PC, with
sequential address+4 links until the first branch. A pending branch ends this
sequential obligation: younger fetched instructions and the fetch cursor need
not describe the eventual branch path.

The queue is proof data over instruction occurrences, not a new abstract domain,
a loop counter, a certificate field or a producer-supplied schedule. In
particular, the relation does not require fetch PC to equal retired PC. Tests
explicitly allow a branch at address 4 with fetch already at 12.

Preservation is proved for hold, append-fetch, sequential retirement, simultaneous
retirement/fetch, selected-branch flushing and branch redirection updates. The
actual functions supply several of these effects:

- `cfg_issue_cursor_effect` derives fresh occurrence address and address+4 fetch
  advancement, or unchanged cursor when no instruction is issued.
- `cfg_retirement_sequential_cursor` proves nonbranch successful retirement
  advances architectural PC by four for the unified supported semantics; the
  unsupported base-branch constructors cannot masquerade as numeric retirement.
- `cfg_control_wait_cursor` proves flushing retains the branch alone without
  equating fetch and architectural PCs.
- `cfg_control_redirect_cursor` proves retirement/flushing leaves an empty live
  queue and sets fetch to the architectural target.

**Still missing:** the complete physical-slot adapter must prove that executing
`cfg_prepare` induces these ordered queue updates. It must account exactly for
survivors, fresh issue, removal of the oldest instruction and flushing. The
cursor update relation is not assumed to be equivalent to the machine. Therefore
architectural-PC preservation for initialized CFG prefixes, and whole-round
progress, are not yet claimed. Scheduling and admission are unchanged.

### Exact live-instruction accounting through the complete update

`CfgLiveAccounting.cfg_prepare_live_exact` derives the complete output vector of
live occurrence identities from the actual input slots, reuse choice, selected
retirement and control selection. The only possible fresh identity is the input
next-issue number with the input fetch address. Advancement and stalls retain the
same immutable occurrence; retirement removes it; publication replaces only the
chosen reusable slot; control flushing retains exactly the selected slot.
`cfg_prepare_retains_live` proves that an input instruction not retired or flushed
remains in its physical slot. This closes the earlier one-sided origin argument's
potential gap: origins alone did not prove that required survivors were retained.

These theorems are derived from executable `cfg_prepare`, without changing the
machine, adding queue state, consulting traversal evidence or assuming an input
schedule. They cover arbitrary successful updates. They do not yet prove that
updates always succeed or that control selection cannot discard older work.
Connecting this exact accounting to occurrence order, unique occupancy and the
`CfgCursorPath` relation remains necessary for initialized architectural-PC
preservation and progress. No new consumer profile is exposed.

Kernel regressions cover simultaneous retirement and branch survival, a stalled
branch, selected-branch advancement, branch retirement, a new occurrence at a
repeated address, and flushing with the selected instruction in the middle slot.

### Unique physical ownership and strict ordering

`CfgLiveUniqueness.cfg_prepare_preserves_live_uniqueness` proves that distinct
live slots cannot own the same occurrence number after a successful update if
input ownership is unique and all input numbers are below the fresh issue number.
It uses exact slot accounting: an old occurrence stays at its original index,
and a fresh occurrence can occupy only the single reuse index. Initialization
and successful-prefix preservation are proved. These are local representation
invariants valid for arbitrary satisfying states, not producer-origin conditions.

This strengthens the earlier per-phase serial condition, which alone allowed
two physical slots to contain an identical task. Combined with that condition,
`cfg_phase_unique_slot` establishes unique EX/MEM occupancy. A regression retains
the duplicate-task counterexample to show why both properties are needed.

`cfg_retirement_removes_strict_oldest` proves every other live slot is strictly
younger than a successful retirement. `cfg_control_flush_only_younger` establishes
the same for a successfully selected branch: the input slots discarded by its
flush contain only younger occurrences. `cfg_selected_retirement_same_slot`
proves that selection and retirement, when both present in a successful update,
refer to the same physical slot. Repeated and backward instruction addresses are
allowed; ordering uses occurrence numbers, not source addresses.

These results close uniqueness and strict-oldest parts of the cursor adapter.
They do not yet establish complete ordered-queue/architectural-PC preservation,
that selected-control checks always succeed, or local-transfer progress. All
scheduling, executable admission and exposed consumer profiles remain unchanged.

### Physical cursor relation and complete selected-control cases

`CfgMachineCursor.cfg_machine_cursor` connects the architectural PC and fetch PC
to a strictly issue-ordered permutation of the actual pending occurrences. The
list exists only in `Prop`: no producer-supplied schedule or executable state field
is introduced. Initialization establishes the relation at any declared entry.
`cfg_cursor_mem_address` derives the MEM instruction's saved address agreement
with architectural PC from this relation and the proved pipeline-order invariant.

`cfg_prepare_selected_control_cursor` proves the relation after the complete
successful executable update whenever a control instruction is selected. In the
waiting case the exact physical output is the selected occurrence alone; source
selection establishes its address and branch classification. In the retirement
case unique ownership makes the selected and retiring slots coincide; exact
accounting establishes an empty output, and actual publication establishes fetch
PC equal to the published architectural target. Neither case assumes drained
input, an input cursor relation, or instruction-constant charges.

Regression witnesses use a selected branch in slot 1 with younger live numeric
work in slot 0, distinct architectural/fetch PCs, and a backward target. Both
pending and retiring updates succeed. Empty-pipeline PC mismatch is excluded.

Still open: preservation when no branch is selected, including simultaneous
ordinary retirement and fresh issue, followed by initialized-prefix cursor
preservation and progress. The selected-control theorems are not a proof of total
progress or general CFG timing certification. No machine behavior was changed.

### Complete successful-update cursor preservation

`CfgSequentialCursor` completes the previously missing unselected-control case.
The physical occurrence balance is proved as a permutation:
input live occurrences plus fresh fetch equal retired occurrence plus output live
occurrences. It handles every reuse/retirement slot, including simultaneous
retirement and fetch. The actual issue result supplies both the fresh identity
and fetch-PC change. Retirement removes the head of the issue-ordered queue;
absence of selected control proves that this instruction is nonbranch, allowing
the existing sequential-PC theorem to apply. Freshness proves a new occurrence
can be appended to the ordered queue.

`cfg_prepare_preserves_machine_cursor` combines ordinary and selected-control
updates. Its premises are freshness, unique physical ownership, the physical
cursor relation and successful `cfg_prepare`. It covers arbitrary satisfying
input states; producer origin and traversal bounds are not premises.
`cfg_cursor_invariant_prefix` lifts this preservation by induction, with
`cfg_cursor_invariant_initial` establishing the relation at the declared entry.
The ordered list remains a proof-only permutation of actual slot occurrences.

`cfg_initialized_mem_pc` derives architectural-PC agreement for every MEM task
in an initialized successful prefix. `cfg_initialized_branch_retirement_progress`
combines this with ordering and saved-branch-decision preservation to prove that
branch retirement succeeds, without externally supplied PC-agreement or oldest
premises. This is a progress result for branch retirement, not yet for the entire
pipeline update. Successful-prefix preservation alone does not prove that all
admitted executions can continue.

Tests cover simultaneous ordinary retirement/fetch, retirement without fresh
fetch, initial fetch, and quantified countdown-prefix cursor/branch-readiness
results. Existing backward-branch, live-younger-work and cache regressions remain.
Scheduling and executable admission are unchanged. Complete-update progress,
normalized annotation instantiation and timing/count/LP consumer composition
remain open; no new certified CFG profile is exposed.

### Source metadata and retirement/stage progress

`CfgTaskAdmission` proves preservation of supported source identity and the saved
fetch PC operand through actual issue, slot updates, publication and flushing.
Initialization and successful-prefix induction establish these properties without
producer assumptions. The new predicate is a proof invariant; it does not add a
runtime admission check or narrow the supported instruction inventory.

`CfgStageProgress.cfg_nonretiring_slot_progress` proves successor existence for
supported live tasks before MEM, including branch decoding, numeric execution,
comparison stages and dependency stalls. This establishes that those stage
operations return a result; it does not prove that a stalled task eventually
advances. `CfgRetirementProgress.cfg_comparison_retirement_ready` composes source
support, operand preservation, phase ordering and the physical cursor invariant
to establish comparison retirement, including regular-register, saved-operand,
oldest and architectural-PC obligations. Its initialized-prefix corollary no
longer assumes these individual readiness conditions externally.

**Repaired end-of-image progress defect:** a valid ADD at address 4294967288
previously issued successfully, but the following update returned
`RoundUnsupportedAddress` before checking that no source instruction existed at
4294967292. Both `comparison_round_issue` and `acfg_issue` now check the source
lookup first. Absence yields the existing idle issue, with unchanged cache,
fetch cursor and no fresh occurrence or request. PC-operand validation remains
mandatory when an instruction is present. This is a transition repair, not a
new exit rule: missing source at a fetch cursor does not itself establish
architectural termination or discard pending work.

`CfgStageProgress.cfg_absent_source_issue` proves the no-fetch rule for any
cursor. `cfg_supported_source_issue_progress` proves issue existence from the
actual instruction-support and PC-operand premises. The collecting containment,
occurrence-renaming, source, cursor, ownership and operand-preservation proofs
remain valid with the revised ordering. `CfgProgressIntegrationTests` checks the
original boundary instruction through retirement and a drained exit, and checks
that present instructions at unsupported addresses still return `Unknown` in
both concrete and collecting issue operations. The regression fuel bounds only
the test, not an analyzer iteration or a traversal certificate.

At the fetch-repair milestone, numeric retirement readiness and complete-update
progress remained open. Numeric readiness is discharged in the following
section. Complete-update progress, normalized annotation instantiation and
timing/count/LP composition remain open; the general CFG consumer is not promoted.

### Numeric retirement derived from preserved invariants

`CfgStageProgress.cfg_numeric_immediate_semantics` connects the pipeline's
wrapped immediate to the source ADD/SUB definition. The proof uses modular
periodicity for arbitrary integer immediates and operands; it imposes no
nonwrapping assumption. `CfgRetirementProgress.cfg_numeric_buffer_matches_architecture`
combines saved-buffer correctness, operand lifetime, GP coherence and source
identity. It applies to arbitrary states satisfying these invariants, not just
producer-originated or reachable states.

`cfg_numeric_retirement_ready` combines this result with phase ordering and the
physical cursor invariant. It proves that the actual `cfg_retirement` operation
returns a result, deriving the runtime register and retired-PC checks rather
than assuming they pass. The saved fetch PC remains distinct from wrapped R15.
`cfg_initialized_numeric_retirement_progress` obtains the premises by induction
on successful initialized execution prefixes. Together with the existing
comparison and branch results, numeric MEM readiness is now discharged for the
supported profile. These proofs change no transition or instruction admission.

Regressions include a quantified countdown-prefix readiness result and complete
execution of aliased ADD/SUB with large positive/negative immediates and signed
word overflow. Existing incorrect-buffer witnesses remain rejected.

**Remaining:** compose stage and retirement readiness into complete-update
progress, prove eventual advancement/local-transfer termination, instantiate the
normalized annotation universe, then complete timing/count/LP composition.
Readiness at MEM alone does not establish these results, CFG termination or a
certified WCET verdict. Fixed-point invariants and traversal bounds remain
separate.

### Conditional complete-update progress and the remaining fetch invariant

`CfgRetirementProgress.cfg_supported_retirement_ready` unifies comparison,
numeric and branch readiness from the preserved invariants, deriving the
instruction classification from the source. `cfg_mem_selector_covers` combines
unique physical ownership with per-phase uniqueness to show that every MEM task
is selected for retirement. `cfg_slot_progress_with_retirement` and
`cfg_assemble_progress` then establish simultaneous-update existence, including
unselected genuine stalls.

`cfg_prepare_progress` composes these results for the actual `cfg_prepare`
operation. Its premises include **explicit outstanding interface invariants**:
`cfg_fetch_admitted` (every present instruction at the fetch cursor is supported
and has a valid PC operand) and `cfg_control_selection_safe` (the selected
control occurrence is oldest). It does not assume a successful update, and it
does not yet derive both interface premises for every initialized prefix.
The theorem proves update existence, not eventual advancement or termination.

A new regression shows that the existing physical cursor relation alone permits
two DI branch occurrences at the same address, with the younger one in the first
physical slot. The selector then chooses the younger occurrence and returns the
existing `RoundInvalidTask` diagnostic. This is an invariant-sufficiency witness,
not evidence that initialized executions reach this configuration. No new runtime
rejection or admission restriction has been introduced.

`cfg_distinct_addresses_make_selection_safe` proves selection safety from the
cursor relation and distinct pending source addresses. The pending-address
predicate is proof-only. Its preservation still needs to be derived from
sequential fetching and control flushing before it can discharge the whole-prefix
progress premise or justify annotation admission. Repeated addresses across
loop iterations remain supported; the predicate concerns simultaneous live work.

Next: establish this fetch/address invariant, close initialized complete-update
progress, and prove eventual advancement using the local-service progress
contract. Normalized annotation instantiation and timing/count/LP composition
remain separate obligations. No general CFG certified verdict is exposed.

### Initialized update existence: fetch/address premises discharged

`CfgFetchAddresses` derives address ownership from the executable updates.
`cfg_address_invariant` states that pending occurrences have distinct source
addresses and each lies below the current fetch cursor. Ordinary updates use the
existing exact live-accounting permutation: survivors remain covered, and a new
fetch has the old cursor address while the cursor advances by four. Waiting
control retains a singleton with the same cursor; control retirement leaves no
pending occurrence. No ordering by physical slot, draining requirement, producer
origin or traversal count enters the proof.

`cfg_prepare_preserves_addresses` applies to every state satisfying the stated
address and physical-ownership invariants. Initialization and finite-prefix
induction establish the invariants, and `cfg_initialized_selection_safe` derives
safe control selection. The duplicate-address configuration from the previous
milestone is now proved unreachable from initialization. Repeated instruction
addresses across different loop iterations remain allowed.

`cfg_initialized_update_progress` proves that every initialized successful finite
prefix has a successful next `cfg_prepare`, assuming an independently supported
source image. The image premise requires each present instruction to be in the
supported subset at a valid fetch address; absent locations require no PC operand.
This premise is independent of the producer and is still to be discharged by the
source-image admission/loader bridge. It preserves the valid top-address example.
No explicit operand, buffer, cursor, oldest or control-selection checks remain
as caller premises of the initialized theorem: their success is derived.

This closes initialized **update existence**, including genuine stall updates;
it does not prove eventual retirement or service completion. Quantified
countdown and top-address tests cover every finite prefix without using loop
bounds or unfolding fuel. Next are eventual advancement/local-transfer
termination, normalization/admission of the invariant machine universe, and the
count/timing/LP consumer composition. No certified general-CFG verdict is exposed.

### Oldest-occurrence advancement to MEM

`CfgOldestProgress` proves that the oldest live occurrence cannot stall in DI.
Physical ownership and serial ordering imply that no other task is in a later
phase. Existing oldest-DI arbitration therefore selects it, the shared register
reservation check is clear, and no older flag writer exists. These claims cover
numeric instructions, comparisons and branches using their existing operations.

`cfg_assemble_kept_slot` relates the computed slot output to the physical output
of simultaneous publication and flushing. `cfg_oldest_nonmem_prepare_advances`
then proves one-phase advancement of the oldest non-MEM occurrence in every
successful prepared update, with unchanged occurrence identity. A selected
control occurrence cannot discard it: uniqueness implies they are the same
oldest occurrence. New fetches have fresh, larger identities, so
`cfg_surviving_oldest_stays_oldest` preserves oldest status.

`cfg_initialized_oldest_eventually_mem` combines update existence, preservation
and phase advancement. For a supported source image and any initialized finite
prefix with a live oldest task, a finite extension reaches MEM with that same
task in its original physical slot. The induction uses the fixed distance to
MEM in the pipeline, not a loop bound, fixed-point budget or timing charge.
The public corollary has no caller-supplied iteration budget. The proof applies
to arbitrary CFGs admitted by the source-image premise, including backward edges.

This is eventual phase progress in the prepared-update semantics. Connecting the
following retirement's event to completed timed updates, under the existing
local-service progress contract, remains required for full local-transfer
termination and execution-to-count accounting. Source-image admission,
normalization/admission, timing/count/LP composition and the final certified CFG
consumer remain open. No executable semantics or admission rule changed.

### Retirement observations and the local timed-update adapter

`CfgRetirementEvents.cfg_mem_update_records_retirement` proves that an actual
MEM update records the retiring occurrence, its architectural successor PC and
its cache snapshot. The source `order_step` follows from that same retirement.
Publication and control flushing preserve the observation, including updates
that also publish a fresh cache miss. The selector is derived from MEM occupancy
and physical uniqueness; no supplied event list is treated as authoritative.

`cfg_initialized_oldest_eventually_observed` composes eventual MEM, initialized
update existence and this observation theorem. Every initialized oldest live
occurrence has a finite prepared extension ending in its actual retirement
event. This result is independent of traversal capacities and LP evidence.

`CfgLocalTiming.cfg_completed_update` attaches the existing local timing relation
to exactly `cfg_prepare`, keeping its events and successor. It introduces no
alternative scheduling or cache transition. `cfg_pending_update_completion`
reuses `local_pending_service_completed_round`: when a miss's emitted request
is pending in the independent service model, that contract supplies a bounded
departure and hence a completed update. Hits/no-access updates use the existing
unit round advance. This is the local-memory profile, not an LR recurrence.

`cfg_completed_mem_observed` preserves the retirement/source-step connection
in completed timed updates. Finite completed traces erase to the same successful
CFG execution relation, and `cfg_completed_trace_charge` telescopes the existing
round-label charges. The charges depend on access observations, not opcodes.

**Remaining service link:** instantiate pending membership for the emitted request
at the external clock and realize the entire prepared retirement prefix with
those service completions. The single-update completion theorem makes this
premise explicit; it does not infer it from finite prepared execution or from
bounds on already observed departures. The model's local-service assumptions
remain unchanged. Full local-transfer termination, source/annotation admission,
normalization and timing/count/LP certificate composition remain open.

### Operational pending requests and finite timed realization

`CfgServiceRealization.cfg_emitted_pending` defines pending membership from a
completed operational prefix followed by a real `cfg_prepare` request emission.
The request identity is proved equal to the core's next request identity.
Arrival is the external local-profile clock, not the unused arrival field
inherited in the legacy request representation. The definition requires neither
a future departure nor an optimizer/certificate witness. It ranges over
completed prefixes admitted by the existing local timing relation.

The existing `local_pending_service` contract is instantiated with that
operational pending predicate. `cfg_reachable_update_completes` derives its
pending premise from the emitted request. `cfg_prepared_path_realize` proves
that every finite prepared extension of a completed prefix has a completed timed
realization under this contract. The service predicate still explicitly supplies
existence and boundedness of departures; this work does not verify a controller
or derive a service guarantee from a response-time bound alone.

`cfg_initialized_oldest_timed_retirement` composes oldest phase progress,
retirement observations, finite-path realization and charge telescoping. From a
completed initialized prefix with an oldest live task, it constructs a finite
timed extension recording that exact occurrence's retirement and bounds its
elapsed time by the accumulated operational round-label charges. No traversal
bound, fixed-point limit, opcode constant or LR recurrence is used. Its
hypotheses are the supported source image and the explicit local-service model.

This establishes finite local retirement realization. It does not by itself
prove the universal maximal-execution certificate theorem: universal progress
and execution-to-traversal accounting, terminal/source correspondence,
normalized annotation admission and timing/count/LP composition remain required.
No general CFG consumer is promoted. Regression witnesses cover operational
pending membership at arbitrary external clocks and the countdown timing result.

### Universal retirement observation and source/count projection

`CfgExecutionProgress` proves structural determinism of completed updates from
one concrete configuration, while allowing distinct clocks. It lifts this to
an event-prefix theorem. Together with the existing local-service realization,
every sufficiently long completed trace from an initialized prefix containing
an oldest task observes that task's retirement. This does not identify different
collecting alternatives or assert equal timing. It excludes arbitrarily long
completed traces avoiding that retirement; a full maximal-execution and exit
argument remains separate.

`CfgSourceProjection` projects actual successful retirement selection to source
visits. No-retirement rounds leave the architectural state unchanged; retirement
rounds satisfy `order_step`. The projection tests the retiring slot rather than
architectural inequality: a branch to itself is still a source visit. Fetch and
stall rounds contribute no visit. The proof applies to arbitrary successful
completed traces; it does not require producer-generated pipeline states.

`CfgTraversalAccounting` is the composition adapter. It translates the projected
visits into the existing `counted_path`, then reuses
`order_potential_prefix_bound`. Consequently, independently accepted affine
value/potential evidence bounds selected committed visits of every completed
pipeline trace starting in the represented value state. The pipeline and source
projection modules do not import potential/count checking; the dependency
boundary is enforced separately. No traversal bound influences scheduling or
invariant iteration. Regression evidence includes a self-branch with unchanged
architectural state, repeated PCs, multiple selected sites, and the checked
increasing-loop certificate with bound five.

This supplies the finite-prefix affine traversal-bound adapter, not the final
CFG timing consumer theorem. Relating the projected visits to normalized timing
graph edges/capacities, extending other count-evidence adapters, terminal and
maximal-execution arguments, annotation normalization/admission, and final
charge/LP composition remain open. In particular, discarded work still carries
its timing/cache effects even though it contributes no architectural visit.

### Checked source exits and draining

`CfgExitCorrespondence` reuses immutable `order_check` closure along the source
visits projected from completed pipeline traces. Every resulting architectural
state remains represented by the checked value annotations. If its source
instruction is absent, `order_check_no_false_exit` identifies the declared exit;
no count witness or pipeline convergence argument is needed.

A drained state with the established machine cursor invariant has equal
architectural and fetch cursors. Thus a completed trace ending with no live
work and a missing fetch is at the checked source exit. Conversely, when the
machine cursor and live-source admission invariants hold, absence of the
architectural source implies that no task remains pending: a nonempty ordered
queue would supply a live instruction at exactly that architectural address.
These statements apply to invariant-satisfying states, not only producer outputs.

This does not equate a missing speculative/sequential fetch with termination.
The top-address regression has a missing next fetch while the original task
remains pending. An initially empty pipeline at an actual instruction is also
not a source exit. The countdown regression reaches a genuinely drained exit.
No executable transition or ordinary transfer precondition was changed.

The new result establishes exit correspondence under checked invariants. It
does not yet prove that every maximal execution reaches an exit, nor bound all
rounds using graph charges. Normalized annotation admission, remaining progress
composition, and timing-graph/count/LP consumer instantiation remain open.

### Count/progress bounds on every architectural visit

`CfgProgressAccounting` composes the source visit projection with the existing
`order_total_prefix_length` theorem. Accepted affine count evidence and separate
uncounted-transition progress ranks bound the length of every projected visit
sequence by `Z.to_nat ((cap+1)*upper+cap)`. This includes instructions outside
the selected counting sites. The parameters are evidence for source progress,
not pipeline-round budgets, invariant-iteration limits, or timing constants.

The increasing-loop regression checks count/progress evidence with selected
bound five and progress cap two. Every completed pipeline prefix then has at
most seventeen committed architectural visits; this is conservative and is not
a WCET claim. Zero progress ranks and an understated cap are rejected while the
unchanged independently checked value/count evidence remains reusable.

This excludes arbitrarily large retirement prefixes. It does not alone exclude
an infinite nonterminal round trace with finitely many retirements. The next
composition must use operational local progress, including refilling an empty
pipeline at a real instruction, and stop source execution at the justified
drained exit. Idle updates after source completion are not additional source
execution. No transition behavior or admission rule was modified here.

### Retirement observations share the checked visit bound

`CfgObservationAccounting` proves directly from `cfg_assemble` and publication
that a round without a retirement selection emits no retirement observation,
and a round with a retirement selection emits at most one. Fetch observations
are excluded. The result survives control finishing because that operation
preserves published observations. Lifting this over the actual completed trace
constructs its source visits and bounds observed retirements by those visits.
No equality between architectural before/after states is used.

`CfgProgressAccounting.cfg_checked_progress_bounds_retirement_observations`
then applies the independently checked total-visit bound to actual retirement
events. This is the connection needed between the event-based local-progress
proof and the source count/progress argument. Regressions cover fetch-only,
self-branch, and simultaneous fetch/retirement rounds, and the increasing-loop
bound on all retirement observations. The bridge is an inequality, not a claim
that arbitrary malformed observation lists are valid executions.

This still leaves the infinite-nonterminal-execution composition and the
empty-pipeline refill case. No fixed pipeline-round bound, instruction timing
constant, or consumer WCET result follows from this accounting lemma alone.

### Empty-pipeline progress and infinite nonterminal executions

`CfgEmptyProgress` derives refill from the executable `cfg_prepare`: when all
slots are reusable, a present supported fetch in a successful update produces
live work. The proof includes all Ready/OldDone slot combinations and existing
reuse priority. It adds no rule, serialization or source-origin constraint.
The physical cursor invariant supplies a real oldest occurrence whenever live
work is present. Existing oldest-retirement progress and bounded local service
then establish a finite timed retirement extension from every initialized
prefix whose architectural PC has a source instruction, including an empty
pipeline. Structural event-prefix correspondence makes this observation occur
in every sufficiently long completed trace from that same configuration.

`CfgInfiniteExecution.cfg_no_infinite_nonterminal_run` composes that operational
result with independently checked count/progress evidence. For a purported
infinite stream of completed updates that stays at present source instructions,
it constructs prefixes with arbitrarily many retirement observations. This
contradicts the checked total-visit bound. The proof is constructive and assumes
no fixed bound on pipeline rounds. Its finite segment functions describe proof
prefixes; they are not a checker unfolding algorithm or a new producer limit.

The source/model initialization, supported source image, local pending-service
contract, initial value containment and accepted source count/progress evidence
remain explicit hypotheses. The theorem excludes infinite *nonterminal*
completed-round execution. The primitive round function can still perform idle
updates after source completion; those are not continuing source execution.
The prior exit/cursor/source-admission results identify the drained declared
exit. The complete maximal-execution consumer theorem, including its chosen
terminal observation and admission/normalization interface, is still pending.
There is no new WCET/profile acceptance claim.

### Maximal source executions and accumulated timing charges

`CfgMaximalExecution` defines the source-execution boundary over the unchanged
completed-round relation. `cfg_running_update` requires a present instruction
at the architectural cursor and the actual completed update. It excludes only
primitive idle rounds after source completion, not pipeline stalls or missing
speculative/sequential fetches while an architectural instruction is pending.
Under preserved cursor/live-source invariants, absence of the architectural
source already implies a drained pipeline; thus this boundary discards no
pending admitted instruction.

`cfg_initialized_nonterminal_successor` derives a completed next round from
supported initialized execution and the explicit local pending-service contract.
Consequently, `cfg_initialized_finite_maximal_is_exit` proves that every finite
maximal completed trace ends with absent source, architectural and fetch PCs at
the declared checked exit, and no pending work. Nonleast checked value evidence
is permitted. `cfg_no_infinite_running_execution` excludes infinite source
executions using the separate count/progress evidence. No source count evidence
is needed for finite-exit correspondence itself.

`cfg_initialized_finite_maximal_charge` additionally bounds the elapsed time of
that completed maximal trace by the sum of its actual operational round-label
charges. This is the already justified local timing contract and telescoping,
not an opcode-cost replacement. It has not yet been replaced by a certificate's
LP optimum: normalized collecting invariant admission, timing graph/capacity
projection and LP/verified-consumer composition remain open. Regression checks
cover a false terminal at a present instruction, a wrong missing location,
the real countdown drained exit, and the maximal-prefix charge theorem.

### Normalized immutable invariants cover running executions

The existing local terminal test had a boundary mismatch: an empty pipeline at
the declared exit address was considered terminal even when a source instruction
was present there. `cfg_local_exit_missing` now requires absence of the source
instruction before either abstract or concrete checker semantics omits outgoing
obligations. Thus naming an executable address as the exit cannot hide its
successors. Ordinary pipeline execution and scheduling are unchanged.

`CfgExecutionCoverage` connects the existing normalized concretization and
`cfg_checked_prefixed` theorem to `cfg_running_update` and `cfg_running_trace`.
These execution relations now live alongside the completed-round relation in
`CfgLocalTiming`, independently of count/termination imports. Initial inclusion
and immutable local closure establish coverage of every finite running trace,
including backward edges and nonleast annotations. Each step uses the existing
calculated collecting successor containment and occurrence normalization; no
new value domain, loop unfolding or convergence search is introduced.

Regression evidence rejects a one-annotation false-terminal certificate at an
executable entry address and confirms that its two uncertain-cache successors
remain obligations. The extracted local checker also rejects that evidence,
while countdown, nonleast entry and stationary-loop closure still pass. The
stationary example intentionally witnesses invariant stabilization without
termination. The full CFG consumer still needs independently bound machine/
program initialization, complete annotation admission and timing-graph/count/
LP accounting composition. No timing certification route is promoted here.


### Timing observations survive normalization

`CfgTimingCoverage` connects the normalized collecting transformer to operational
elapsed charges. Occurrence renaming preserves fetch observations and request
presence, hence the local timing label. Every concrete completed update covered
by an incoming annotation has a kernel-derived abstract alternative covering its
successor and carrying the same label; the associated local-memory charge bounds
that update's elapsed time. This quantifies over represented states, without a
producer-origin, traversal-bound or drained-entry premise.

`cfg_local_timing_successors` decorates the existing successor configurations with
labels. Erasing those labels gives exactly `cfg_local_successors`; no future
configuration is selected by cost. Unknown transfer results remain `None`.
An uncertain first fetch retains both hit and miss alternatives. This is
**transformer proved**, not a completed timing graph or WCET consumer. Capacity
projection, graph accounting and exact LP composition remain subsequent work.


### Checked annotation paths retain local timing

`InvariantCoveragePositions` strengthens generic local coverage with the position
of the supplied target reference. `CfgTimingPaths` uses it to construct paths
through checked annotations for every running trace. An edge retains the
kernel-derived successor, its timing label and its paired checked covering
annotation. Even equal successor configurations with different timing labels
cannot exchange their positional references in this construction.

`cfg_checked_initial_timing_charge` starts at the actual checked entry reference,
not an existentially chosen unrelated vertex. It establishes a corresponding
labelled annotation path and an upper bound on elapsed time by that path's local
charges. No loop counts, capacities, producer convergence or optimization occur
in the argument. Counts will bound visits to the derived graph separately.

The extracted development checker now also exports labelled successors; its
regression checks both cache outcomes and retains the countdown, nonleast-entry,
nonterminating-loop and malformed-coverage tests. This route still reports only
local invariant validation. The theorem does not yet connect path visits to
sparse flow dimensions or prove capacity constraints; the full consumer remains
uninstantiated.


### Timing paths project into the existing flow semantics

`LabelledFlow` is a machine-independent adapter checking a supplied flow dimension,
its endpoints and its conservative charge against a kernel-derived labelled local
obligation. `CfgFlowBinding` applies this check positionally to all successors and
coverage references. It checks entry projection and requires terminal annotations
to project to the flow exit. Missing, out-of-range or mismatched dimensions and
understated costs fail. Rational local delays are compared exactly with integer
flow costs; outward rounding must be justified by the check.

`cfg_terminal_execution_flow` composes the existing immutable invariant/path
proofs with this binding: every represented running trace ending at the declared
concrete terminal yields a completed `Flow.flow_prefix` with a charge covering
elapsed execution time. A terminal premise remains explicit here; the separately
proved maximal-execution theorem will discharge it in the final consumer.

This establishes **flow projection**, not capacity feasibility. In particular,
no fixed multiplier of instruction count is assumed. The resulting flow counts
still require bounds justified by independent count/progress evidence before the
LP theorem applies. No optimized bound is reported by this development route.
The adapter currently reuses reference `flow_edge_at` list indexing; an array
refinement and its cost accounting remain necessary for the final linear-work
claim. Tests cover fractional delays, swapped/omitted/out-of-range dimensions,
wrong endpoints, terminal projection and initial projection.


### Quantitative retirement progress supplies a round capacity

`CfgRetirementDistance` proves a bound for actual initialized execution prefixes:
with a live oldest task, retirement-free completed rounds cannot exceed its
remaining phase distance to MEM. At MEM, the next successful completed update
records retirement. Empty nonterminal pipelines may first issue, giving at most
four consecutive completed rounds without retirement overall. This uses the
existing simultaneous update rules and in-order ownership invariants, including
branches; there is no new scheduling or loop-specific pipeline rule.

`CfgRoundCounting` splits an actual running trace into five-round blocks. Each
full block contains a retirement, hence `rounds <= 5 * retirements + 4` for every
finite prefix. These are completed rounds, not cycles; each round still carries
its own operational cache-dependent charge. No pending-service or progress
assumption is needed to bound already completed traces. Request completion and
absence of nonterminal deadlocks remain separate established obligations.

`CfgRoundCapacity` composes this theorem with the independent source count and
progress checker. If its total retirement bound is `N = (cap+1)*upper+cap`, then
`5 * Z.to_nat N + 4` bounds completed rounds. The example whose conservative
retirement bound is 17 therefore obtains capacity 89. This is a proved coarse
prefix capacity, not a claimed WCET or an exact round count. The capacity is not
used in value or pipeline fixed-point calculation. The flow-vector bound and
final LP/consumer composition remain pending.

A concrete cold-entry regression confirms four initial nonretiring rounds and
retirement on the fifth; quantified theorems cover arbitrary actual traces,
including backward CFG edges. Dependency auditing keeps local scheduling distance
independent of count evidence and optimization, and capacity composition
independent of optimization and integrality.


### Independent capacities compose with the exact LP theorem

`CfgFlowCapacity.cfg_bounded_timing_path_flow` strengthens flow projection with
accounting: each projected flow-edge visit count increases by at most one per
completed round. Combined with the independently proved total-round bound, the
executable `cfg_flow_capacities_ok` verifies a sufficient capacity for every flow
dimension. This initial scheme uses the same coarse total-round bound for every
edge; it does not infer tighter per-edge bounds or alter the invariant fixed point.

`cfg_checked_terminal_flow_bound` composes accepted invariants, graph binding,
source count/progress evidence, capacities and exact LP validation. For actual
initialized running traces satisfying initial containment and ending at the
concrete terminal, elapsed time is at most the checked LP claim. The proof reuses
`Flow.checked_flow_bounds_completed_path`; no integrality/TU premise or optimizer
correctness premise enters it. A fractional primal/dual regression remains valid
with the larger checked capacities.

This is a **terminal-trace upper-bound theorem**, not the final arbitrary-byte
consumer acceptance theorem. The terminal premise must still be connected to
maximal executions in this composition, initialization/model admission must be
checked at the executable boundary, and list-based graph access must be refined
before claiming the final sparse linear operation bound. The development runtime
only demonstrates the component checks and does not report a certified WCET.


### Maximal executions compose with the checked bound

`CfgBoundComposition` defines the conjunction of independent invariant, graph,
count/progress, capacity and exact LP checks. Its finite-maximal theorem derives
source completion and the drained exit from existing progress results, then
applies the terminal-trace bound. Its infinite-execution theorem excludes an
infinite stream of running updates. The same independent model is used for
initialization and execution; the local pending-service contract remains an
explicit model assumption.

**Semantic composition proved under explicit entry/support/service premises.**
The supported-source predicate and initial value/pipeline containment still need
executable admission and program/model binding. No arbitrary-byte verified
consumer result is authorized by this module alone. A positive combined
certificate for a nonempty program is also still required before exposing the
route. Regression checks currently preserve rejection of missing invariant
components, negative LP claims and the zero-step graph whose entry equals exit:
the existing flow checker requires distinct endpoints, and this rule was not
changed to make the smoke fixture pass.

The component predicate remains separate from producer worklist convergence,
count inference and optimization. TU is absent from the upper-bound dependency
chain. The versioned consumer, array refinements and final operation accounting
remain implementation obligations.


### Positive combined evidence for a source loop

`CfgPositiveBoundFixture` uses the existing increasing loop (ADD, comparison,
backward conditional branch) and its separately checked affine count/progress
evidence. All ordinary registers initially contain zero and the pipeline/cache
starts from the existing cold initialization. Initial value and normalized
pipeline containment are proved, and `cfg_up_checked_maximal_bound` specializes
the maximal-execution bound with those premises discharged for this fixture.
The local pending-service contract remains an explicit model assumption.

The test-only OCaml proposal generator builds normalized pipeline annotations by
worklist stabilization without consulting the count bound. It then proposes flow
edges and exact primal/dual evidence. Its DAG longest-path calculation applies to
this fixture's annotation graph, not to the source CFG (which contains a backward
edge); it is untrusted and absent from consumer extraction. No new analyzer
restriction is introduced. The extracted combined predicate accepts 205
annotations, 208 timing edges and LP claim 54 for delay 3/2 with integer outward
charges. Mutations understating the LP claim or capacities and omitting graph or
invariant obligations are rejected.

This is a positive integration regression through the complete component
predicate, not yet a general arbitrary-byte verified consumer. Independent
program/model/initial-region admission, versioned decoding and sparse-data/work
refinement remain. Runtime output identifies this development scope explicitly.


### Independent typed inputs determine initialization and support

`CfgInputAdmission` derives the initial pipeline annotation from independent
finite register intervals, entry address and flag region. It always constructs
the declared empty pipeline/cold cache; certificate evidence cannot substitute a
narrower starting machine state. General containment covers every concrete
register file and flag valuation represented by those inputs. Register intervals
may be top (unknown). The zero flag is explicitly supplied; signed/unsigned
comparison flags may be known or unknown in this existing value representation.

The source-count initial annotation is separately checked to include the same
input value region. A finite-code support check validates every listed
instruction and fetch address, and its soundness theorem derives the source-image
support premise. The independent model and code determine the local problem;
cache addresses are taken from the program image. Typed code retains the existing
first-match image semantics; later source integration reuses verified layout.

`CfgInputBound` combines those checks with component validation. Its finite
maximal bound and no-infinite-run theorems no longer require a separately supplied
initial pipeline-containment or supported-source proof: both follow from typed
inputs and successful checks. Membership in the independently specified initial
region and the local service contract define admitted concrete executions.

The increasing-loop runtime regression now uses this generic typed-input route,
retaining 205 annotations, 208 timing edges and claim 54. Changed code or changed
initial register intervals are rejected. Tests admit top register intervals and
reject count evidence that unjustifiably narrows top to zero, unsupported PC
destinations and unsupported fetch addresses. This remains a typed development
route: byte decoding, versioned results, sparse-data refinements and full migration
validation are outstanding. No default consumer profile has changed.

The admission dependency audit initially detected that importing the source loader
also imported the generic wire/count decoder. The unchanged finite lookup
`order_code_image` now lives in `AssemblyOrderImage`, re-exported by
`AssemblyOrderSource`. Initial-state admission uses only the image module; the
source frontend and its correspondence proofs reuse that same definition. The
count-independence boundary remains enforced rather than relaxed.


### Finite certificate boundary removes supplied lookup functions

`CfgFiniteCertificate` represents independent inputs and evidence using finite
records/lists. Value annotations contain explicit register intervals and flags;
pipeline annotations retain their existing finite representation. Invariant
coverage, flow dimensions and vertex projections are supplied as data, and the
kernel constructs every lookup internally. Shape checking rejects missing rows,
invalid register representations, out-of-range entry references and negative
local delay before component validation.

`cfg_check_finite` returns an optional exact rational bound. Its refinement and
maximal-execution/no-infinite-execution theorems reuse typed input checking. This
is not yet the final `Accepted`/`InvalidEvidence`/`Unknown` byte API: precise
classification and transport are subsequent work. Reference list indexing and
repeated source-row coverage scans remain visible costs until array/indexed
refinement; no final linear-work claim is made here.

The positive loop test now constructs a callback-free finite certificate and
obtains the same accepted bound 54. Missing projection entries, malformed initial
register data and negative local delay are rejected. Proposal construction stays
in test-only OCaml; extraction checks prohibit producer worklist/longest-path
code from appearing in the checking kernel. Source-loader regressions affected
by the shared image-definition move also completed successfully.


### Unconditional control in the same CFG machine

The source spelling `b target` now maps to `OrderBranch Always target`. The
`Always` condition is true for every flag valuation. It reuses branch preparation,
simultaneous rounds, control selection and flushing; it adds no new scheduling
rule, draining requirement or count-dependent execution behavior. Existing
condition constructors retain their order. No consumer wire profile is changed.

The general value, pipeline, invariant, count and bound proofs are recompiled
with this constructor. `CfgUnconditionalTests` checks flag independence, source
layout, forward control skipping an architectural effect, and rejection of a
false finite count for an unconditional self-loop. Unknown flags may produce
duplicate target alternatives through the existing collecting transformer;
these do not introduce fall-through execution. The extracted worklist example
checks a stable invariant for the self-loop independently of traversal evidence.
An inductive invariant for that loop is not a termination certificate.


### Indexed value obligations in the finite consumer

Finite certificates now carry a separate value-entry index and one coverage
reference per calculated value successor. `AssemblyOrderIndexedTotal` reuses
`AssemblyOrderIndexed` and its immutable primitive-array validation before
checking the unchanged affine-potential and progress obligations. Its refinement
theorem derives the old `order_total_check` result without executing that
reference check. `CfgIndexedBound` lifts this refinement to component checking.

`cfg_check_finite` now executes this indexed route. Its existing maximal-execution
and no-infinite-execution theorems continue to hold for arbitrary accepted finite
evidence. The reference typed check remains a proof specification and development
route; separate extraction of `cfg_check_finite` verifies that the old value
coverage search is absent. Primitive-array/Uint63 bindings reuse the established
Rocq runtime bindings and remain documented runtime assumptions.

The generic indexed checker proves one annotation visit and one visit per supplied
coverage slot on acceptance. This is not yet a complexity bound for the complete
consumer: CFG annotation lookups, graph/LP refinements, source-image lookup and
potential/rank table access still require their own accounting. No final linear
claim is inferred merely from replacing value coverage search.

The increasing-loop fixture carries independently checked references and still
claims 54. Missing coverage, an invalid value entry and swapped comparison
references must be rejected. This changes the development finite record; it does
not change a released wire profile or default CLI consumer.


### Array access for CFG annotations and coverage

The finite consumer converts its CFG annotation and coverage tables once using
`invariant_array_of_lists`. Both invariant checking and timing-graph binding use
the resulting immutable array interface. Conversion validates representation
limits and equal table lengths; bounded lookup checks indices before conversion.

`InvariantLookup` proves checker equality from pointwise lookup agreement. It
requires neither equality of functions nor a function-extensionality axiom.
`cfg_finite_arrays_lookup` establishes that agreement with the finite-list
specification, and `CfgIndexedBound` transports it through graph checking. The
maximal-execution and no-infinite-execution acceptance theorems are unchanged.

The isolated finite-kernel extraction excludes the old `cfg_finite_evidence`
list-lookup constructor. This removes repeated list traversal for annotations and
coverage rows, not every list traversal in the consumer. Dimension/projection
lookups, flow-edge lookup, LP checking and source/potential-table operations
still need refinement or explicit cost accounting. Array conversion failure
currently returns no accepted bound; the final byte API must classify resource
limits as `Unknown` rather than false evidence.


### Sparse exact LP validation in CFG composition

CFG component checking now invokes `check_flow_indexed`, reusing the established
`FlowArray` implementation. It converts numerical witness lists to validated
arrays, scans edges while accumulating vertex balances, checks column uniqueness
and range, and validates exact primal feasibility, dual signs/equations and
objective agreement. It invokes no optimizer. Fractional witnesses remain valid.

The execution-to-flow theorem is factored as
`cfg_checked_terminal_flow_bound_using`: its LP checker must supply a proved
upper bound on every capacity-respecting completed flow path. Both the old exact
reference checker and the sparse checker instantiate that interface. The CFG
consumer uses `checked_flow_indexed_bounds_completed_path`; it does not assume
the optimizer is correct, nor require TU for the upper-bound argument.

Isolated finite-kernel extraction excludes the reference `check_flow` and its
per-vertex flow scan. Existing generic sparse-checker visit theorems apply to this
LP component, with numerical bit costs separate. They do not establish the full
consumer complexity: timing-graph edge lookup, dimension/projection lookup,
capacity validation and source/potential-table costs remain to be refined.

The integration fixture continues to obtain exact bound 54. Duplicate LP columns
and missing vertex potentials are rejected alongside the existing understated
bound/capacity regressions. A separate fractional-witness regression validates
the sparse route with the CFG capacity graph.


### Timing-edge arrays and a sequential capacity scan

`LabelledFlowArray` converts the graph edge list once to bounded immutable
array access. `CfgFlowArrayBinding` uses it for every timing obligation and
proves agreement with the reference endpoint/charge checks. The finite consumer
now uses this route. Supplied edge dimensions still have to identify an edge
with the correct source, target and sufficient charge; arrays do not bypass any
semantic obligation. Missing/out-of-range/swapped dimensions and understated
charges are regression cases.

Capacity validation now scans `flow_edges` directly, computing the required
capacity once and checking each edge. `cfg_flow_capacities_visits` proves exactly
`flow_size` visits, including unsuccessful checks. This removes the previous
index-sequence plus repeated `flow_edge_at` list traversal. The capacity theorem
and independent count/progress derivation are unchanged.

The isolated extracted finite kernel excludes reference timing-edge list lookup
checks. Remaining repeated lookups include annotation-to-flow projection,
dimension rows, source images and potential/rank tables. The final complexity
claim and byte/CLI migration remain open; the current changes do not establish
those obligations by themselves.


### Projection and dimension-row arrays

`FiniteTable` reuses the checked primitive-array constructor and proves both
optional lookup and default-value lookup against their list specifications. The
finite consumer converts projection and dimension tables once. Its flow checks
then use array lookup, with pointwise refinement through
`cfg_input_indexed_bound_tables`. A present empty dimension row remains distinct
from an absent row; out-of-range projection lookup retains the reference default
zero, and semantic endpoint checks continue to determine validity.

Isolated extraction excludes `cfg_finite_projection` and `cfg_finite_dimensions`
list lookup. Array conversion validates representation limits before indexing.
The certificate shape check still requires correctly sized tables. Tests cover
first/last/out-of-range entries, empty tables, present empty rows, missing
projection data and false projections.

All certificate-indexed annotation, coverage, edge, projection and dimension
lookups in this route now use verified arrays. Source images, cache/value domain
operations, potential/rank/site tables and full operation accounting still need
their documented treatment. No full linear consumer claim or byte-profile
promotion follows from this refinement alone.


### CFG certificate bytes: format 3, profile 2

`CfgCertificateWire` adds a distinct certificate-body transport using header
`57434343 3 2`. Each variable-length list carries its own checked length. It
encodes finite value/pipeline annotations, coverage references, dimensions and
projections, separate affine count/progress evidence, the flow graph and exact
rational LP witness. Existing register tags, finite-core encoding and rational
parsing are reused. No previous profile is reinterpreted.

The literal parser theorem and token round-trip theorem preserve the complete
finite certificate, including aliases and rational numerators/denominators. The
full-consumption theorem requires a successful byte decode to consume the entire
body. Malformed known encodings are `NumericInputInvalid`; unsupported header
versions/profiles are `NumericInputUnsupported`. Decoding alone accepts no bound.

`cfg_check_certificate_bytes` composes decoding with finite validation against
an independently supplied *typed* input. Its maximal-execution and no-infinite
theorems reuse the finite consumer soundness theorem. This is not yet the final
three-input byte API: independent program/model decoding, identity framing,
resource-budget/result classification, component statistics and CLI migration
remain open. The optional-bound adapter must not be presented as distinguishing
every final `InvalidEvidence`/`Unknown` case.

The extracted integration fixture serializes 35,289 integer tokens and checks
the resulting bytes to obtain bound 54. Trailing tokens, malformed integer text,
invalid booleans/flags, nonpositive rational denominators, impossible list
lengths and incompatible versions/profiles have regression coverage.
`Wire.read_size` scans the remaining token suffix; decoding costs remain explicit
in the separate `decode` term rather than silently claimed linear.


### Independent program and model byte inputs

`CfgInputWire` defines two separately supplied documents: program magic
`57435060`, version 1, and model magic `57435061`, version 1. Program data carries
an explicit exit and a list of address/instruction-token frames; addresses and
list order preserve the typed image's existing first-match semantics. The model
carries local cache capacity, exact local delay and the independent initial
value/flag region. Neither document is taken from the certificate.

The instruction codec covers the existing typed subset, including equality and
ordering branches and `Always`. Its literal and round-trip proofs preserve every
constructor, operand, alias and target. Unknown opcode frames return Unsupported;
malformed known frames return Invalid. Decoding scans all frames so an unknown
opcode cannot hide a malformed known frame. Invalid independent model data also
takes priority over unsupported instructions. Supported-source admission is
computed by the kernel.

Full-consumption proofs reuse the generic verified document parser.
`cfg_check_input_bytes` composes independent decoding and certificate-byte
checking. Its maximal-execution and no-infinite-execution theorems quantify over
the decoded input and retain only the previously declared initial-membership and
local-service assumptions. The runtime fixture serializes all three documents,
accepts bound 54, and rejects changed program data.

This remains a development optional-bound API. Exact identity metadata shared
with the certificate, final InvalidEvidence/Unknown classification, budgets,
component/work statistics, full complexity accounting and CLI migration remain
open. This iteration does not claim that input decoding alone proves validity or
that all public-consumer acceptance gates have passed.


### Exact program/model identity envelope

`CfgBoundWire` wraps the CFG certificate body with literal program and model
token streams. Its header is `57434343 3 2 -2`: the negative envelope marker
cannot be confused with the nonnegative entry index of the unbound development
body. Existing unbound byte adapters remain explicit reference routes; the bound
route requires regeneration with the envelope. No released default is changed.

`cfg_packet_bound_exact` proves that successful binding identifies exactly the
integer token streams decoded from both independently supplied documents. This
uses the existing proved `wire_integer_list_equal`, not hashing. Whitespace and
equivalent decimal spellings do not affect identity; changing a token does.
`cfg_packet_consumes_all` and the round-trip theorem cover the envelope itself.

`cfg_check_bound_bytes` checks independent inputs, the packet, exact identity and
the finite certificate. Its maximal-execution and no-infinite-execution theorems
retain the declared initial-region and local-service premises. Isolated kernel
extraction now includes this bound byte route and still excludes producer search
and the replaced reference list/dense checks. Runtime regression accepts the
bound packet and rejects mismatched program metadata, changed model input and an
unbound certificate body.

Final statuses, checking budgets/component/work reporting, full operation-cost
accounting and CLI migration remain open. The current optional-bound adapter is
not the final result-classification API.


### Diagnostic local results and resource guards

`InvariantResult` distinguishes valid obligations, invalid evidence and an
unsupported transformer. A successful diagnostic check is proved equivalent to
the existing Boolean invariant check. Unsupported means an admitted annotation
whose derived successor computation returns `None`; it is never interpreted as
an empty successor set. Missing references and failed inclusion remain invalid.
The result checker invokes each row transformer at most once on its path.

`CfgBudget` reuses the bounded byte-prefix guards from `CollectingBudget` before
decoding and checks a structural evidence-size limit before semantic checking
and array allocation. The measure includes declared flow vertices, table lengths
and explicit coverage/dimension slots; it bounds the relevant declared
dimensions. It is not elapsed checking work, a wall-clock limit, an arithmetic
bit bound, or a fixed-point iteration budget. Neither limit affects producer
convergence or the semantic traversal bounds.

`cfg_budgeted_refines` proves that the budgeted byte adapter only accepts bounds
already accepted by the bound-certificate route. Runtime tests accept the exact
structural-size limit and reject one less, as well as an exhausted document
limit. Existing acceptance and malformed-evidence regressions remain in place.

The generic diagnostic checker is not yet composed into the final CFG result
API. The budgeted development adapter still returns an optional bound; it must
not be presented as the completed InvalidEvidence/Unknown classification.
Composition must preserve the distinction without rerunning transformer checks.
Final component/work reporting, cost accounting and CLI migration also remain.

### Diagnostic finite and byte consumers

`CfgDiagnostic` composes invariant, independently checked value/count/progress,
operational timing, capacity and exact sparse LP results. `CfgDiagnosticBytes`
adds independent document decoding, exact program/model binding and resource
guards. Its acceptance refines `cfg_check_budgeted_bytes` and hence
`cfg_check_bound_bytes`; the existing maximal-execution bound and exclusion of
infinite executions therefore apply with their unchanged hypotheses.

Malformed evidence is distinct from unsupported admitted transfers and exhausted
resource limits. Diagnostics do not rerun invariant transformers to discover a
failure reason. Each component retains its own obligations; invariant and timing
passes still separately derive successors. The LP allocation preflight and sparse scan now share the same initial buffers
through `check_flow_array_from_initial`. The separate invariant/timing passes
must still be included in future operation accounting.

Extraction tests accept the increasing-loop bound 54 and check encoding,
identity, shape, timing, LP, document-limit and structural-limit classifications.
The isolated checking extraction contains no producer worklist, optimization or
covering-annotation search. This remains an explicit CFG development entry point:
CLI promotion, complete component/work statistics, source/table cost accounting,
and the full migration/regression acceptance gate are still pending. Structural
budgets are not traversal bounds or a bit-complexity theorem.

### Agreed priority: real producer before checker cost accounting (2026-11-13)

Finish the real producer next: connect invariant generation, independently
checked traversal/progress evidence and GLPK to the new CFG certificate format,
then validate freshly generated certificates with the extracted consumer.
The test-only longest-path witness generator is not completion of this task.

Return to complete checker cost accounting afterward; it must not block producer
integration. Retain this as an explicit outstanding obligation: input preparation
and decoding, local successor/inclusion work, potential/progress checks, timing
passes, table lookup costs and sparse LP scans. Annotation-visit instrumentation
alone does not establish the overall linear-work claim. Domain-operation and
arithmetic operand costs must remain explicit; the full bit-complexity proof
remains deferred by agreement. Preserve the current instrumentation work and
finish its pending independent kernel/extraction checks when revisiting it.

### Real producer integration: standalone typed CFG profile

`formal/build_cfg_producer.py` now builds a standalone untrusted producer and a
separate extracted consumer. The producer reuses `assembly_order_search.ml`
through an extraction-module adapter, computes independent value/potential/
progress evidence, stabilizes pipeline annotations without consulting traversal
bounds, constructs the operational graph and calls GLPK through `cfg_glpk.py`.
The new route has no hard-coded count certificate or longest-path optimizer.

Fresh file-based certificates for increasing, countdown and straight-line inputs
are independently accepted with bounds 54, 34 and 10. A bounded cyclic LP is
also solved by the GLPK bridge. These tests do not establish inference
completeness or replace the final general proof audit. The historical Haskell
CLI is unchanged; the new route has explicit typed-program scope. See
`CFG_PRODUCER.md` for commands and the remaining boundaries. Checker cost
accounting remains deferred as agreed.

### Memory/call extension: first architectural-memory obligation

The register-only producer/checker remains the acceptance baseline. Its declared
initialized machine and supported instruction inventory have not been widened.
The full convergence/coverage audit remains outstanding; example stabilization
must not be substituted for that argument.

`WordMemory` already supplies numeric cell concretization, strong stores,
uncertain-address weak stores and checked byte-to-word indices.
`WordMemoryValues` now supplies candidate-address loads, pointwise memory joins
and executable sufficient inclusion, with containment proofs. Uninitialized
storage is live and numerically denotes all machine words. The new interval
projection theorem relates each cell to the existing signed-interval domain;
it does not prove initialization-tag or provenance equivalence. Empty candidate
loads return `None` and must never be interpreted as absence of executions.

The load containment theorem quantifies over every candidate concrete address,
not just a chosen maximum-cost alternative. Architectural values are independent
of cache classifications, pipeline timing and traversal evidence. This boundary
is checked by the dependency policy.

Next obligations: a finite executable memory representation and initial-region
contract; effective-address coverage with modular Word32 arithmetic and alignment;
load/store architectural successors; then cache/pipeline access-event integration.
Calls require separate calling-context and return-continuation adapters. Neither
loads/stores nor calls are admitted by the current CFG byte consumer yet.

### Memory extension: current proof boundary

`WordMemoryFinite` provides finite cells, sufficient inclusion, checked loads,
strong/weak stores and representation-length preservation. `WordMemoryAddress`
enumerates candidate base values under an explicit address-enumeration budget,
computes modular Word32 effective addresses and checks every alignment/range.
A failed candidate invalidates the transfer; it is never filtered out of a
successful successor set. The budget produces unsupported/resource failure,
not an execution or loop bound.

`AssemblyWordMemory.word_memory_value_next_sound` proves both existence of the
concrete load/store successor and its containment for every represented state.
`AssemblyMemoryCFG` combines those operations with the existing backward-
calculated register/flag transformers and instantiates fixed-point invariant
validation. Its theorem is architectural coverage only, not a timing bound.

`MemoryPipelineRound` extends executable rounds using the existing slots,
phases, issue arbitration, publication and control flush. The architectural
retirement theorem is proved for successful results. `MemoryPipelineEffects`
proves that current memory and saved operands implement the architectural access
when operand agreement holds, without restoring unrelated buffered registers.
The generic reservation-disjointness lemma protects read operands against live
memory writers. Whole-machine preservation must establish operand agreement;
its diagnostic check alone is not a progress or coverage proof.

The thesis states that cache analysis covers instruction caches only (chapter 6,
page 74); its five-stage Harvard pipeline accesses data memory in MEM (page 77).
`PipelineModel.memoryExchange` advances that stage by one cycle. The extension
therefore adds no data-cache analysis or shared instruction/data-bus scheduler.
Data-memory operations leave the instruction cache unchanged. This resolves the
possible ambiguity in the earlier plan's phrase "cache/pipeline effects".

Regressions cover modular wrapping, alignment/range failure, exhausted address
budgets, unknown cells, strong/weak stores, destination/base aliasing, omitted
value successors, nonleast memory annotations, and an older store retiring while
a younger load advances to MEM. The latter load observes the stored value on its
next round; no drain is inserted.

`MemoryPipelineCollectingSound.amemory_prepare_contains` now proves whole-round
collecting containment, including simultaneous data-memory retirement and younger
stage advancement. Instruction-cache uncertainty retains both hit/miss outcomes.
The memory commitment preserves private core-register slots as well as unrelated
architectural registers; an overlap regression checks this distinction.

`MemoryPipelineNames`, `MemoryPipelineFreshness` and `MemoryPipelineCanonical`
prove order-preserving occurrence renaming and normalization of these transitions.
`MemoryPipelineInvariant` instantiates immutable local invariant checking and
fixed-point induction for the memory/value/collecting-pipeline product. It covers
successful execution prefixes and accepts a certificate with a store retiring
while a younger load advances, then observes the updated memory. Omission of that
load successor is rejected. A separate cold-entry extracted test constructs
29 explicit annotations covering both instruction-cache outcomes; the checker
accepts these and rejects omitted initial successors. A backward store/branch
loop also stabilizes at 40 checked annotations without reading traversal evidence.
That loop deliberately does not terminate: acceptance establishes invariant
coverage only and must not be converted into a traversal or WCET claim. This is an executable
CFG invariant checker, not yet
a memory-enabled WCET byte consumer.

`MemoryPipelineAdmission`, `MemoryPipelineResources`, `MemoryPipelineOperands`,
`MemoryPipelineOrder`, `MemoryPipelineLive`, `MemoryPipelineUnique` and the cursor
adapters establish source identity, saved operands, resource separation, phase
ordering, live-slot accounting and architectural-cursor correspondence. In
particular, operand agreement for pending memory accesses is derived from
initialized execution prefixes rather than supplied by evidence.
`MemoryPipelineRetirement.memory_initialized_access_retirement_progress` then
derives memory-retirement readiness from these invariants and independently
checked value/address coverage. Non-retiring stage progress is proved separately.

`MemoryPipelineBuffers`, `MemoryPipelineFlags` and `MemoryPipelineBranches`
now also establish numeric-buffer validity and preservation of branch decisions
in the presence of memory tasks. These reuse the original instruction effects
and flag semantics; memory is not translated into a numeric instruction.

`CfgLocalRetirement` factors arithmetic/comparison readiness through the retiring
task's own source identity and current operands. It does not require other live
tasks to be ordinary instructions. `MemoryPipelineRoundProgress` reuses these
lemmas and derives uniform retirement readiness for the mixed instruction set.
It composes this with slot updates into complete round existence, under explicit
fetch-admission and control-selection-safety premises. Uniform retirement readiness is also
derived directly from initialized prefixes, with checked value/address coverage. No pipeline draining is introduced.
`MemoryPipelineFetch` now derives address ownership and control-selection safety
from sequential fetching and flushing, and supplies
`memory_initialized_update_progress`. Given an independently admitted source
image and checked value/address coverage at the current state, every initialized
successful prefix has a next round. No supplied scheduling witness or traversal
bound is needed. Source-image admission remains a loader-facing contract to be
checked when exposing the memory byte profile. Round existence alone does not
establish eventual advancement or termination.

**Not yet admitted by the WCET consumer:** local termination and count/flow projection, timing composition
and versioned decoding. The register-only byte profile remains unchanged. Neither
successful-prefix coverage nor memory-retirement readiness alone establishes the
requested maximal-execution WCET theorem. Calls remain outside this milestone.

Producer integration is a separate usability obligation. The checker must accept
independently supplied valid memory evidence; automatic generation is neither a
soundness premise nor a prerequisite for completing memory admission.

### Mixed memory rounds: local timed completion

`MemoryPipelineTiming` connects the unchanged mixed round function to the existing
`LocalRoundTiming` contract. Labels describe actual fetch observations, not
instruction opcodes. The elapsed-charge theorem telescopes over complete traces.
`MemoryPipelineService` derives pending membership from emitted requests and
proves completion under the independent local pending-service guarantee. Combined
with initialized update progress and checked value/address coverage, a nonterminal
state has a timed successor. This does not bound the number of rounds or prove
whole-program termination. No LR recurrence or data-cache model is introduced.

The overlap regression has an older store retire while a younger load advances:
the simultaneous update costs one no-fetch round, not two instruction durations.
Count-to-retirement accounting and the final memory WCET consumer remain open.

### Memory retirement/count semantic bridge

`MemoryPipelineProjection` projects completed mixed rounds to architectural
memory CFG visits using actual retirement selection, never state inequality.
`MemoryPipelineAccounting` bounds retirement observations by those source visits.
`MemoryPipelineCount` connects this projection to the existing generic
`PotentialCount.potential_prefix_bound`: closed value invariants, nonnegative
potentials and local decrease obligations give bounds on selected visits.
These potential obligations remain explicit mathematical premises; this adapter
does not claim an executable memory-potential evidence checker. The regression
counts two self-branches as two visits even though the architectural state is
unchanged. No traversal evidence enters pipeline transitions or invariant closure.

Next: instantiate these obligations with independently checked memory count
certificates, then combine local pipeline progress with count bounds. Round-count
bounds, termination and the memory WCET byte consumer remain incomplete.

### Executable memory affine count checking

`AssemblyMemoryPotential.memory_potential_check` checks the independent
memory/value invariant certificate, affine register coefficients, initial bound,
nonnegativity and every local charged decrease. Its prefix-bound theorem feeds
`MemoryPipelineCount.memory_checked_potential_bounds_pipeline_visits`.
The extracted regression accepts two selected visits for store/load and rejects
an understated bound, omitted successor and unpaid transition. Value closure
still does not depend on this count check.

Ordinary instructions reuse the existing calculated affine effects. The current
memory-access effect uses successor upper minus predecessor lower interval bounds;
this is conservative and can lose relational precision even for stores. Precision
improvement is required before claiming useful general memory-loop inference.
No producer search has been added. Selected-count checking alone does not prove
termination: uncounted progress and pipeline round bounds remain separate.
The final memory WCET byte consumer is still incomplete.

### Memory potential preservation refinement

Store effects now preserve register potentials exactly. Loads also preserve them
when the destination's total affine coefficient is zero (including duplicate
coefficient cancellation). Both facts follow from the actual architectural
Word32 memory transformer, not interval endpoint coincidence. The extracted
checker accepts an affine certificate with an uncertain untouched register across
store/load. Loads with nonzero destination coefficient retain the conservative
interval-difference fallback. This precision change does not add a producer,
change value closure, or establish whole-execution termination.

### Checked architectural progress and total retirement bounds

`AssemblyMemoryProgress` checks bounded location ranks for every uncounted
successor, separately from value closure and selected-count potentials. Its
combined rank excludes infinite architectural memory executions and, using checked
value/address progress, reaches the declared exit. `memory_total_prefix_length`
bounds all architectural steps by `Z.to_nat ((cap+1)*upper+cap)`.
`MemoryPipelineCount.memory_checked_total_bounds_retirements` transfers that bound
to completed pipeline retirement observations. This is not a cycle bound.

The extracted tests accept a counted store followed by an uncounted load with a
decreasing progress rank. A self-loop with no selected sites has a valid zero
selected-count bound but fails termination checking. This preserves the distinction
between count bounds and progress. Still required: prove pipeline rounds cannot
continue indefinitely with finitely many retirements, then complete timing/LP
composition and the memory certificate byte profile.

### Oldest mixed instruction advances

`MemoryPipelineOldest` reuses the existing in-order phase and occurrence-order
lemmas. It proves that the oldest DI task has no live older reservation or flag
writer blocking it, is selected by decode arbitration, and advances to EX. The
whole-round theorem preserves that task through publication and control flushing.
Every successful non-MEM round advances the oldest task by one pipeline phase.
The result covers arithmetic, comparisons, branches and admitted memory accesses;
it introduces no draining, serialization or loop-specific behavior.

`memory_checked_oldest_eventually_mem` now composes initialization, round
existence and phase advancement: an oldest task in an initialized reachable
configuration reaches MEM with its identity and slot preserved. Its premises are
an independently admitted source image, a checked architectural invariant, and
initial containment. Architectural reachability is projected from actual
retirement selection; local value/address coverage follows from fixed-point
invariant checking. No traversal bound or supplied compatible schedule is used.
The induction measures remaining pipeline phases, not program iterations.

This is a prepared-round path result. The existing independent pending-service
adapter realizes such paths as completed timed rounds. Connecting these results
to bounded retirement observations, excluding infinite nonretiring runs, and
composing the total timing/LP consumer remain open.


### Memory retirement observations and local distance

`MemoryPipelineRetirementEvents` connects MEM selection to an architectural
step and the corresponding retirement observation. Checked value invariants and
source admission establish an extension observing the oldest instruction's
retirement. `memory_checked_oldest_timed_retirement` realizes this extension
under the independent local pending-service guarantee.

`MemoryPipelineRetirementDistance.memory_oldest_retirement_free_distance`
establishes a universal bound for any completed trace with no retirements,
starting from an initialized reachable configuration containing an oldest task:
its round count plus that task's phase rank is at most three. This is a bound
on stage advances, not elapsed time or an instruction-cost assignment. It uses
no traversal evidence. The empty-pipeline refill case, total round-count
composition, and final memory WCET certificate profile remain to be connected.


### Mixed-pipeline round bound

The empty-pipeline case now follows from ordinary issue/publication: when a
source instruction is present, a successful update refills the pipeline.
`memory_nonterminal_retirement_free_distance` therefore bounds a retirement-free
nonterminal completed trace by four rounds, including empty entry.

`MemoryPipelineRoundCounting.memory_round_count_from_retirements` splits any
running trace into five-round segments and proves each full segment contains a
retirement. Consequently `rounds <= 5 * retirements + 4`. This has been proved
for the mixed memory/control transitions; it is not an assumed extension of the
old register-only capacity argument. It is a round bound, not elapsed WCET.

`memory_checked_total_bounds_rounds` composes the result with the independent
checked potential/progress certificate. `memory_checked_no_infinite_running_trace`
excludes infinite sequences of completed nonterminal updates. Pending service
completion and nonterminal successor existence remain separate proved results;
this theorem alone does not claim absence of incomplete-service stalls.
Still open are maximal-execution/exit composition, timing-graph and exact-LP
integration, and the memory-aware certificate byte profile.


### Maximal memory executions end at the declared drained exit

`MemoryPipelineMaximal.memory_initialized_finite_maximal_is_exit` combines
checked value coverage, initialized nonterminal round existence, and the
independent pending-service contract. A finite maximal execution cannot stop at
an executable source location. At an absent source location, preserved cursor
and live-source invariants establish an empty pipeline, and the checked
architectural transfer identifies that location as the declared exit. The fetch
cursor agrees with it. No drained boundary is imposed during execution.

`memory_checked_maximal_execution_accounting` composes this exit result,
completed-round charge telescoping, and the round bound derived from independent
potential/progress evidence. Together with the separately proved exclusion of
infinite completed nonterminal runs and service completion, these discharge the
operational termination/accounting obligations. The elapsed-charge sum still
needs its checked timing-graph and LP upper-bound adapter; this result is not
yet a WCET acceptance theorem or memory byte-profile admission.


### Memory timing/flow/LP composition

`MemoryPipelineTimingCoverage` retains actual completed-round labels through
occurrence normalization and collecting transfer. The memory admission premise
is taken from each checked local annotation. `MemoryPipelineTimingPaths`
projects executions through immutable checked coverage references without
consumer search. `MemoryPipelineFlowBinding` checks graph endpoints and charges
against these kernel-derived labelled successors.

`MemoryPipelineFlowCapacity` reuses the existing sparse capacity scan and exact
LP soundness theorem. Capacities are justified by the newly proved mixed-pipeline
round bound, independently of fixed-point closure. It supports both exact LP
implementations; the composed checker uses the indexed implementation.

`MemoryPipelineBound.memory_checked_finite_maximal_bound` establishes the
claimed exact LP upper bound and drained exit for arbitrary evidence passing
`memory_bound_components_check`, under explicit independent program admission,
initial architectural/pipeline containment and pending-service assumptions.
The checker explicitly requires agreement of architectural and pipeline exits.
`memory_checked_no_infinite_execution` excludes infinite completed nonterminal
runs. These theorems do not rely on producer or optimizer correctness.

The overlapping live-entry store/load fixture passes the combined extracted
component checker. Regression proofs reject understated round costs, omitted
flow dimensions and inconsistent exits. This fixture does not establish cold
initialized-input admission. The standalone memory program/model/certificate
format, verified decoding and independently bound initial-state checks remain
unfinished; the production byte consumer remains register-only.


### Independent typed memory inputs

`MemoryPipelineInput` binds finite code, initial register ranges and architectural
memory cells to an empty initial pipeline and cold instruction cache. Initial
architectural and pipeline containment are proved for every concrete input in
those regions. The source-admission check derives instruction support and saved
PC validity from the independent code. The existing address-enumeration budget
remains a transfer-support limit, not a traversal or fixed-point bound.

`memory_input_checked_maximal_bound` and `memory_input_checked_no_infinite`
compose the consumer theorem without caller-supplied initialization or source
admission proofs; only represented input values and the external service
contract remain semantic premises. The tests reject PC loads, unaligned code
addresses and substituting a live-entry certificate for cold initialization.

The extracted independent-input checker accepts the cold store/load fixture
with 29 explicit annotations. Its deliberately coarse two-edge graph merges all
nonterminal annotations, assigning checked round costs of one under delay one.
The exact LP witness gives bound 15 (14 self-transitions and one exit). This is a
conservative integration witness, not a claim of tightness or a replacement for
the producer. File/byte decoding, callback-free finite evidence and standalone
CLI integration are still required before production memory admission.


### Finite memory certificate boundary

`MemoryPipelineFinite` defines independent typed inputs and certificates using
finite lists only. Registers reuse the existing finite interval-value format;
architectural memory cells accompany each value annotation. The kernel builds
immutable primitive arrays for both invariant tables and finite tables for
projection/dimension references. Supplied data contains no executable callbacks.
Shape checks reject inconsistent table lengths and out-of-range entry indices.

`memory_finite_accepted_refines` connects acceptance directly to the checked
semantic interface using these internally constructed tables.
`memory_finite_maximal_bound` and `memory_finite_no_infinite` quantify over
arbitrary finite certificates and all concrete initial registers/flags/memory
in the independent input region. The extracted checker accepts the serialized-
data-shaped cold store/load fixture at bound 15 and rejects missing dimension
rows, invalid entries and empty evidence. Verified textual/byte decoding and a
standalone executable remain the next boundary; no production-profile promotion
has occurred.


### Memory certificate and independent-input wire boundary

`MemoryPipelineCertificateWire` uses certificate format 3/profile 3, distinct
from register CFG profile 2. Word cells have explicit uninitialized/interval
tags. The certificate token round-trip and full-consumption theorems are proved;
unknown cell tags and trailing tokens cannot decode successfully.

`MemoryPipelineInputWire` decodes separate program and model documents (magic
57435070 and 57435071, document version 1). Instructions retain explicit source
addresses; the first-match lookup convention is unchanged. Instruction frames
contain either the existing ordinary instruction encoding, a word load or a
word store. The model supplies local service parameters, initial values/memory
and the checked-address enumeration budget. Exact rational parsing is reused.

`memory_input_bytes_maximal_bound` and `memory_input_bytes_no_infinite` connect
successful three-file validation to the finite consumer theorems. The extracted
cold store/load fixture passes through actual decimal text decoding at bound 15;
extra program/certificate data and register-profile certificates are rejected.
Standalone CLI/result classification, resource budgets and final migration
regressions remain before exposing the memory profile as a production route.

### Memory certificate input binding

`MemoryPipelineBoundWire` adds the format-3/profile-3 packet marker `-2`.
It checks exact equality of the decoded integer tokens of the independent
program and model with the packet's recorded inputs before checking the finite
certificate. Whitespace differences do not change identity. Unbound development
certificate bodies remain available through the reference route; they are not
accepted as bound packets.

`memory_bound_bytes_maximal_bound` and `memory_bound_bytes_no_infinite` carry
the existing memory acceptance results through this wrapper. The packet parser
has round-trip and full-consumption proofs, and the identity test has an exactness
proof. This adds no producer correctness premise. Standalone diagnostics, resource
limits and command-line integration remain pending.

### Memory checker diagnostic refinement

`MemoryPipelineDiagnostic` reports component failures without changing the
accepted semantics. It checks collecting and architectural value invariants
once each, followed by potential, progress, timing, capacity and exact LP
obligations. Unsupported successor generation (including exhausted address
enumeration) returns `MemoryUnknown`; false coverage or malformed finite table
shapes return `MemoryInvalidEvidence`. Array-allocation failure is also unknown.
`memory_count_result_refines` establishes Boolean equivalence with the existing
count checker; `memory_diagnostic_finite_refines` proves that every diagnostic
acceptance is accepted by the established finite memory checker.

Extraction regressions cover accepted cold-entry store/load evidence, malformed
table shapes, understated potential bounds and a zero address-enumeration budget.
Document-level diagnostics, external work limits and standalone CLI integration
remain outstanding.

### Standalone memory byte consumer

`MemoryPipelineBudget` bounds document lengths and explicit evidence dimensions
before semantic checking and primitive-array allocation. Its structural measure
also includes memory-cell lists, but is not a wall-clock or bit-complexity bound.
`MemoryPipelineDiagnosticBytes` preserves invalid/unsupported outcomes through
input decoding, identity binding and finite semantic validation. Every accepting
result refines the bound-packet checker. Exceeding either explicit limit returns
unknown. `ExtractMemoryConsumer.v` exports only this consumer and its defaults;
`memory_verify.ml` contains only file I/O and result reporting.

### Memory CLI routing validation boundary

`--profile cfg-memory --model-file MODEL --verify CERTIFICATE PROGRAM` now routes
the independent inputs to `WCETAC_MEMORY_KERNEL` (default
`wcetac-memory-verify`). The process adapter and complete Haskell CLI are tested against the real
extracted kernel. The previously missing build dependencies were restored in
isolated `/tmp/wcetac-cabal` and `/tmp/wcetac-glpk` prefixes, preserving the pinned
Haskell dependency versions. GLPK 5.0 was built in GNU C11 mode with `-fPIC`.
The memory CLI regression checks fresh acceptance, identity rejection, old
format rejection, verify-only admission and incompatible reference options.
The broad Haskell regression gate is recorded separately.

### Memory-admission milestone: completed validation

This section supersedes the earlier development-status statements for the memory
checker. The supported typed aligned Word32 LDR/STR CFG profile is admitted by
the extracted consumer and the explicit Haskell `--profile cfg-memory --verify`
route. `memory_diagnostic_bytes_maximal_bound` directly proves the elapsed bound
and declared exit for finite maximal admitted executions;
`memory_diagnostic_bytes_no_infinite` excludes infinite completed-round runs.
The independent pending-service contract supplies completion of pending fetches.
All these claims are relative to the declared machine and initial-state model.

Validation includes independent kernel checking, assumption/dependency audits,
fresh cold-entry store/load evidence, malformed/omitted/understated evidence,
input/model binding and version checks, address/document/evidence budget outcomes,
standalone verification with an empty PATH, the full Haskell regression suite,
and the previous GLPK-backed register-CFG producer/checker tests. The store/load
fixture's coarse bound 15 is an integration witness, not an optimal bound.

This milestone does not require or establish a general memory producer. Assembly
frontend admission of memory, calls, writeback, byte/multiple transfers, complete
checker cost accounting and arithmetic bit-complexity are separate work. Fixed-point
closure and independent traversal evidence remain separate components.
