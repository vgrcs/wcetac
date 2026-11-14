# Cache and collecting pipeline abstraction interfaces

This development makes abstraction functions and adjunctions explicit, reusing
existing containment proofs. It does not change executable checking, certificate
formats, or the supported instruction profile.

## Semantic completion and best approximation

`SemanticHull.v` takes a concrete universe U and a family of representable
predicates G(b). It defines

    alpha(S) = {x in U | forall b, S subset G(b) implies x in G(b)}.

Abstract elements are predicates closed under this hull; order is inclusion.
For S contained in U, alpha(S) <= A iff S is contained in gamma(A).
The proofs establish closure, arbitrary meets and joins, and best approximation.
Equality of abstract elements is pointwise equivalence, without extensionality
axioms. Alpha is proof-level; there is no executable selection from arbitrary
predicates.

This is a semantic meet completion of the existing representations. It is not a
claim that raw finite cache maps or finite pipeline lists already form a complete
lattice. A completed element need not have one of those finite encodings.
The best semantic transformer is alpha composed with concrete image and gamma;
the existing executable transformer need only contain that result.

## Must-cache interface

`CacheDomain.v` uses the exact finite-capacity LRU representation as its concrete
universe, including unique ages and immutable instruction values. Basis elements
are optional must-age maps: None denotes no execution, whereas Some(empty map)
denotes every exact cache in this universe. The latter is not bottom.

The existing map admission check is representation consistency, not realizability:
in a capacity-one cache, distinct blocks both promised at age zero pass admission
but represent no exact cache. `CacheDomainTests.v` preserves this witness. The
semantic completion identifies such representations through their meaning.

Existing must joins and access updates are proved sound in this interface.
The old syntactic information-order least-join theorem remains valid; we do not
claim it proves semantic optimality in the exact-cache universe. In particular,
the implemented must access can over-age a block on a definite hit. A regression
exhibits this precision loss, so an adjunction must not be advertised as a proof
that this executable transformer is best.

`CollectingDomainAdapters.v` connects finite-map inclusion and access to these
semantics. Access retains its explicit duplicate-free-key premise. Current-cache
and saved-snapshot adapters require exact-cache well-formedness explicitly.

## Collecting pipeline interface

`CollectingDomain.v` lifts a component concretization to finite alternatives by
existential membership. List concatenation denotes exact union. Its completion
has an adjunction, bottom, coverage and successor-containment adapters.

`PipelineCollectingDomain.v` instantiates this with the existing numeric
three-slot pipeline and local-memory timing relation. Register/operand intervals,
must-cache snapshots, instruction identities, phases and clock upper bounds keep
their existing interpretation. The concrete universe here deliberately retains
all states of the existing relation; the exact-cache adapters state their stronger
premises separately. No global reachable-state assumption is imposed on supplied
annotations.

Successful preparation implies coverage of concrete local successors, reusing
`collecting_timed_prepare_contains`. This theorem retains the successful-preparation
premise and does not establish support for additional instructions. Checked
annotation inclusion also implies inclusion in this domain.

## Boundaries and remaining work

No LR server, new scheduling policy, or independent-schedule domination premise
is introduced. `CacheLRU` reuses the historically named `LRCache` module for cache
facts; the new cache domain does not assume an LR service contract.

These interfaces supply the domain side of the calculational argument, with
conservative transformer adapters. They do not complete integration of current
assembly value/count certificates with cache/pipeline timing and the LP checker.
That integration must establish supported-transition coverage, architectural
correspondence and timing/count/flow adapters for the same source profile.
The previously deferred full bit-complexity proof remains deferred.

## Validation

The six new modules compile in the pinned environment and pass independent
`rocq check`. Their 51 proved statements, including seven cache regressions,
have no axiom dependencies under `Print Assumptions`. Transitive dependency
boundaries pass. `cabal check`, whitespace checks and source-package content
verification pass. The executable is unchanged; this validation does not claim
a new end-to-end timing profile or a rerun of all executable regressions.

## Clock-free pipeline configurations

`CollectingClockFree.v` separates the invariant configuration from accumulated
local time for the existing completed-round, bounded local-memory profile.
Its concretization is `collecting_core_gamma a (fst concrete)`: it retains every
structural field, operand, saved cache, phase, occurrence identity and source
cursor. It drops only the external accumulated local clock. It neither changes
LR histories nor claims a normalization theorem for the LR profile.

`collecting_clock_free_step` proves successor coverage and an elapsed-round
charge together, for every represented state and arbitrary entry clocks.
Successful preparation remains a premise; unsupported preparation is not an
empty successor set. `collecting_clock_free_coverage` then permits a checked
covering configuration to replace the successor. `collecting_clock_free_inclusion`
reuses the existing finite core inclusion check, with no clock comparison.
These are semantic adapters; the public consumer is not switched to a new route.

Relative timing uses an explicit origin: `clock - origin <= budget`.
`collecting_relative_absolute` connects this to the existing timed interpretation,
and `collecting_relative_step` adds the checked round charge. Translating both
clock and origin preserves that interpretation. A zero relative budget does not
assert that a positive absolute clock is bounded by zero. Existing round-charge
telescoping continues to supply sequential timing accounting.

This removes accumulated clock growth from structural inclusion, but does not
prove finiteness of the configuration collection or implement loop timing.
Occurrence renaming remains separate: in `MachineProgram`, `next_issue` also
indexes the source instruction, so resetting it would change program behavior.
The next adapter must distinguish occurrence names from the program cursor,
while preserving ownership and relative ordering, before recurring pipeline
configurations can be identified across loop iterations.

### Occurrence names and source positions

`MachineOccurrenceNames.v` introduces `positioned_round`, with an explicit
source index separate from the core's fresh occurrence name. The legacy adapter
recovers exactly the previous straight-line cursor predicate. Renaming changes
live occurrence names and the fresh name together, retaining the source index,
fetch PC, occurrence addresses, sequential PCs, operands, results, cache
snapshots, request numbering and service state. Instruction lookup, PC operand
capture and resource reservations are proved unchanged. Concrete and collecting
representations are renamed together; their containment is preserved.

A legal naming map is strictly increasing on the finite support of live names
and the fresh name. This implies injectivity there, so equality used for ownership
is preserved in both directions. The existing `occurrence_rank` construction
supplies such a map and compresses gaps. This theorem does not require annotations
to originate from the producer. Renaming arbitrary invalid states does not make
them valid; machine admission remains a separate obligation.

The new coordinate interface is not yet substituted for `MachineProgram` in the
consumer. In particular, this iteration does not prove whole-round commutation:
decode arbitration, fresh issuance, successor naming and structural admission
must still be connected before normalized states can replace running states.
The naming map may change after issuance or retirement, so blindly using one
fixed renaming for every future round is not justified. No LR request/history
renaming is claimed. These are explicit integration obligations, not assumptions
of the proved containment lemmas.

### Arbitration and issuance under renaming

`MachineOccurrenceArbitration.v` now proves that strict ordering on the finite
support preserves oldest-DI selection, including slot permutations, and that
reuse arbitration is unchanged. Fresh fetch preparation commutes with renaming:
the occurrence is renamed but its address, PC operand, cache classification,
cache update and next fetch PC are preserved. Failure reasons are preserved too.

`round_extend_names` agrees with the existing naming map up to the fresh name
and extends it by consecutive numbers beyond that point. Its fresh-counter and
order theorems justify allocating new identities without assuming the original
map preserves successor globally. The order theorem requires live names to be
below the fresh name, an explicit structural well-formedness premise. Tests
include reversed ordering (which changes selection) and a fixed rank map's
saturation beyond its support (which prevents using it unchanged forever).

This discharges arbitration and issue preparation from the preceding remaining
obligations. Still required are stage-update/retirement commutation, publication
with the extended successor map, admission preservation and integration with
positioned transitions and the consumer. No whole-round theorem or normalized
consumer route is claimed yet.

### Whole round preparation

`MachineOccurrenceTransition.v` completes commutation for
`machine_round_prepare_valid`. Numeric evaluation, each slot update, retirement
collection and publication commute with occurrence renaming. The theorem
preserves both successful results and error results. It requires order preservation
on the current naming support and `f (S next_issue) = S (f next_issue)` for fresh
publication. `round_extended_prepare` derives these requirements from the earlier
extension construction, given live names strictly below the fresh counter.

The result is exact equality of prepared cores after coordinated renaming,
including events, operands, architectural results, cache snapshots and pending
request records. It is not merely a timing inequality. Tests exercise simultaneous
EX/DI/MEM stages, cold and warm issuance, and a collapsing map that breaks fresh
publication. The original ordinary instruction subset and independent model
remain unchanged.

This closes stage-update, retirement and preparation-publication commutation.
The remaining normalization obligations are preservation of the executable
admission checks and structural well-formedness, plus positioned-transition and
consumer integration. The theorem concerns preparation, not an LR completion
transition, and does not claim loop timing or normalized certificate acceptance.

### Admission and ordered representation

`MachineOccurrenceAdmission.v` proves that legal renaming preserves executable
core admission: live-before-fresh ordering, unique identities, phase occupancy,
register/operand/result checks, sequential-PC checks and unchanged service-field
checks. It also preserves the existing cache age/value predicates and the
phase-versus-age ordering invariant, hence
`machine_round_ordered_representation_wf`. Canonical occurrence ranks are an
instance of the admission theorem. These statements quantify over arbitrary
admitted representations, not just reachable or producer-generated ones.

`round_rename_checked_prepare` lifts the previous preparation theorem through
`machine_prepare_round`, with original admission, finite-support order and the
fresh-successor condition explicit. It preserves model rejection as well. The
admission theorem is forward preservation; it does not claim that renaming an
arbitrary invalid representation cannot repair it. Tests separately demonstrate
rejection when distinct live names are collapsed.

The existing representation predicate is deliberately narrower than complete
semantic well-formedness: historical operand/snapshot provenance is not proved
by it, nor does its cache age/value predicate assert full finite-capacity LRU
shape. All cached contents and snapshots are unchanged by these renamings.
Positioned-transition and normalized-consumer integration remain outstanding;
no default consumer, certificate format or accepted program profile changes in
this iteration.

### Positioned transitions and normalized inclusion adapters

`CollectingNormalized.v` now computes the same canonical naming support from
represented concrete and abstract configurations. Its containment theorem
connects coordinated normalization to finite reification. A positioned annotation
has a separate source index and a finite clock-free configuration. Its
concretization compares that configuration with the canonically renamed concrete
core. `positioned_annotation_leb` checks source-index equality and existing finite
core inclusion; `positioned_inclusion_sound` proves this sufficient for containment.
No producer origin, leastness or reachability premise is used.

The positioned preparation adapter advances its source index by the number of
observed fetches, independently of the occurrence counter. Retirement does not
advance that index. Preparation and publication commute with coordinated legal
renaming. Tests deliberately give different source and occurrence numbers to
exercise their independence; such test coordinates are not claimed to satisfy
a program cursor predicate. Source admission and terminality remain separate.

These are executable, proved adapters, not a migrated consumer. Still required
are a cursor-preservation/exit adapter for positioned program transitions and
successor closure in the normalized interpretation (including normalization
after a transition), followed by integration with charge/count/flow evidence.
The existing public consumer and certificate formats are unchanged. Normalizing
an annotation by reification may forget cache promises; inclusion is sufficient,
not an assertion of lossless finite representation or guaranteed convergence.

### Conditional branch continuation: first control-flow adapter

`CollectingBranchBoundary.v` reuses `AssemblyOrderValues.order_successors_sound`
and its progress theorem to select conditional continuations from saved comparison
outcomes. Those outcomes are produced by the existing backward-calculated
comparison segments; this adapter does not introduce a new guard abstraction or
reapply a stale comparison to current register values. Taken targets may precede
the branch address. Unknown outcomes retain both alternatives.

The concrete and abstract states pair architectural value/flag information with
a pipeline configuration. Interpretation is conjunctive. This adapter preserves
architectural registers, slots, caches, request counters and service history,
and redirects only the fetch PC to the architectural successor. It checks that
the input fetch PC agrees with the architectural instruction location and that
all slots are reusable. The independent program must contain a supported
`OrderBranch` at that location. Successful output gives both successor containment
and existence of an architectural continuation for every represented input.

This is a **continuation adapter at an already drained boundary**, not a timed
branch implementation. It does not drain, flush or execute a pending branch,
assign zero time to a branch, insert drains in the thesis model, or certify a
loop's WCET. No branch with a pending slot is accepted by this adapter. No time
charge is returned. The remaining connection must derive such a boundary from
the admitted control pipeline execution (with its cache/service effects and
elapsed charge), establish architectural/pipeline coherence across that execution,
and attach the independently checked traversal evidence. Public timing admission
is still straight-line until that composition is complete.

`PositionedProgram.v` also finishes the interrupted straight-line cursor work:
source position advances by observed fetches, its address relationship is
preserved, and terminality requires the declared exit plus a drained pipeline.
Terminal tests are invariant under occurrence renaming and coincide with the
legacy test on legacy coordinates. This source-index proof is not used as a
branch-target rule; branch continuation uses the architectural successor PC.

### Observed control-round charges

`ControlRoundCharges.v` adds elapsed accounting to the existing post-selection
control driver. Each transition carries an operational observation and a completed
local-round step. Erasure recovers the existing driver; timing projection recovers
the local-round trace. Their composition proves completion and telescoping elapsed
charges. Pending control cannot take an empty trace. A separate theorem includes
the selection/update/flush prefix charge, so that prefix is never free.

The observation relation is a semantic parameter, not evidence supplied by a
certificate. Realization requires explicit progress for every observed round.
The logical stage rank is not elapsed time, and this development assigns no
constant cost to a branch instruction. Tests cover a completed MEM round, refusal
of zero-round completion and invented labels, selection misses and fractional
delays.

This is an accounting adapter, not yet a branch machine instance. Deriving its
observations and post-selection projection from executable branch transitions,
preserving architectural/pipeline coherence, and connecting the resulting completed
state to `CollectingBranchBoundary` remain open. No automatic drain, new pipeline
policy, looping WCET acceptance or public consumer migration is introduced.

### Checked control retirement to the conditional boundary

`ControlBranchRetirement.v` implements a three-slot completion decoder. It accepts
exactly one completed selected occurrence and two idle neighbours, retaining the
completed slot as `RoundOldDone`. Pending neighbours, duplicate completions, wrong
owners and wrong slot counts cannot pass. Every existing post-selection driver
run from a three-slot isolated pending layout produces a decodable completion;
this follows from the established completion and determinism theorems. The decoded
target agrees with the driver's `control_redirect`, not an externally chosen CFG
edge.

Retirement checks the independent architectural branch semantics, source cursor
and target agreement. Successful retirement establishes the existing drained
`branch_continuation` relation. It preserves published registers, cache, service
state and both fresh counters; it changes slot ownership and the fetch cursor.
Collecting coverage uses an annotation covering the **post-execution publication**,
not an old entry cache. The composed timing theorem retains selection-prefix and
control-driver charges.

This adapter does not establish the operational origin of the published core or
the observation labels. Executable branch stage effects and the first-selection
update/flush projection remain open. No new draining policy or zero-time branch
is introduced. The legacy control projection uses natural-number targets; this
adapter explicitly checks conversion to the architectural integer PC and does
not coerce negative addresses. The public consumer and executable formats remain
unchanged; looping timing acceptance is not yet available.

### Executable decoded branch effects

`BranchControlEffects.v` reuses `order_next` to compute a supported branch effect
from captured architectural flags and the immutable occurrence address. A global
architectural PC that has moved ahead cannot replace that address. The checker
returns `None` for missing/nonbranch instructions or targets outside the natural
address range used by the existing control projection.

The checked effect is installed at EX and preserved through MEM. The isolated
EX-to-completion suffix takes two **logical** rounds, not two units of elapsed
time. Its completed target equals the architectural successor PC. Consequently,
with a three-slot isolated layout and matching published cursor, the existing
retirement adapter succeeds without assuming target agreement. Snapshot ownership
and occurrence identity are retained by the reused control driver.

The executable helper `branch_effect_advance` is used under a successful
`branch_decode_effect` premise; arbitrary arguments to that helper are not an
accepted branch semantics. Captured flags must come from dependency-safe decode.
This iteration does not yet derive that scheduling premise, the first-selection
update/flush, published cache/service state or access observations from whole-machine
steps. The numeric core itself still has no branch task constructor. These are
explicit remaining integration obligations; the public consumer is unchanged.

### Branch flag dependencies

`BranchFlagDependencies.v` derives flag writers from the existing architectural
comparison classification. Both comparison forms write flags; supported arithmetic
and branches preserve them. The executable gate scans every active occurrence in
all three machine slots and looks up the independent instruction image. An older
comparison (or missing older instruction) prevents capture. A younger comparison
is not an older dependency; its exclusion from premature commitment still belongs
to the scheduler proof.

`branch_decode_with_dependencies` distinguishes waiting for flags from unsupported
branch semantics and successful captured effects. The gate is paired with proofs
that every represented older active instruction is a nonwriter, that flags survive
an architectural retirement prefix of such instructions, and that the branch target
therefore stays unchanged. Occurrence age, not source-address order, determines
which tasks are older. Regression witnesses show that early capture before a
comparison can reverse the branch decision, whereas an older ADD can change a
register without changing the decision.

This is a decision-stability theorem, not full-state equality. The generic
retirement-prefix relation must still be connected to actual machine retirement
and published flags. Architectural register coherence, hazard/scheduler preservation,
selection/flush and derived timing observations remain open. No permission to
flush unretired older work is inferred from the flag gate. The whole-machine
numeric core and public consumer are not promoted to a branching timing profile.

### Comparison publication from machine slots

`MachineComparisonCommit.v` introduces checked comparison retirement from the
actual three-slot storage. The operation looks up the independent instruction
image, requires MEM, checks that no older active occurrence remains, and checks
the architectural source cursor and saved comparison operand. It computes signed,
unsigned and zero flags using the shared architectural comparison definition,
including Word32 immediate normalization. It preserves current general-purpose registers instead of restoring the operand
snapshot, writes the wrapped retired PC into R15 as the existing numeric core does,
and marks only the retired slot `RoundOldDone`. The
published cache/service state, fetch cursor and occurrence/request counters remain
unchanged. A consumed slot cannot retire again without a new issue.

`machine_branch_decode_slot` obtains the branch occurrence from an actual DI slot.
It checks architectural source alignment and the existing all-slot flag gate.
`machine_comparison_then_branch` composes comparison publication with decode at the
following boundary; it is not a same-round forwarding rule. Its acceptance theorem
establishes two architectural transitions, comparison then branch, and equality of
the captured branch state with the published architectural state. This strengthens
the previous decision-only result without equating an old register snapshot with
the current file.

These functions are checked machine components, not the full round driver. Failed
operand/cursor/ordering checks return `None`; they are not a claim that legitimate
machine executions may be discarded. Scheduler and task-admission preservation
must establish these checks for the intended execution profile before end-to-end
acceptance. The old numeric-only core admission still does not admit comparison
instructions. The next integration obligations are unified comparison/branch
scheduling and its preservation, selection/update/flush, collecting successor
containment and elapsed accounting. No new draining policy, opcode latency,
consumer profile or executable wire format is introduced here.

### CFG integration contract

The current correspondence review and helper restrictions are maintained in
[CFG_TRANSITION_CONTRACT.md](CFG_TRANSITION_CONTRACT.md). It distinguishes concrete
round execution from abstract guard preparation, and the formal local collecting
profile from the Haskell v21 conservative-miss route. The first integration gate
is still open; the recent checked adapters do not by themselves close it.
