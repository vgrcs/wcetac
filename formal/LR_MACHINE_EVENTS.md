# LR service, cache events and pipeline scheduling

This extends the [LR embedding](LR_EMBEDDING.md) with operational cache events
and logical pipeline rounds. The subject is the declared machine semantics.
The producer, its invariant search and the optimizer are not formalized and
are not premises of these theorems. No certificate or checker result is used.

## Service requests are derived from cache accesses

`LRFetchSemantics` defines a concrete state with an instruction cache and the
LR service state. A fetch examines the concrete cache. A hit advances one
round; a miss performs the service request transition already defined by
`LRSemantics`. That transition derives its completion bound from cumulative
service and FIFO completion premises. It does not assume the desired LR
recurrence or a constant bound on each actual response.

`lr_fetch_run_service_projection` computes the LR event sequence from the
cache accesses and proves it is a service execution. The number of requests
equals the number of actual misses. Idle rounds appear in this projection,
including a request-free suffix after the final request. Retirement and
control synchronization preserve the complete service state and the effects
of every already issued fetch.

These synchronization events take zero time. They are resource bookkeeping,
not the execution of an entire control instruction: every round used to
execute or drain instructions must appear separately as a fetch or idle event.

## Request-level streaming service adapter

`LRPendingStreams` gives an actual departure witness from growing finite
arrival/departure observations, positive sizes, owner FIFO and the explicit
pending-service guarantee. Request records contain no finish field.
`LRPendingWork` now proves that the selected owner's filtered prefix is
exactly the computed current period. Its block equality needs stable request
IDs; it does not assume service, FIFO or ordered arrival times.

`LRDepartureIdentity` adds the link from this witness to the finish used by
the local service semantics. Coherent departure prefixes and unique IDs in
each observation imply that any matching observed event is the same event.
Sufficient owner work therefore bounds that event's time at every observation,
which establishes the existing completion-semantics premise.

`LRStreamRecurrence.lr_stream_pending_request_step` composes these results
with the arrival-only partition recurrence. It first derives an actual event
whose departure lies between the selected arrival and its max-plus deadline,
then constructs `lr_service_step`. `lr_stream_observed_departure_step` covers
any matching observed departure, and `lr_stream_observed_embedding` applies
the established abstract transformer to that concrete transition. The empty
partition uses the existing zero-deadline sentinel; nonnegative latency and
selected arrival justify its connection to the first actual request. Equal
rational values, including endpoint ties, are handled explicitly.

The local service witness ends at the derived selected departure. Pending
service and the already proved deadline justify the service curve throughout
that interval; no final completion of the entire busy period is assumed.
This bounded interval is sufficient for the existing local transition. It is
not a proof of equivalence to the paper's maximal busy-period endpoint.

The machine connection remains separate. LR request IDs must be stable across
the global service history; locally rebased pipeline occurrence indices do
not establish that property. Each service request's arrival must also equal
the preceding operational clock after the intervening idle rounds. The new
request-level theorem sets its incoming clock to the arrival, but does not
derive this sequential alignment or show that cache/pipeline execution
generates the admitted stream observations. It adds no verified checker route.

## Coordinated must-cache calculation

The calculated state contains a must cache and an upper clock `U`. It derives
its own hit classification. A must hit charges one; missing residency evidence
charges

\[
d=\max(1,\lceil\Theta+S/\rho\rceil),
\]

for the admitted upper request size `S`. This is a charge for a service event,
not an instruction cost or an assumption about each actual response time.

`lr_fetch_step_sound` preserves cache containment together with

\[
\operatorname{actualClock}\le U,
\qquad\operatorname{actualEnvelope}\le U.
\]

The second inequality is essential when an earlier request completed before
its calculated deadline. Retirement and control synchronization may weaken
must facts through the domain join, while retaining that deadline. Concrete
hits can therefore receive conservative miss charges without creating actual
requests. The two request lists are not required to coincide.

`LRFetchLRU` discharges the generic cache premises with the existing proved
exact-LRU access, conservative must-aging access and must join. Its public
soundness theorems have no unproved cache-soundness callback. The module also
proves initialization, preservation of admitted caches and immutable
instruction reads. It covers the age-cache semantics; this is not a proof of
the Haskell container implementation or of arbitrary mutable code.

## Compare corresponding completions

The calculated state above is first a shadow calculation along the actual
event sequence. It is not claimed to have the same primitive pipeline stages
as the calculated pipeline. An actual hit and a conservative miss can take
different numbers of logical rounds.

`LRFetchAlignment` removes idle rounds while preserving the ordered fetch,
retirement and control events. Equal resulting resource words give equal
shadow cache results and equal shadow miss counts. Merely having the same
multiset of accesses is insufficient: a join between two accesses can change
the second access's classification.

The exact calculated clock is

\[
U_{\mathrm{out}}=U_{\mathrm{in}}+r+(d-1)m,
\]

where `r` counts fetch/idle rounds and `m` counts the calculated misses in the
ordered event sequence. It follows that a calculated sequence with the same
resource word and at least as many rounds bounds the actual final clock and
envelope. `lr_fetch_retimed_run_sound` proves this statement;
`lr_lru_rounded_retimed_run_sound` instantiates its cache operations and rounded
charge.

The resource-word and round-order premises are explicit scheduling obligations.
In particular, equal resource words include equal operands of retirement joins;
the following adapters derive these operands and the ordinary event ordering.
Nothing in this comparison assumes the final physical-time inequality it proves.

## Derive scheduling and snapshot facts

`PipelineSchedule` describes ordinary logical rounds using a single issue
port, occupancy of three slots, oldest-ready decode arbitration, fixed resource
reservations and unit EX/MEM transitions. A wait relation records blocked
rounds until a guard first permits progress. The max/add issue, decode and
retirement recurrences are consequences of these rules. They are not assumed
as equations satisfied by an analyzer's output.

The resulting schedules have strictly ordered issue, decode and retirement
times. Increasing a fetch delay or adding a resource conflict cannot advance
any corresponding completion. This compares absolute completion observations;
it does not assert that each difference between successive retirements grows.
The proofs include concrete operational traces, so the guard specification is
not supported solely by implications whose premises have no inhabitants.

`PipelinePrefix` then derives, where the indexed instructions exist,

\[
I_{i+2}\le W_i,\qquad I_{i+3}=W_i+1.
\]

Consequently, at retirement `i`, exactly the occurrences through `i+2` have
issued, truncated by the available ordinary segment. The complete chronological
fetch/retirement word is independent of hit bits. Fetch precedes the retirement
join on a shared round. The finite sorting definition specifies the semantic
observation word and retains every event; it adds no sorting work to the
certificate consumer.

`PipelineEventOrder` proves that this observation is ordered by logical round,
with fetch before retirement on ties. On valid operational traces, the order
is antisymmetric and a sorted permutation is unique. `PipelineEmission` uses
local round clauses: emit the occurrence issued at that round, then the
occurrence retiring at that round, with no duplicate retirements. It proves
that their concatenation equals the timestamp-sorted completed word. The
whole-word equality is therefore derived from local emission, not supplied as
a coherence premise. A finite emitter witnesses these clauses for every
operational timing trace. Its index scans are a semantic construction; no
linear-time consumer or emitter complexity claim follows from them.

`PipelineEmissionPrefix` restricts a completion observation to
`min(count, endpoint+3)` occurrences. The same locally emitted rounds remain
valid, the operational trace restricts, and the completed event word is
unchanged. The public observed timing theorem uses this issued prefix, so it
requires no classification of unobserved future fetches.

`LRFetchSnapshots` computes join operands from that occurrence-tagged word.
Issue saves the post-access must cache; retirement looks up that snapshot,
joins it into the current cache and removes its live identity. Duplicate live
identities and missing or already retired identities produce an unsuccessful
expansion. Inserting idle rounds preserves both successful expansion and
failure. Thus a common tagged word and initial snapshot state yield the same
ordered cache operations, including equal computed join operands. Repeated
instruction addresses are allowed because the table uses occurrence identities.

`PipelineSnapshotAdmission` derives successful expansion from local emission
and the operational trace, starting with an empty snapshot table. Immediately
before round `r`, a snapshot exists exactly for valid occurrences satisfying
`I_i < r <= W_i`. Issue is consequently fresh; retirement finds its saved
post-access cache; younger pending snapshots survive. The more general
sequence theorem accepts any initial table with that exact live support.
Success is not a new admission test that removes a difficult execution.

`LRFetchClassification` labels each fetch using the current concrete or must
cache and derives the corresponding scheduler delay bits. The actual side
continues to make requests from its concrete cache. Each existing service/cache
run admits these labels, and the must calculation has a deterministic labeled
run. `LRPipelineObserved` combines labeling with computed snapshots in local
transition rules. Its projection and existence theorems preserve the original
finite execution; they do not establish existence of a completing service run
or a schedule consistent with cache-generated delay bits.
`LRObservedCoverage` proves that classified occurrence identities match the
emitted identities and that the selected endpoint is present in each computed
hit list. Its length checks are consequences of local emission and snapshot
expansion, not additional supplied classification evidence.

`lr_fetch_each_retimed_delay_covered` proves the per-occurrence fetch-delay
order from cache containment and the resulting common resource word. A total
miss-count inequality alone would not establish the scheduler's premise.

`LRPipelineObserved.lr_observed_pipeline_timing_sound` composes these results
for a finite ordinary segment. Its premises are the two local observed runs,
operational schedules for their cache-derived delay bits on the issued prefix,
local round emission, a valid endpoint, initial coverage and the LR service
parameters. It derives
whole-word coherence, classification agreement, successful snapshot expansion,
endpoint coverage, the common join operands and the final clock/envelope
bound. No separate resource-equality callback is needed: both schedules use
the same instruction-resource function.

`lr_lru_observed_pipeline_timing_sound` discharges the cache laws with the LRU
model and calculates the outward-rounded charge. Neither theorem has a
producer-correctness, certificate-checking or final-time-bound premise.
`lr_observed_actual_admission` lifts every service/cache run over the derived
events into the observed product; `lr_observed_must_admission` constructs the
must product. Snapshot success is derived for both. These are finite-execution
instrumentation results, not pending-service or schedule-existence theorems.

An instantiated operational witness has three actual cache hits and one
conservatively charged miss. Actual retirement occurs after four rounds;
the calculated retirement requires five rounds and a clock bound of six.
This exercises the composition with different schedules and
request classifications, rather than an identical-state special case.

## Control ownership, completion and continuation

`PipelineControlTasks` defines the metadata projection of the control gate and
flush: Ready slots, pending FI/DI/EX/MEM tasks, and Done tasks with occurrence
identities, snapshots, targets and opaque request-finish/service projections.
A selected pending task suppresses fresh fetches from Ready and Done slots. Flush keeps
the selected task, changes other active tasks to Ready, and preserves every
slot's snapshot value and request-finish projection. The gate separately
rebuilds reusable slots with the current global cache and their retained
request-finish projection. Their inert cache copies need not remain unchanged
across a gated round. Neither statement preserves the whole mutable cost
record; stage advancement may update the computed target and timing metadata.

Snapshot ownership depends on the driver's completion phase. An old Done slot
whose retirement has already synchronized does not own a live snapshot. A
selected Done slot still owns its snapshot until the current synchronization.
`control_owned_lookup` makes this distinction explicit. After flush, only the
selected occurrence retains ownership; the discarded tasks' cache values and
their previously committed accesses have not been erased.

The isolated driver starts after the first selection round's stage, cache/time
updates and flush. It checks selected completion before taking another round.
This is necessary because a Done task alone does not keep the fetch gate active.
`control_driver_stops_done` excludes an extra fetch after completion. From an
isolated selected task, the projected FI/DI/EX/MEM progression takes exactly
4/3/2/1 logical steps and preserves snapshot identity. Its metadata update is
arbitrary, permitting EX/MEM to compute the final PC and stages to change local
finish fields. This rank proves termination of the small stage projection;
it is not a physical-time bound or a constant instruction cost. Redirect uses
the selected Done task's target, with no supplied CFG target argument.

`LRControlSnapshots` discards unselected snapshot ownership while leaving the
current must cache unchanged. Under the oldest-live premise, discarded live
identities are younger. Selected retirement computes the existing snapshot
join and empties the table. It can occur only once, and a subsequent issue is
fresh. The restart and offset lemmas preserve already performed cache effects
and support rebased occurrence identities, including repeated instruction
addresses. The supplied next serial exceeds the formerly live owners; freshness
against every historical retirement still requires the machine's monotone
issue-counter invariant.

`LRControlBoundary.lr_control_task_flush_agrees` derives agreement between the
flushed task projection and the discarded snapshot table from their incoming
agreement. The isolated driver preserves that ownership relation. The boundary
then derives the selected join operand, cache agreement and clock/envelope
coverage. The concrete cache and the entire concrete LR service state are
unchanged by this synchronization. `lr_control_boundary_continuation` starts
the following cache/service run from that retained state; no busy-period prefix
or envelope is reset. All elapsed control rounds precede this zero-time
bookkeeping step and must be accounted for separately.

`lr_control_driver_retirement` composes the selected-task driver and ownership
proof with this synchronization. Its cache agreement and clock/envelope
coverage premises refer to the **end of the elapsed driver rounds**. It does
not derive that coverage from the entry state or stage rank. The LRU boundary
and continuation corollaries discharge the generic cache-operation laws.

These boundary adapters retain explicit incoming ownership, cache and timing
premises. The following timing composition derives control-completion coverage
from the segment entry.

## Elapsed control timing

`PipelineControlTiming` derives the selected phase from an ordinary operational
schedule. For a later control, the preceding retirement leaves it at DI, EX or
MEM; FI is excluded by the issued-prefix and readiness laws. For an initial
control, its first fetch leaves DI on a hit or FI on a miss. The derived prefix
round count plus the selected stage rank is exactly `S (pipeline_retire t b)`.
`pipeline_control_guard_locality` proves that younger schedule entries do not
occur in its issue/decode guards. `pipeline_control_projected_driver` realizes
the count with the ideal flush-before-drain metadata driver.

`LRControlWords` preserves the ordinary prefix through the preceding retirement,
including younger accesses already issued. The initial-control case instead
contains only its own fetch. Expansion discards younger snapshot ownership,
retains the global cache, and computes the selected retirement join. Local
prefix emission establishes successful expansion. Actual and calculated runs
have the same ordered resource events and join operands, with possibly different
numbers of idle rounds. Both total round counts are derived from their schedules.

`LRControlTiming.lr_control_timing_sound` composes these facts with LR service,
cache-derived classifications and coverage at the common segment entry. It
derives cache/clock/envelope coverage at control completion; endpoint coverage
is not a premise. `lr_control_suffix_from_stage` links its idle suffix to the
derived stage rank; `lr_control_driver_suffix` proves that every admitted
projected driver has that count. `lr_lru_control_rounded_timing_sound` discharges the LRU
cache laws and outward rounding. The proof orders total completion rounds,
without assuming that the two suffix lengths are ordered. A Haskell witness
finishes at clocks 8 and 10 even though its suffixes take 2 and 1 rounds;
adding a previously issued younger miss shifts both endpoints to 10 and 12.

The timing theorem assumes finite operational schedules, compatible
cache-derived delay classifications and the prefix observations supplied by
local emission. It does not construct a cache-consistent schedule. Connecting
the ideal drain to Haskell still requires the first selection round's
update-before-flush behavior to realize this projection, together with the
reachable task/resource and instruction invariants. This is a finite semantic
control-timing result, not a whole-source verification.

## Proof boundary

The service/cache product and retiming composition are proved independently
of certificate validation. Completing the whole-machine connection still
requires the admitted program's reachable task states to produce these events,
with their instruction identities, join operands, control boundaries and
completion observations. Arbitrary serialized slot vectors are not implicitly
admitted as reachable pipeline states.

The ordinary scheduler treats immutable resource sets as semantic inputs.
The accepted ISA's resource extraction must still be connected to those sets.
Its timing traces must also use the cache-derived delay bits on the issued
prefix: the observation-existence lemmas do not construct that compatible
schedule or identify it with reachable task transitions.
The local-emission theorem connects round observations to the timestamp word,
including order and completeness. The remaining ordinary task invariant must
relate reachable slots and resource masks to those operational guards and local
clauses. ISA/resource extraction, initial pending ownership and actual stage
updates also require correspondence. Control timing is now derived for the
ideal schedule/flush projection, including different actual/shadow suffix
lengths. Its finite ordinary extensions and cache-compatible classifications
must be connected to reachable source transitions, especially the first
selection update before flush. No Haskell implementation verification is claimed.

The pending-stream argument now proves request completion, connects its work
to the computed partition block, and derives the local service transition and
abstract embedding. The executable ordinary-round extension below now derives
stable request identities, coherent arrival observations, owner FIFO and
sequential clock alignment for its generated finite prefixes. Coherent unique
causal departure observations and pending service remain external model
premises; the full supported machine still needs its corresponding adapter.
The precise correspondence with the paper's maximal-period definition also
remains open. These request-level results do not yet prove whole-machine
termination.

The executable checker, certificate format and producer are unchanged by
this proof development; its source regressions add witnesses without changing
runtime behavior. No fully instantiated verified WCET result is added.

The [audit manifest](../audit/2026-11-01/lr-control-timing/status.json) records
the kernel-checked source snapshot, individual theorem assumptions and the
remaining semantic premises.


## Prefix-native scheduling and structural admission

`PipelineObserved.v` records only actual past issue, decode and retirement
rounds. Its executable round derives the current oldest decode/retirement
obligations and admits at most three live occurrences. An issued younger
instruction can have neither a decode nor a retirement observation. Exact
adapters show that the existing issue/decode guards can be evaluated from
these optional past observations. Strict issue order and the zero/one extra
fetch round imply nondecreasing readiness, excluding younger-ready bypass.
A separate pending-tail invariant rules out overdue decoded work on generated
prefixes; count and phase invariants alone do not imply that property.

`LRPrefixProduct.v` combines this round with the existing snapshot operations.
It reads the current must cache to derive each fetch bit, publishes a fresh
post-access snapshot, then processes any same-round retirement. Support is
exactly the issued-but-unretired interval. A finite product run therefore
exists from the empty ownership table without a supplied compatible future
schedule or an assumed successful expansion. It accounts for one clock round
per step; retirement joins add no extra round. This constructs the calculated
product. Comparing it with admitted actual machine prefixes and replacing the
ordinary-extension premise in the existing total timing theorem remain open.
The list histories used in this proof construction are not part of a claimed
constant-time extracted implementation or a new consumer unfolding pass.

`MachineOwnership.v` supplies executable three-slot structural admission and
its exact `frame_wf` interpretation. It checks unique live identities, image
addresses, freshness bounds and exclusive EX/MEM/WB occupancy. It admits
structurally valid alternatives independently of reachability or producer
origin. Idle slots retain metadata but own no snapshot; Writeback denotes a
new unsynchronized completion. Flushing preserves cache/finish metadata while
removing younger ownership. Rank compression over the finite live support
preserves identity order, addresses, snapshot pairs and reservations. Common
clock translation moves the envelope and task finish fields with the clock,
preserving pending differences. These are frame theorems: full-machine
normalization must also transform external selected IDs, tables and histories.

The source/ISA instance, all-round structural preservation, and correspondence
between the source's first update-before-flush round and isolated projection
are still required. The new structural predicates are not substituted for
those proofs. No verified WCET profile is promoted by this extension.

## Selected control from finite prefixes

`PipelineSelectedPrefix.selected_status_at` reads only observed issue, decode
and retirement events. For the oldest live occurrence, well-formedness and the
separate pending-tail property derive its FI/DI/EX/MEM phase. A gated round
advances that phase exactly once. Younger work may decode in the same round,
but cannot change the selected projection or retire first.
`selected_update_before_isolate` proves equality of the selected scheduling
observation before and after isolation, including its elapsed round.
`selected_prefix_completes_computed` derives the complete local driver with a
rank computed from that observation. No future completion of flushed work or
supplied phase is required. A general admitted prefix can still select FI;
excluding FI for a later control requires the stronger preceding-retirement
boundary conditions of the older complete-schedule theorem.

`LRPrefixControl.lr_selected_round_isolated_observation` combines this result
with the cache operation. Expanding the gated round before discarding younger
snapshot ownership emits the same events and leaves the same global cache and
retained lookups as discarding before expansion. Equality concerns these
observations, not unused idle buffers. The initial-control case is separate:
its sole first issue publishes the post-access cache and saves that same
snapshot before discard. Missing selected snapshots still fail expansion.

`lr_selected_prefix_completion` derives an exact suffix: the computed number of
idle rounds followed by one control synchronization using the selected saved
snapshot. The final ownership table is empty. Previously issued younger
accesses remain in the incoming global cache; the synchronization joins that
cache with the selected snapshot instead of rolling back younger accesses.
`lr_selected_suffix_keeps_history` proves that an actual service/cache run over
this suffix retains the entire LR block and concrete cache, and advances its
clock by the explicit idle-round count. There is no hidden request or history
restart. The rank is a logical-stage count; it supplies neither a uniform
request-response bound nor an ordering of actual/calculated suffix lengths.

These results remove the hypothetical ordinary future from the selected local
driver and publication argument. The older total actual/calculated timing
theorem still needs an adapter from these independently generated finite
prefixes. The concrete three-slot transition, source publication/commit order,
resource masks and initial task correspondence also remain to be established.
They are not premises silently discharged by the scheduling projection.


## Executable ordinary blocking rounds

`MachineRoundCore` introduces one finite three-slot state for the initial
ordinary numeric fragment. It retains architectural registers, occurrence
identity, sequential PC, captured operands/results, each saved cache, the
global exact cache, distinct issue/request counters and the LR service state.
Ready slots and previously retired WB slots remain distinct because fetch
arbitration prefers the latter. Hazards and write destinations come from the
same immutable instruction image used for instruction execution.

Stage decisions read the incoming state. Decode captures current register
values and the occurrence's own PC operand; execute uses those saved operands;
MEM publishes the computed writes and sequential PC. A fresh issue computes
its cache classification and exact access. A miss has one FI follow-up step,
which does not repeat that access; a different reusable slot may issue a new
occurrence in that follow-up round. Fetch/cache publication precedes the
optional same-round retirement observation.

`MachineBlocking` separates beginning a round from waiting for its request.
The waiting state stores only the incoming core. Resume recomputes preparation
from the independent model and that core, then checks the actual departure ID
and arrival lower bound. It cannot accept an annotation-supplied prepared
successor. Publication advances the actual clock to the larger of the next
logical tick and departure time; it advances the other pipeline stages only
once. Pure recomputation does not publish an access twice.

`MachineBlockingSoundness` constructs the request observation stream from the
completed prefix. Initial history is empty; idle rounds preserve it; miss
completion appends exactly the generated request. Positivity, freshness,
arrival ordering, prior completion, FIFO and the virtual service block are
preserved. With coherent uniquely identified causal departures and the stated
pending-service contract, every successful completed round projects to the
LR service semantics. Conversely, successful public begin/resume calls are
covered by the proof relation under those model assumptions. Finite runs then
inherit the existing LR abstract containment theorem without a supplied
compatible schedule. Pending progress derives a real departure by the deadline;
timely observation is a separate explicit trace condition.

`MachineRoundFetch` derives one fetch-or-idle event and at most one zero-time
retirement event from each successful preparation. The exact cache access,
hit/miss classification and saved retirement snapshot are computed by that
round. Composition projects completed rounds into `LRFetchSemantics` and
reuses the coordinated must-cache and joint clock/envelope theorem. The
calculated shadow follows this generated actual word. This does not yet prove
alignment with the separately scheduled abstract pipeline, and its service
charge is for a cache access, not a fixed cost assigned to an instruction.

This does not close the full machine obligation. Current admission checks
representation consistency, operand ranges, immutable instruction identity,
buffered writes, slot occupancy and occurrence uniqueness. Preservation of
these representation checks is proved below; stronger semantic invariants and
connection to the independently justified machine universe remain open.
The core uses byte-address cache keys, whose correspondence with the Haskell
word-address representation still needs an adapter. Control/flush integration,
flags, data memory, loading/CFG, terminal-state semantics and whole actual versus
calculated scheduler timing remain open. No Haskell behavior or verified
consumer profile changes in this milestone.


## Preservation across executable transitions

The ordinary core's existing admission predicate is now preserved by successful
preparation. `MachineRoundValues` derives bounded explicit results from the
supported numeric operations, proves capture and commit preserve register
ranges, and retains each task's immutable identity and checked result buffer.
`MachineRoundStructure` projects the executable three slots to a finite
phase/identity representation. It proves that arbitration never overwrites an
active slot, live IDs stay unique and below the next issue number, and at most
one FI, EX, MEM or retained Done slot remains after simultaneous publication.
The projection is derived from the executable operations, including OldDone
reuse priority, rather than supplied as a schedule premise.

`MachineRoundPreservation` assembles these facts with unchanged preparation-time
service state. Its theorem covers every successful preparation from every
admitted input; no producer origin or reachable-state premise is needed.
`MachineRoundCache` adds preservation of global and active saved-cache ages and
immutable values using the existing cache domain predicate. Public begin/resume
and transition results preserve the combined representation invariant, and
finite admitted executions retain it together with their generated LR history
and service projection.

The pending-service guarantee is not needed merely to preserve representation:
a causal late departure can preserve structure while failing LR timing
admission. It remains required by the timing and completion theorems. Likewise,
cache age/value admission does not establish snapshot provenance, distinct
resident ages or residency cardinality. Representation admission alone does not
establish phase/age ordering or that captured operands came from an appropriate
past decode. Those stronger semantic invariants remain explicit obligations.
At the highest supported occurrence address a successful fetch may leave an
unsupported next address; the next preparation is Unknown, so no universal
progress or source termination claim follows from preservation.

## Finite ordinary programs and completion

`MachineProgram` supplies an independent dense instruction list and an explicit
exit to a separate executable profile. It constructs the lookup image from that
list; an absent entry in an arbitrary parameter image cannot erase an
instruction or declare a source exit. Admission checks ordinary numeric
operations without PC destinations, aligned nonnegative entry, and a supported
exit address. This deliberately excludes a last instruction whose following
exit would be outside the core's supported PC range.

The cursor equates the fetch address with `entry + 4 * nextIssue` and bounds
`nextIssue` by the program length. Totality of numeric evaluation and stage
updates, together with the existing MEM occupancy bound, derives successful
preparation. The cursor is preserved; the only fresh issue consumes one list
entry. Reusable slots have stage rank zero; FI/DI/EX/MEM have ranks 4/3/2/1.
If no instruction is issued and work remains, the actual oldest-DI/dependency
rules force some existing stage to progress. Thus
`5 * remainingInstructions + remainingStageWork` strictly decreases on every
nonterminal preparation. This is a logical termination measure and is never
used as a time charge.

The boundary stops only when the cursor reaches the declared exit and every
slot is reusable. An issued final instruction must still execute and retire;
retained Done is already retired and contributes no pending work. Polling an
Await state returns no transition, not a terminal result. Public-transition
proofs retain an additional phase invariant: Await has a nonterminal core and
an actually recomputable pending request. The external pending-service and
visibility premises then supply a real resume event. A decreasing public rank
also counts the begin-to-await phase change, so an infinite sequence of
successful public steps cannot hide between completed logical rounds.

The environmental service condition is imposed on generated execution prefixes.
It does not require every unreachable annotation to share one impossible
arrival/departure history. Structural admission, preparation and rank decrease
continue to apply to arbitrary admitted cores. These termination modules alone
do not prove sequential source results, full control/data-memory behavior, cache capacity,
operand/snapshot provenance, abstract-scheduler timing correspondence or checked
WCET acceptance. The typed list image has no constant-time lookup claim, and
the profile is not promoted to the Haskell or format-3 consumer.

## Structural interfaces and direct prefix observations

`MachineRoundOrdering` defines phase/age ordering independently of reachability,
proves an executable check equivalent to that predicate, and proves preservation
by successful preparation. It derives oldest-DI selection, discharges older
dependencies from the ordering and identifies MEM retirement as oldest.
`MachineRoundPrefix` projects actual decode guards and retirement events from
the executable updates. A preparation retained in Await has not published those
events; the completed begin/resume adapters respect that distinction.

`MachineRoundOwnership` adds a proof-only retired cursor. Live serials are
exactly the interval from that cursor to `nextIssue`; each emitted retirement
advances its lower endpoint. Fresh issue, survival and retirement at the lower
endpoint follow from the real slot operations. No retired counter is added to
the executable core. The concrete `nextIssue` remains the program cursor and
must not be silently reused as a normalized abstract occurrence name.

`CacheRepresentation` strengthens the concrete exact-LRU universe with unique
ages, a gap-free resident prefix and the capacity bound. Empty caches, hits,
misses and zero capacity are covered. `MachineRoundExactCache` preserves this
predicate for the global cache and each owned saved snapshot through ordinary
preparation and public execution. This is a concrete representation theorem,
not a new may-cache analysis or a restriction to producer-generated states.
Its finite-list admission check currently has quadratic uniqueness work.

`MachineOperandProvenance` derives the local connection between captured reads
and the architectural file after a simultaneous retirement: cleared dependency
checks exclude relevant writes by the retiring task. PC reads keep the
immutable occurrence-address-plus-four rule. `MachineRoundReservations` proves
that successful preparation establishes disjoint EX/MEM dependency sets.
`MachineOperandInvariant` uses that separation to preserve captured source reads
through execution and derive the current-state result at retirement. Irrelevant
captured registers may remain stale. `MachineNumericInvariant` composes these
facts with the owned structural invariant across public transitions and runs.

`MachineProgramOccurrences` checks and preserves source serial/address alignment;
the concrete cursor remains unchanged. `MachineProgramRetirement` combines
alignment, live ownership and operand lifetime: an emitted retirement executes
the source instruction at the retired-prefix cursor and publishes its complete
register result followed by the declared sequential PC. These are explicit
consistency predicates, not requirements that annotations be reachable.

`MachineProgramSequential` composes retirement with an independent sequential
prefix relation. For a completed admitted run from initialization that ends at
the drained exit, the final register file equals the deterministic full numeric
source result. Its retired-prefix relation is proof instrumentation used for
run induction, not a restriction on arbitrary annotation states.
`MachineProgramComposition` now projects every public Boundary/Await prefix to
completed admitted rounds: Begin contributes no completed event; tick and
resume contribute their computed events. Composing this with the maximal-run
termination theorem yields the full numeric sequential result for every
maximal public execution under the explicit service contract. Public-prefix LR
embedding also follows, including nonempty histories, along the actual event
word. This does not establish independent calculated-schedule domination.

`MachineSnapshotProvenance` records exact live ownership in a ghost snapshot
table. Fetch inserts the computed post-access cache; emitted retirement retrieves
its own entry and removes it. Survivors retain the same cache and occurrence.
Await keeps the incoming table, and successful resume publishes the prepared
changes once. A converse lifting theorem constructs this instrumentation for
every actual successful public path, without a supplied compatible schedule.
The initial-path theorem derives causal snapshot provenance. The local
preservation theorem accepts any consistent incoming table, independently of
reachability or producer origin.

`MachineStructuralInvariant` combines representation, ordering and exact-cache
preservation. `MachineClockNormalization` preserves these components, cursor and
elapsed differences under the coordinated LR translation. `MachineProgramInterface`
packages the actual restricted machine with structural laws, scoped service
progress and termination; `SemanticInterfaces` reuses the existing fixed-point
validation theorem with explicit initial/inclusion/successor containment
obligations. These results start the modular plan. Independently evolving
actual/calculated timing, concrete invariant
operations, checked charges and the typed numeric acceptance theorem remain open.

`LRRoundNormalization` transports request ownership and the computed partition,
including endpoint ties. `MachineHistoryNormalization` transports every field
of the full machine request-history invariant. Its explicit source origin is
shifted together with the clock; a zero current clock does not justify replacing
that origin with zero. This extends service-coordinate preservation without
claiming full operational round equivalence under normalization.

The next prefix adapters are `MachineRoundObservations` and
`MachineResidualSeed`. They derive issue capacity, decoded serial intervals,
source-dependent resource guards and residual phase progress from ordinary
machine transitions. The phase seed describes live entry tasks without
assigning them fictitious issue/decode timestamps. A numeric-well-formed MEM
entry with two reusable slots retires before its second younger issue; the
old empty-start canonical schedule requires the opposite event-order fact.
Its theorem is still valid in its original scope.

`MachineResidualSchedule` supplies an executable scheduler over the live phase
inventory. `MachineResidualProjection` proves that actual source-aligned
ordinary runs realize it, with the same issue/decode and retirement events up
to slot permutation. The public-prefix corollary includes an Await endpoint:
beginning an unresolved request creates no fictitious completed round. The
offered fetch and its classification come from the actual source/cache state
before capacity selection. The theorem does not copy the selected issue as an
assumption. Entry pipelines may be nonempty, and no future completion or past
schedule is supplied.

This establishes actual prefix realization. Comparing independently evolving
actual and calculated executions still requires a seeded common-word and
finishing-time argument, coordinated must-cache snapshot inclusion and the
existing LR clock/envelope induction. Equal hit classifications are not an
assumption available for that comparison.

The first seeded scheduling case is now calculated by `MachineResidualStartup`.
For a canonical serial-ordered, admitted entry phase list, it derives the exact
first retirement and preceding fetch word from executable residual steps.
Different future cache choices and younger resource masks do not change that
word. The theorem assumes enough remaining source instructions to fill the
available startup slots. It does not yet construct this canonical seed from
every machine annotation, compare different entry seeds, or prove the recurring
word through subsequent retirements.

`MachineResidualSnapshots` derives source-addressed issue and retirement words
and the success of deterministic must-snapshot expansion over actual finite
preparation prefixes. Entry support is expressed by the live occurrence interval;
it does not require producer origin or reachability. Retiring an occurrence
uses its calculated saved value and removes ownership. Concrete cache/service
runs can be instrumented with those calculated retirement operands because
the concrete retirement operation ignores that payload. This does not equate
concrete and must snapshots or assume identical cache classifications. The
remaining comparison must align corresponding retirements in independently
timed runs, derive their common nonidle word, then apply cache containment and
LR clock/envelope domination.

`MachineClockOperations` additionally proves successful preparation and public
blocking-step correspondence under common-clock translation. Recomputed issue,
decode, cache and architectural effects agree; the pending request arrival and
observed departure shift together. LR results use rational equality, and elapsed
differences are preserved. This extends the earlier history transport with a
local operational result. Full finite-run equivalence and abstract occurrence
renaming remain separate obligations.
