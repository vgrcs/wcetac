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

These are semantic adapters with explicit incoming ownership, cache and timing
premises. They do not prove that arbitrary Haskell task vectors satisfy those
premises, or align differently timed actual and calculated control executions.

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
updates also require correspondence. The control adapters above establish
metadata isolation, ownership, stopping and history-preserving continuation;
the different actual/shadow control-round counts and their alignment with the
ordinary segment comparison remain open. No complete control timing theorem
or Haskell implementation verification is claimed.

Two LR obligations also remain separate: the precise correspondence between
the computed busy-period partition and the paper's maximal-period definition;
and the pending-service argument that proves completion exists when a request
has not yet finished. A theorem about a finite run with existing completions
does not by itself establish termination.

The executable checker, certificate format and producer are unchanged by
this proof development; its source regressions add witnesses without changing
runtime behavior. No fully instantiated verified WCET result is added.

The [audit manifest](../audit/2026-11-01/lr-control-boundary/status.json) records
the kernel-checked source snapshot, individual theorem assumptions and the
remaining semantic premises.
