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

`LRFetchSnapshots` computes join operands from that occurrence-tagged word.
Issue saves the post-access must cache; retirement looks up that snapshot,
joins it into the current cache and removes its live identity. Duplicate live
identities and missing or already retired identities produce an unsuccessful
expansion. Inserting idle rounds preserves both successful expansion and
failure. Thus a common tagged word and initial snapshot state yield the same
ordered cache operations, including equal computed join operands. Repeated
instruction addresses are allowed because the table uses occurrence identities.

`lr_fetch_each_retimed_delay_covered` proves the per-occurrence fetch-delay
order from cache containment and the resulting common resource word. A total
miss-count inequality alone would not establish the scheduler's premise.

`LRPipelineTiming.lr_lru_pipeline_rounded_timing_sound` composes these results
for a finite ordinary segment. Each execution separately supplies its
operational schedule, occurrence interpretation, round/event coherence and
agreement of fetch-delay bits with its own cache classifications. From these
premises, the proof derives the common ordered word and join operands, fetch
delay order, retirement-round order and final clock/envelope containment. The
LRU corollary discharges the cache laws and calculates the outward-rounded
charge. It has no producer-correctness or certificate-checking premise.

An instantiated operational witness has three actual cache hits and one
conservatively charged miss. Actual retirement occurs after four rounds;
the calculated retirement requires five rounds and a clock bound of six.
This exercises the composition with different schedules and
request classifications, rather than an identical-state special case.

## Proof boundary

The service/cache product and retiming composition are proved independently
of certificate validation. Completing the whole-machine connection still
requires the admitted program's reachable task states to produce these events,
with their instruction identities, join operands, control boundaries and
completion observations. Arbitrary serialized slot vectors are not implicitly
admitted as reachable pipeline states.

The ordinary scheduler treats immutable resource sets as semantic inputs.
The accepted ISA's resource extraction must still be connected to those sets.
Likewise, the timestamp-sorted word specifies the scheduler's observations;
the proof that actual per-round machine emission realizes that specification
remains an adapter. Permutation of the sorted events alone is not that proof.
The snapshot adapter likewise needs the reachable machine's occurrence
bookkeeping, initial pending snapshots, flushes and renaming to agree with its
table operations. Control synchronization preserves cache/service history,
but this alone does not prove the control-selection gate or its restart timing.

Two LR obligations also remain separate: the precise correspondence between
the computed busy-period partition and the paper's maximal-period definition;
and the pending-service argument that proves completion exists when a request
has not yet finished. A theorem about a finite run with existing completions
does not by itself establish termination.

The executable checker, certificate format and producer are unchanged by
this proof development. No claim of a fully instantiated verified WCET result
is added.

The [audit manifest](../audit/2026-11-01/lr-machine-events/status.json) records
the kernel-checked source snapshot, individual theorem assumptions and the
remaining semantic premises.
