# LR abstract-interpretation embedding

This development establishes an LR semantic result independently of the
certificate consumer. No producer, optimizer, certificate, checker result or
inclusion callback is a premise. The target is soundness under the declared
LR service contract. Equality with an interleaving analysis is not required.

## Representation and calculation

The two stages are explicit:

\[
(a,v,s,\Theta,\rho)\xrightarrow{\Phi}b
\xrightarrow{\beta}\mathord\downarrow b,
\qquad
\Phi(a,v,s)=\max(a+\Theta,v)+s/\rho.
\]

`LRBoundDomain.lr_bound_beta` represents a **supplied rational bound**.
`lr_context_beta` composes that representation with the calculation.
The corresponding alpha/gamma constructions and their factorization are
proved separately. This follows the representation construction in thesis
section 3.4: the representation need not receive request history merely to
represent a bound that has already been calculated.

The numerical semantic domain consists of rational lower sets, ordered by
inclusion. Arbitrary unions and intersections supply the joins and meets.
This is a complete preorder and a complete lattice modulo extensional
equivalence. Principal finite bounds retain their numerical meaning, and
finite joins of such bounds are maxima. Nonprincipal lower sets and top are
semantic elements; finite rational certificate encodings are not claimed to
represent every element. This completion is explicitly chosen here, not
attributed to the printed manuscript.

## Service semantics and retained history

`LRSemantics` defines a local state containing the actual round clock and the
virtual busy-period prefix. Its derived observation is

\[
\operatorname{obs}(s)=(\operatorname{clock}(s),
                       \operatorname{deadline}(\operatorname{prefix}(s))).
\]

Idle advances the clock by one and preserves the prefix. A request extends
the prefix at the current clock, and advances the clock to
`max(oldClock + 1, actualFinish)`. Its premises concern cumulative owner service
on an explicit bounded interval and FIFO prefix completion. The finite-history
adapter supplies the whole owning period's service interval; the streaming
adapter below derives a sufficient local interval ending at the selected
departure. Neither assumes `actualFinish <= Phi` as an input service premise.

The empty-prefix sentinel has zero work and deadline zero. Nonnegative work
is preserved. The virtual deadline update equals the LR recurrence, even
when the actual completion is earlier than its bound. Therefore retaining
the deadline is sufficient for this local recurrence; actual completion
does not overwrite service history.

Each local transition allows a service witness satisfying these premises.
The local relation may admit more combinations of witnesses than one
coherent service stream. This is an overapproximation, not an assertion of
stream equivalence. `LRHistoryEmbedding` derives the local request rule from
the existing positive-size FIFO finite-history model and its service
contract for each computed owning period. Ownership and prefix completion
are obtained from `LRHistory`, not supplied as conclusions by an analyzer.
`LRStreamRecurrence` also derives this local rule from growing arrival and
departure observations. Its pending-service theorem first establishes an
actual departure; it then constructs the local service witness and applies
the existing abstract transformer. This request-level result does not assume
that a finite complete history already exists.

`LRScheduledEmbedding` composes these requests using one fixed complete
history. Each arrival must equal the preceding post-clock plus its natural
number of idle rounds; the first boundary starts at zero. The proof retains
the computed prefix across all boundaries and transports its envelope by
exact rational equivalence. Thus arrivals are connected to the preceding
execution, rather than independently substituted at every request.
`lr_scheduled_computed_bound` bounds both the final actual clock and history
envelope by the calculated run. Its principal-result inclusion is proved,
not assumed. The expanded event sequence is a semantic run description;
it adds no replay or loop unfolding to the consumer.
The schedule's endpoint is the last request's post-clock (or zero for an
empty schedule). A request-free suffix uses the separate generic idle/run
composition theorem; this endpoint is not identified with program completion
until the machine-event correspondence supplies that connection.

## Calculated abstraction

`LRStateDomain` uses lower sets of pairs of rational clock/envelope bounds.
Their pointwise order is

\[
(a,v)\preceq(A,V)\quad\Longleftrightarrow\quad a\le A\ \land\ v\le V.
\]

Join is union of lower sets. Thus collecting alternatives retain their
clock/envelope correlation. Finite lists of principal pairs have a proved
image/collecting correspondence. A larger elapsed clock does not by itself
subsume another pair with a later envelope.

The state representation sends `s` to the principal lower set of `obs(s)`.
`lr_embedding_adjunction` and `lr_embedding_alpha_best` establish its
adjunction and best-abstraction property. This state abstraction is distinct
from `lr_bound_beta`, whose input is simply a supplied numerical bound.

The abstract request operation on a pair is

\[
E'=\Phi(A,V,s),\qquad (A,V)\longmapsto(\max(A+1,E'),E').
\]

The abstract idle operation is `(A,V) -> (A+1,V)`. Both are lifted by image
and downward closure, using domain operations. Their monotonicity, behavior
on finite collecting representations, and initial inclusion are proved.

`LRAbstraction.lr_embedding_transformer_sound` composes the service theorem
and the adjunction:

\[
\alpha_{\mathrm{state}}\circ F_e\circ\gamma_{\mathrm{state}}
\sqsubseteq F_e^\#.
\]

`lr_embedding_initial_run_sound` covers finite sequences of admitted local
events. `lr_embedding_fixpoint_sound` establishes coverage of the collecting
least fixed point by any abstract prefixed point containing initialization.
The concrete and abstract post operators are monotone; reachability is
proved to be the least closed set. Leastness of the supplied invariant is
not required. These theorems perform no invariant convergence or checking.

`lr_embedding_rounded_request` proves the further diagonal abstraction used
by the blocking model. From `a <= U` and `v <= U`, the new pair is bounded by
`(U+d,U+d)`, for `d=max(1,ceil(Theta+upperSize/rho))`. This is a joint
clock/envelope argument. It does not assert that each actual response is at
most `d`, or assign a fixed cost to every instruction.

## Scope and remaining connections

The new theorem establishes the **local LR service embedding**. Its admitted
service relation and chosen semantic domains are visible in its statement
and dependencies. It does not establish the whole-machine WCET theorem.

The remaining connections are:

- Consolidate the existing finite busy-period conditions into the precise
  maximal-interval interpretation used in the cited LR definition.
- Instantiate event generation and history preservation with the supported
  machine's cache/pipeline/control semantics, including coordinated cache
  observations and timing composition. The separate
  [machine-event development](LR_MACHINE_EVENTS.md) now proves the operational
  cache/service product, concrete LRU/must instantiation and comparison of
  differently timed cache-event sequences. It also derives ordinary-segment
  scheduling recurrences and fetch prefixes. Local round emission now derives
  the timestamp observation word; restriction to the issued prefix preserves
  those rounds and avoids any unobserved future classification; live-snapshot
  induction derives successful expansion; cache transitions derive fetch
  labels and delay-bit agreement.
  Their existence lemmas preserve existing finite runs instead of restricting
  them to executions with convenient observations. The control metadata
  projection now proves gating, flush ownership and stop-on-completion;
  snapshot retirement and continuation preserve prior cache effects and the
  whole LR state. The control-timing composition now derives endpoint
  clock/envelope coverage from entry coverage and service, allowing different
  actual/calculated suffix lengths. Its selected phase and total logical
  rounds follow from the operational scheduler. Reachable task/resource-mask
  and ISA integration, cache-consistent schedule existence, and the first
  Haskell selection update before flush remain separate obligations.
- Connect the pending-stream theorems to machine traces before deriving
  whole-execution termination. `LRPendingStreams`, `LRPendingWork`,
  `LRDepartureIdentity` and `LRStreamRecurrence` now connect growing observations
  to an actual departure, the existing recurrence, a local service transition
  and its abstract-interpretation embedding. The computed owner-prefix work
  equals the partition block's work; that equality is no longer an open premise.
  Machine-derived event coherence, FIFO, stable identities and observation
  coverage remain open, as does alignment of each request arrival with the
  preceding post-clock and intervening idle rounds. The service guarantee
  while requests remain pending is explicit. Its relationship to the paper's
  maximal busy-period service definition remains a separate proof.

Absolute clocks in this semantic proof are instruments for establishing
containment. This work does not change the prototype's normalized invariant
representation or require accumulated clocks to stabilize in a producer.
An invariant for unbounded idle prefixes is included as a regression: closure
alone supplies neither a traversal-count bound nor termination.

The executable checker and certificate format are unchanged by this proof
milestone. The same semantic theorems can subsequently justify its local
rules while leaving certificate generation untrusted.

## Proof map

| Obligation | Mechanized result |
|---|---|
| Supplied-bound adjunction and best abstraction | `LRBoundDomain.lr_bound_adjunction`, `lr_bound_alpha_best` |
| Separate calculation and representation | `LRBoundDomain.lr_context_beta_factor`, `lr_context_alpha_factor` |
| Complete collecting pair domain | `LRStateDomain.lr_pair_join_upper/least`, `lr_pair_meet_lower/greatest` |
| State representation adjunction | `LRAbstraction.lr_embedding_adjunction` |
| Derive observation containment from service | `LRSemantics.lr_service_step_observation` |
| Derive local premises from a coherent finite history | `LRHistoryEmbedding.lr_history_request_service_step` |
| Identify filtered owner-prefix work with the computed partition block | `LRPendingWork.lr_stream_selected_owner_requests_is_current`, `lr_stream_selected_block_is_step` |
| Identify departure events across coherent observations | `LRDepartureIdentity.lr_departure_identity`, `lr_departure_chosen_completion_semantics` |
| Derive an existing departure by the max-plus recurrence deadline | `LRStreamRecurrence.lr_stream_pending_recurrence_departure` |
| Derive the local service transition from pending streams | `LRStreamRecurrence.lr_stream_pending_request_step`, `lr_stream_observed_departure_step` |
| Embed the actual observed stream departure in the abstract transformer | `LRStreamRecurrence.lr_stream_observed_embedding` |
| Preserve the computed history envelope | `LRHistoryEmbedding.lr_history_request_after_envelope` |
| Compose an aligned finite history without resetting its envelope | `LRScheduledEmbedding.lr_scheduled_embedding_initial` |
| Bound its actual final clock using the calculated run | `LRScheduledEmbedding.lr_scheduled_computed_bound` |
| Calculated transformer containment | `LRAbstraction.lr_embedding_transformer_sound` |
| Finite composition | `LRAbstraction.lr_embedding_initial_run_sound` |
| Least concrete reachability and abstract invariant coverage | `LRAbstraction.lr_embedding_reachable_least`, `lr_embedding_fixpoint_sound` |
| Collecting finite representation correspondence | `LRAbstraction.lr_abstract_event_collect` |
| Outward-rounded shared clock/envelope bound | `LRAbstraction.lr_embedding_rounded_request` |
| Common clock-origin translation | `LRStateDomain.lr_pair_shift_order`, `lr_pair_request_shift` |
| Derive timestamp observations from local round emission | `PipelineEmission.pipeline_emitted_word_is_completed`, `pipeline_emission_coherent` |
| Restrict observations without classifying future fetches | `PipelineEmissionPrefix.pipeline_emission_restrict`, `pipeline_observed_trace`, `pipeline_completed_word_restrict` |
| Derive successful snapshot expansion | `PipelineSnapshotAdmission.pipeline_emission_snapshots_exist` |
| Derive cache classifications and preserve existing runs | `LRFetchClassification.lr_classified_actual_hits`, `lr_classified_must_hits`, `LRPipelineObserved.lr_observed_actual_exists`, `lr_observed_must_exists` |
| Establish classification occurrence IDs and endpoint coverage | `LRObservedCoverage.lr_observed_actual_ids_match`, `lr_observed_must_ids_match`, `lr_observed_actual_endpoint_covered`, `lr_observed_must_endpoint_covered` |
| Admit local observations without a snapshot-success premise | `LRPipelineObserved.lr_observed_actual_admission`, `lr_observed_must_admission` |
| Compose ordinary local observations into a timing bound | `LRPipelineObserved.lr_observed_pipeline_timing_sound`, `lr_lru_observed_pipeline_timing_sound` |
| Gate fresh fetches and stop at selected completion | `PipelineControlTasks.control_gate_active_no_issue`, `control_driver_stops_done` |
| Isolate selected ownership while retaining cache values and request-finish projections during flush | `PipelineControlTasks.control_flush_unique_layout`, `control_flush_snapshots`, `control_flush_histories`, `control_flush_selected_owned_lookup`, `control_flush_other_owned_lookup` |
| Rebase gated idle slots without changing live snapshot ownership | `PipelineControlTasks.control_gate_active_rebases`, `control_round_owned_lookup`, `control_driver_owned_lookup` |
| Complete the isolated stage projection with mutable target/timing metadata | `PipelineControlTasks.control_flushed_pending_completes`, `control_done_context_redirect` |
| Derive the flush/table correspondence and preserve it during the driver | `LRControlBoundary.lr_control_task_flush_agrees`, `lr_control_driver_tasks_agree` |
| Retire the selected snapshot once and admit fresh issue | `LRControlSnapshots.lr_control_discard_retire`, `lr_control_retirement_once`, `lr_control_restart` |
| Retain LR history through synchronization and continuation | `LRControlBoundary.lr_control_boundary_actual_step`, `lr_control_boundary_admitted`, `lr_control_boundary_continuation` |
| Compose selected completion with boundary validation | `LRControlBoundary.lr_control_driver_retirement` |
| Discharge control-boundary cache laws using LRU | `LRControlBoundary.lr_lru_control_boundary_admitted`, `lr_lru_control_boundary_continuation` |
| Derive the selected control phase and total rounds | `PipelineControlTiming.pipeline_control_later_phase`, `pipeline_control_total_rounds`, `pipeline_control_projected_driver` |
| Derive common control resource events and successful prefix expansion | `LRControlWords.lr_control_expanded_word`, `lr_control_expanded_rounds`, `lr_control_emitted_expand_exists` |
| Derive control endpoint coverage from entry coverage and LR service | `LRControlTiming.lr_control_suffix_from_stage`, `lr_control_driver_suffix`, `lr_control_timing_sound`, `lr_lru_control_rounded_timing_sound` |

These declarations are kernel-checked and included in the build's per-theorem
assumptions report. Their LR proofs use no project axioms and do not depend on
the primitive-array runtime assumptions used by the separate checker modules.
The isolated 4/3/2/1 stage rank counts logical transitions, without assigning
an instruction cost. The boundary-only driver/retirement theorem requires
coverage after those rounds. The separate control-timing theorem derives
that coverage from the segment entry, LR service and compatible operational
schedules; it does not require a bound on each suffix separately. Its ideal
flush-before-drain projection still needs the source correspondence described
in [the machine-event proof boundary](LR_MACHINE_EVENTS.md#proof-boundary).

## Pending completion over growing streams

`LRPendingStreams` replaces the finite global request catalogue with a finite
arrival observation at every rational time. Prefix coherence permits
arbitrarily many later arrivals; request records still contain no finish.
Owner labels are computed by the arrival-only partition and remain stable as
the prefix extends. Service at an observation counts only completed requests
of the computed owner in that observation's catalogue.

The work-to-completion proof uses one finite common observation at the maximum
of the selected arrival time and the service observation. FIFO and positive
sizes imply that enough completed owner work includes completion of the
selected request. Later requests of that owner contribute no service while it
remains pending. Composing this implication with the explicit pending-service
contract yields an actual departure event by the owner-prefix deadline.
Neither a globally finite trace nor a future completion time is assumed.

Additional lemmas derive stable identities, monotone service and rational-time
equivalence. Causal departures, unique IDs and arrival visibility show that
examining a larger prefix does not alter service at an earlier time. Regression
witnesses include a coherent, positive, unique-ID arrival stream that cannot
fit in any finite global catalogue. Even unbounded later arrivals cannot make
an eternally empty departure stream satisfy the pending-service contract.

`LRPendingWork` closes the structural work-field adapter. Stable request IDs
make the current period's owner distinct from every closed period's owner.
Filtering the partition catalogue therefore retains exactly the current
period, and owner annotation preserves every size. The resulting
`lr_stream_selected_block_is_step` is equality of the two block records, not
an added service assumption. Arrival ordering, FIFO and rate positivity are
unnecessary for this list identity.

`LRDepartureIdentity` proves that coherent departure prefixes with unique IDs
contain the same immutable event whenever an ID recurs across observations.
Every completion witness for the selected request therefore has the same
departure time as its already derived event. This supplies the existing
`lr_completion_semantics` predicate without choosing a least rational time or
assuming a future finish. Coherence also makes observations at rationally
equal times agree.

`LRStreamRecurrence` then derives

\[
f_k\leq\max(a_k+\Theta,v_{k-1})+s_k/\rho
\]

for an actual departure event present by that deadline. The theorem requires
nonnegative latency and selected arrival, positive rate and request sizes,
coherent arrival/departure prefixes, stable request IDs, owner FIFO, causal
departures and the explicit pending-service guarantee. Unique departure IDs
are additionally required to connect any observed matching event to the local
service transition and abstract embedding.
Nonnegative arrivals connect the empty partition to the existing zero-deadline
sentinel with base `-Theta` and zero work. Its extension agrees with the
nonempty partition in rational value, including the zero-latency/zero-arrival
case and inclusive virtual-period endpoint ties.

The stream service here counts completed-packet work. This is the existing
packetized convention, not a newly proved interpretation of fluid service.
For example, with arrival zero, size one, rate one and latency one, a sole
departure at time two leaves completed work zero at time `3/2`, whereas the
pending lower curve requires `1/2`. A fluid-service curve may satisfy that
bound while the completed-packet curve does not. The latency of a packetized
contract may already account for serialization or packetization. The earlier
partial-progress treatment in `LRHistory` and its regression witnesses retain
this distinction; connecting either service interpretation to the paper must
justify the chosen parameters rather than equate the curves at unchanged latency.

The departure bound is established before the local service transition is
constructed. Pending service supplies the service curve when completed work
is insufficient; when work is sufficient, that work dominates the curve up
to the derived departure time. Thus `lr_pending_service_completed_horizon`
constructs the bounded interval needed by `lr_service_step`, using the selected
departure as its local endpoint. This is not an identification of that
endpoint with the paper's last completion of a whole maximal busy period.
`lr_stream_observed_embedding` then proves containment for any matching actual
observed departure, using the existing calculated transformer and concretization.

These request-level results are now composed with an executable ordinary
machine fragment. Stable global LR request IDs remain distinct from local
pipeline occurrence indices. `MachineRoundCore` allocates the next request ID
only on a cache miss and computes its arrival from the incoming actual clock.
`MachineBlocking` retains the incoming core while waiting. Resume recomputes
the same preparation, checks the actual departure ID and causal timestamp,
and publishes the new core at `max(oldClock + 1, departureTime)`. No logical
round runs while this request is pending.

`machine_history_wf` is proof instrumentation: positive requests, fresh IDs,
strictly past arrivals, FIFO, completed prior requests and the corresponding
virtual block. It is established initially and preserved by completed idle and
request rounds. Histories are not runtime fields. `MachineRequestTrace` derives
coherent arrival observations, selection and owner FIFO from that invariant.
Thus `machine_generated_run_embedding` composes actual executable rounds with
the existing LR concretization and abstract transformers. It accepts arbitrary
covering entry abstractions; it does not assume a producer-selected invariant
or a separately aligned schedule.

The external departure trace must be coherent, causal for issued requests and
have unique IDs. The explicit owner-prefix pending-service guarantee remains
the independent server contract. Bounded pending progress additionally requires
events to be observable at their own departure timestamp. Prefix coherence
alone permits delayed publication and cannot establish this property. A
regression preserves that distinction; timestamp observation of an actual
departure log supplies visibility directly. The recurrence yields an actual
departure witness before resume, with no preassigned finish field.

The actual clock can remain below the virtual envelope. The machine proofs do
not impose the calculated blocking guard `previousEnvelope <= arrival` on
actual executions. The packetized-service convention and separate paper
maximal-period obligation above are unchanged.

At that stage, the integrated fragment covered finite ordinary numeric prefixes
without PC destinations. Full machine well-formedness preservation, source and cache-key
correspondence, control boundaries, richer ISA operations, terminal progress
and machine-to-checker instantiation remained open. That fragment had no halt constructor
yet; idle ticks after image exhaustion do not establish termination. No
producer or optimizer correctness premise is introduced.


The subsequent representation-preservation proof composes with this service
history without weakening its premises. Successful ordinary preparation,
begin/resume and public transitions retain the core's existing word, identity,
stage and result-buffer admission conditions. A separate age/value predicate
is retained for current and saved caches. Finite initial executions therefore
preserve both these representation conditions and the generated LR history;
service projection and timing still use their original external model contract.
Representation preservation alone does not establish snapshot/operand provenance, complete cache or source
representation, progress at unsupported addresses, or whole-machine termination.

The finite ordinary-program profile subsequently closes a separate progress
obligation. It validates a dense typed program with a supported explicit exit,
drains all live instructions, and combines a decreasing logical-work rank with
the existing pending-service completion theorem. The server condition remains
an external assumption over generated prefixes. Public begin/await/resume
progress additionally preserves phase consistency; unsuccessful polling is not
an execution step or a terminal certificate. This supplies finite completion
for that restricted operational profile without interpreting the rank as time.
The LR adjunction, transformer and packetized-service premises are unchanged.
Paper-service correspondence, actual/abstract scheduler timing, source/CFG
interpretation and the whole certificate acceptance theorem remain open.

## Reusable service and normalization interface

`ServiceInterfaces` now packages the representation adjunction and calculated
transformer containment separately from a pending-service completion interface.
`LRServiceInterface` supplies those obligations from the existing LR embedding
and departure-witness proofs. No checker result is needed to instantiate it;
neither best abstraction nor a finite execution trace replaces pending service.

`LRNormalization` translates the actual clock, virtual busy-period base and
envelope by one common offset. Work and request size are preserved. The initial
zero-work sentinel is translated too; resetting a nonempty envelope to zero
would change the service interpretation. `LRHistoryNormalization` translates
arrival and departure timestamps and observes the old trace at the translated
time. It preserves identities, owner-filtered service, FIFO, causality,
completion and the owner-filtered pending-service inequality. Transport of the
complete machine pending-contract predicate is still separate. Historical timestamps
may become negative when the new origin is the current boundary.

The normalized LR run theorem transports entry coverage and bounds the original
clock relative to that origin. `LRRoundNormalization` additionally proves that
the arrival partition commutes with translation and retains owner identities.
Its origin-aware active block agrees with the original history relation at
origin zero. After translation, the empty sentinel retains the translated
origin rather than silently restarting the service history.

`MachineHistoryNormalization` transports all fields of the machine history
invariant, including freshness, past arrivals and completed prior requests.
Machine field-preservation adapters retain the source cursor and elapsed
differences. These are service/history and coordinate results, not yet a
bisimulation of complete machine rounds or an occurrence-renaming theorem.
The paper's maximal-period correspondence and its packetized-service hypotheses
remain separate obligations.

## Delivered service units (2026-11-15)

`LRUnitService` separates delivered work from completed-request accounting.
`delivered r t` can be strictly between zero and the request size; the sum of
these credits is the service of an owner-period catalogue at time `t`.
The catalogue may include younger requests beyond the selected prefix.

`unit_prefix_threshold` proves, from bounded per-request credits and FIFO,
that service at least equal to the selected prefix's total size forces the
selected request to be fully served. If it were unfinished, FIFO would force
all younger credits to zero and the preceding credits could not exceed their
sizes, contradicting the threshold. No completion time is an input.

`unit_lr_completion` combines this fact with the existing pending LR service
contract. The operational rule that full service produces a departure then
yields an actual departure witness by `base + theta + prefixWork/rho`.
`unit_lr_recurrence` rewrites that deadline, using the existing busy-block
extension theorem, into `max(arrival + theta, previousDeadline) + size/rho`.
The previous deadline is calculated history, not the previous actual finish.
All project theorem assumptions remain explicit parameters; these theorems
are closed under the global context.

The regressions admit partial service before completion, derive a departure
without a preassigned finish field, and exhibit why younger out-of-order
service cannot justify completion of an earlier request.

**Boundary:** this is a generic service-unit-to-completion theorem under an
explicit pending-service contract, not yet a derivation of that contract from
Akesson's Definitions 9–10. The catalogue must represent the selected owning
period, and the operational full-service/departure law must be established
for the machine. The new module does not establish arrival readiness,
maximal busy-period ownership, discrete clock endpoint/rounding conventions,
or equivalence between unit service and completed-request service. It does
not change the current local-memory CFG consumer or claim LR integration.

Akesson, Hansson and Goossens, *Composable Resource Sharing Based on
Latency-Rate Servers*, DSD 2009, DOI 10.1109/DSD.2009.167, Definitions 2,
5–6 and 9–10, motivates the distinction. This is an independently written
proof; no external result has been silently assumed as an axiom.

## Discrete paper-boundary audit and continued service

`LRPaperBusyBoundary` transcribes the **interval scope** of Definition 9 and
Equation (1) in Akesson/Hansson/Goossens, DSD 2009, pp. 550–551 (PDF pp. 4–5).
Their interval convention is `w(lo,t) = w(t+1)-w(lo)`. Consequently the busy
condition is `w(t)-w(lo-1) >= rho*(t-lo+1)`, whereas the provided-service
condition uses `D(t+1)-D(lo)`. We interpret the checked lower envelope as a
lower bound on provided service, not as an equality to actual service.

A checked counterexample to deriving completion from this clause **alone**:

- One ready unit request arrives at tick 1: `w(t)=0` before 1, otherwise 1.
- `rho=1`, `theta=2`. Every positive nonempty busy interval is `[1,1]`, so
  this is also the unique maximal interval.
- Schedule its single service unit at tick 4: `D(t)=0` before 5, otherwise 1.
  Service is monotone, advances by at most one unit per cycle, and has first
  completion at 5. There is no FIFO conflict or infinite starvation.
- During `[1,1]`, the required lower envelope is zero, so the literal clause
  holds. The recurrence gives `max(1+2,0)+1=4`, which is violated.

This is NOT a counterexample to the standard full LR contract, nor proof that
an actual LR arbiter violates the published recurrence. It establishes that
the printed interval-only clause cannot, in isolation, discharge our pending
service premise. Extending the service scope is a substantive assumption,
not an algebraic consequence. Earlier LR literature and the cited recurrence
must be consulted for the intended continuation and ownership semantics.

`LRDiscreteService` makes continued service explicit, only at integer ticks
while the selected owner prefix remains unfinished. Its theorem derives
completion by `ceil(max(arrival+theta, previousDeadline)+size/rho)` using the
unit-service FIFO bridge. No rational-time interpolation is assumed, and
rounding is at the final observation; the retained envelope remains exact.
An unrounded rational completion bound requires additional conventions or
proof; it is not silently claimed for this discrete contract. The regression
shows that the delayed paper-boundary witness fails this continued contract.

Still open: identifying the correct published continuation contract, proving
computed-owner/maximal-period correspondence for it, and deriving operational
request readiness and service accounting from the supported machine. The
local-memory CFG consumer is unchanged.

## Foundational continuation and prefix derivation

Stiliadis and Varma, *Latency-Rate Servers: A General Model for Analysis of
Traffic Scheduling Algorithms*, IEEE/ACM TON 6(5), 1998, p. 612, Definition 4,
DOI 10.1109/90.731196, explicitly extends the interval from the busy-period
start through the departure of the last traffic **belonging to that period**.
The interval end is not the arrival-defined busy-period end. Service of other
periods must not be credited to this owner. This is the foundational reason
for retaining continuation in the abstract contract. The prior counterexample
only concerned the abbreviated interval scope, not this full definition.

`LROwnerContinuation.lr_owner_continuation` gives an unfinished-history
formulation: while any owned request is not fully served, the owner's service
must dominate its LR lower envelope. It does not supply a final departure.
`lr_completed_period_owner_continuation` proves a precise finite adapter:
the existing interval service predicate through `lastFinish`, together with
all owned work being complete after that time, implies owner continuation.
This is a one-way correspondence for completed periods, not a proof that a
formula presupposing a finite last departure establishes its existence.

`lr_owner_prefix_pending` derives the service premise for **each prefix**
from this one owner-wide contract. If total owner service is below a prefix's
required work, nonnegative younger credits imply insufficient prefix service.
A finite-list argument supplies an unfinished owned request, so continuation
applies. This derivation does not require FIFO; FIFO is used later to turn
sufficient service into completion of the specific selected request.
`lr_owner_unit_recurrence` composes the result with the checked generic unit
completion theorem. No last-finish witness is a premise of this theorem.

The owner catalogue in this module is finite but may contain younger work;
it is not required to be a completed trace. Applying it to a growing stream
still requires ownership and catalogue-extension correspondence. It must not
be presented as a theorem for arbitrary infinite owner catalogues.

Remaining qualification: the original packet-accounted service, Akesson's
service units, their latency calibration and clock endpoints are distinct
conventions. This module proves the logical interval/prefix bridge for the
chosen service function; it does not equate those conventions or discharge
the maximal-busy-period identification. The explicit pending-history service
assumption is retained, consistent with the agreed independent LR model.

## Rational busy-period right-maximality

`LRBusyMaximality.busy_restart_right_maximal` strengthens the existing busy
*demand* result: given a generated period and a chronological suffix beginning
at a strict restart, no later endpoint can extend its arrival-defined busy
interval. For any proposed later endpoint, a rational point strictly between
the old endpoint and the next arrival has no new work; its rate demand
strictly exceeds the old total work. This is a right-maximality argument,
not a timing/service or completion assumption.

`busy_last_period_right_maximal` handles a final period with no later arrivals.
`busy_endpoint_tie_continues` proves that an arrival exactly at the computed
endpoint extends the same period, rather than introducing a spurious gap.
The regressions cover both integer and fractional endpoint ties, strict gaps,
and right-maximality with arbitrary unused finish fields in the historical
representation. `pending_period_virtual_image` obtains period validity from
the actual pending-request partition using its existing finish-independent
image theorem, so no actual completion is required to construct the groups.

Scope is precise: time is rational, an arrival is counted at its timestamp,
and demand includes the period and its given suffix. The restart condition
and suffix order remain premises of the local maximality theorem. A global
partition theorem must still establish the adjacent-period boundaries and
left-boundary/ownership uniqueness, then relate those rational boundaries to
the chosen published discrete-time convention. This module does not claim
that those remaining correspondence obligations are discharged.

## Whole-partition separation and maximality

`LRPartitionSeparation` removes the locally supplied restart-gap premise from
the preceding milestone. An invariant of the actual partition fold proves
that every earlier group's virtual end is strictly before every later group's
base (`computed_partition_separated`). The proof covers extension of the
current group as well as closing it and starting a new group. Only positive
sizes and rate are needed for separation; actual finishing times are unused.
The pending-request partition inherits this result through the existing image
adapter (`pending_partition_separated`).

With chronological arrivals, `computed_partition_right_maximal` now proves
right-maximality for **every** generated period against its own requests and
all later groups, obtaining the next-arrival gap from the partition itself.
`computed_period_ranges_disjoint` also proves that no time belongs to two
distinct generated groups' closed virtual intervals. This rules out ambiguous
interval membership among these computed groups; it is not an assertion that
request identifiers are unique without the separate stable-ID premise.

Regressions cover a three-group partition, a nonadjacent strict gap,
disjoint ranges and endpoint ties in the pending-request partition.
These results supersede the preceding section's open adjacent-period-gap
obligation. Still open are identification/uniqueness of the published left
boundaries against full arrival-interval demand, the discrete paper index
translation, service-unit/latency calibration, and the growing-stream adapter.

## Full-trace interval demand and exact ownership

`LRIntervalDemand` defines arrival-interval demand by filtering the **full**
finite request trace at a proposed lower time bound, then accumulating requests
that have arrived by the observation time. Both arrival endpoints are inclusive
in this rational-time convention.

`computed_partition_full_trace_cutoff` proves that filtering from a computed
period's base gives exactly that group's requests followed by all later groups.
Every earlier group's arrivals are strictly before the base, by proved
partition separation and request arrival ranges. Thus old work cannot be
credited to a later owner, even if its service completion was delayed.

`computed_partition_exact_interval_owner` further filters at the computed end
and proves equality with the owning group's request **list**, preserving order
and multiplicity. This is stronger than a set-membership statement.
`computed_partition_full_trace_right_maximal` now states the arrival-demand
right-maximality theorem against the full trace's interval demand, removing
the previous need to express demand using an already selected suffix.

Tests select the middle group of a three-group trace, check its full-trace
right-maximality, distinguish prior work from owner work, include an arrival
exactly at the lower endpoint, and exclude arrivals in an open gap.

This closes the full-trace cutoff/owner-selection correspondence for each
computed interval. It does not yet prove that no arbitrary earlier starting
time can generate a busy interval containing this group. That stronger
left-maximality theorem and the translation from inclusive rational intervals
to the published discrete indices remain outstanding. No service, completion,
producer or checker premise was introduced.

## Finite rational maximal-period service theorem

`LRLeftMaximality` completes the previously open earlier-left-endpoint argument
for the declared finite rational convention. Its key lemma,
`virtual_period_remaining_work`, proves that shifting a starting point inside
a computed period cannot push the virtual endpoint later: the work excluded
before that new start compensates for the shift. A separated-chain induction
then handles starts before the first group, inside earlier groups, and inside
gaps. It produces a demand-deficit witness before the selected group's base.

`computed_partition_maximal_interval` combines this left-failure theorem with
full-trace right-maximality. A generated interval satisfies the rate-busy
condition, and any containing interval satisfying that condition has the same
endpoints (up to rational equality). This establishes maximality, not a claim
that every possible empty/degenerate maximal interval denotes a request group.

`LRMaximalService.maximal_service_request_recurrence` now proves the requested
request bound from a resource contract stated over maximal arrival intervals:

```
exists f, departure r f /\
  f <= max(arrival(r) + theta, envelope(before)) + size(r)/rho
```

The proof derives the computed group's maximality and exact interval owner,
then obtains period-wide continuation from the resource contract, derives
prefix service, derives a departure through FIFO service accounting, and
rewrites the prefix deadline using the existing envelope recurrence. It needs
neither supplied owner indices nor an assumed finite last departure. The
historical request representation's finish field is never used as an actual
completion witness or bound.

The external premises remain explicit: positive rate and sizes, chronological
finite arrivals, nonnegative latency/selected arrival, the maximal-period
pending-service continuation contract, per-owner accounting and FIFO, and an
operational rule connecting fully delivered work to an actual departure.
The contract does NOT follow from the abbreviated busy-interval-only clause
previously refuted; it is the unfinished-history continuation formulation.

This supersedes the earlier open finite rational left-maximality obligation.
It does not establish the discrete Akesson index/latency translation, equality
between packet-completion service and delivered service units, or extension
to arbitrary growing/infinite arrival streams. No machine/checker integration
or physical scheduler proof is claimed. Regression witnesses exercise starts
inside earlier groups and gaps, attempted merging across a gap, attempted
right extension to the next arrival, and equal rational endpoint encodings.

## Inclusive service cycles and owner-wide discrete continuation

`LRDiscreteService.lr_cycle_owner_unit_recurrence` now derives the rounded
request bound from a single owner-wide discrete service contract. For integer
period start `base`, service over inclusive cycles `[base, cycle]` is observed
at boundary `cycle + 1`; its envelope is
`max(0, rho * (cycle - base + 1 - theta))`. The proof translates that index to
`rho * (boundary - base - theta)` exactly. At the initial boundary, where no
cycle has elapsed, accounting nonnegativity discharges the obligation.

The contract continues while any owned request is pending. The proof derives
each selected prefix's pending-service condition from owner accounting, then
uses FIFO and the operational full-service-to-departure rule to obtain a real
departure no later than `ceil(max(arrival + theta, previousEnvelope) + size/rho)`.
No rational-time service assumption or preassigned last departure is used.
The previous envelope remains rational: rounding is applied to the final
observation boundary, not repeatedly inside the recurrence.

Tests distinguish a cycle's start from its completion boundary and show that
the previously constructed delayed literal-clause witness violates this
owner-wide continuation contract. The new theorem and regressions compile,
are independently kernel-checked, and have no global axioms.

This closes the service-cycle index adapter under explicit owner continuation.
It does not yet identify the paper's discrete maximal busy intervals with the
rational partition, derive continuation from its abbreviated busy-only clause,
or identify whole-period owner credits with an undifferentiated global service
counter when earlier owners are also being served. Those remain separate
correspondence obligations; no scheduler or CFG consumer claim is added.

## Computed periods are maximal discrete busy intervals

`LRCycleBusy` establishes the cycle-demand correspondence independently of
service or completion. Integer arrivals make demand constant on each
half-open interval `[tick, tick+1)`. The theorem `cycle_busy_iff_span` proves
that the inclusive discrete busy condition on `[lo, hi]`, with required work
`rho * (tick-lo+1)` at each tick, is equivalent to the rational demand
condition throughout `[lo, hi+1)`. Arrivals at `hi+1` cannot prematurely
contribute work to cycle `hi`.

`computed_period_cycle_maximal` then derives discrete maximality from the
existing left- and right-maximality proofs, with last cycle `floor(end)-1`.
It requires an integral base and at least one full cycle in the period.
`computed_unit_period_cycle_maximal` discharges the latter requirement for
`0 < rho <= 1` and request sizes at least one service unit, matching the
unit-capacity profile without restricting the general rational LR theory.
The finite trace is chronological and its arrivals are integral. A containing
discrete busy interval must have exactly these same integer endpoints.

Regression witnesses include the integral period `[4,5]` giving the single
busy cycle `[4,4]`, an arrival at a previous virtual endpoint extending the
same group, and the fractional virtual endpoint `5/2` giving last cycle `1`.
A later arrival cannot rescue the failed demand condition in an intervening
cycle. Theorems and witnesses compile and pass independent kernel checking;
printed assumptions are closed under the global context. The independent-LR
dependency audit includes the new module.

This closes maximality of generated discrete intervals under these explicit
unit-profile hypotheses. It does not claim a converse enumeration of all
maximal intervals. Still to compose: exact request ownership using these
integer endpoints and the cycle-indexed pending-service contract. In
particular, maximal arrival intervals alone still do not imply service
continuation while requests remain pending. Growing streams and integration
with the machine/checker remain separate work.

## Discrete ownership and service-to-completion composition

`LRCycleOwnership.computed_cycle_exact_owner` proves that filtering the whole
arrival trace between the integer base and `floor(end)-1` produces exactly the
computed group's ordered request list. It preserves multiplicity. The key
new argument is `unit_period_arrival_margin`: each request in a virtual period
arrives at least one cycle before that period's virtual end under size >= 1
and 0 < rho <= 1. Integer arrival times therefore put every owned request
within the discrete interval, including arrivals extending a previous virtual
endpoint. Partition separation excludes all other owners.

`LRCycleMaximalService.cycle_maximal_service_request_recurrence` composes that
ownership result and discrete maximality with owner-wide pending service,
FIFO accounting, the service threshold theorem and the envelope recurrence.
For a selected request in the finite trace it derives an actual departure f:

```
exists f, departure r f /\
  f <= inject_Z (ceiling (max(arrival(r) + theta, envelope(before)) + size(r)/rho))
```

The period base's integrality is derived from its first request. No supplied
owner index, guessed completion, service at fractional times, or finite last
departure is required. The historical finish field is not used as a bound.
Only the observation boundary is rounded; the internal envelope stays
rational. A regression uses stored finish 99 yet derives completion by 4 from
the stated service contract; another derives boundary 3 for a rational 5/2
deadline. Ownership witnesses cover ties, middle groups, fractional endpoints
and duplicate list entries.

External premises are explicit: finite chronological integral arrivals,
request sizes at least one unit, 0 < rho <= 1, nonnegative latency and selected
arrival, continued service while an owned request is pending, per-owner FIFO
accounting, and a full-delivery-to-departure operational law. This does not
infer continuation from the paper's abbreviated busy-interval-only clause.
Nor does it replace owner service with a global service counter that may
include earlier periods. No converse enumeration of all maximal intervals is
needed for this service-to-recurrence implication.

This closes the previously pending discrete ownership/completion composition
for the declared finite unit profile. Compilation, independent kernel checks,
closed-global-context assumption reports and the independent-LR dependency
audit cover the new modules. Growing arrival streams, service-counter
attribution for a particular resource, and machine/checker integration remain
separate obligations; no controller implementation is added.

## Growing streams: per-request completion without a final arrival

`LRGrowingStream` admits a potentially infinite sequence of requests. Its
local-finiteness assumption states that every finite integer observation
boundary has a finite prefix containing all arrivals through that boundary.
This permits endlessly arriving work but excludes infinitely many arrivals
in finite time. Each prefix obeys the previously declared integer-arrival,
chronological, size-at-least-one profile.

`growing_stream_request_completion` proves, for every index k, an actual
departure no later than the ceiling of the LR recurrence computed from the
prefix before k and request k. It chooses a finite observation cut at that
deadline, applies stable ownership and the proved discrete maximal-period
correspondence there, and derives a service threshold for the selected owner
prefix. FIFO prevents younger work from satisfying that threshold while the
selected request remains pending. No final stream length, finite last
completion or completion of the whole workload is assumed.

The causal service premise is deliberately explicit: at an observation
boundary, an arrival cut containing all arrivals through that boundary
receives the owner LR lower bound while owned work remains pending. Delivered
service and departures are functions of the SAME continuing execution for
all cuts. The proof does not run an isolated truncated workload or assume its
service remains valid after adding interference. A cut may contain additional
future arrivals; accounting and FIFO are still required on that same
execution. As before, this causal resource guarantee is not derived from a
busy-interval-only service clause.

`growing_stream_owner_stable` reuses the existing ownership extension theorem:
adding any finite suffix preserves the selected request's owning base and
preceding owner work, while permitting younger requests to extend its period.
The bound itself refers only to the prefix through the selected request.
Request data, including the legacy finish field, remain immutable; the finish
field is never an assumed actual departure or deadline.

Regressions prove local finiteness and the full arrival profile for an infinite
one-request-per-cycle stream, prove its third request's deadline is 5 at
latency 2/rate 1, and instantiate the completion theorem under the explicit
resource premises. They also reject infinitely many simultaneous arrivals
and check a growing busy period. Compilation, independent kernel checking,
closed-global-context assumption inspection and independent-LR dependency
audits cover the new modules.

This establishes per-request completion for the declared locally finite
stream contract, including streams with no final request. It does not assert
termination of an infinite workload. The remaining integration obligations
are relating a resource's delivered-service accounting to this contract and
connecting it to machine/cache/pipeline executions and the consumer; no
controller implementation or physical-hardware claim is introduced.

## Separate round-robin resource instance

`RoundRobinResource` adds the explicitly selected work-conserving resource:
a fixed finite list of distinct clients; one unit per grant; one cycle per
grant; readiness sampled at each cycle's start; no additional time to skip
idle clients. `rr_pick` chooses the first ready client and `rr_step` rotates
the list immediately after that winner. This is not a time-division table:
when competitors are idle, the target can receive service every cycle.

The executable rule preserves the client population and cannot stall when a
listed client is pending. The rank of a pending target either decreases or
it receives a unit. Summing this operational potential proves, for every
continuously backlogged interval of c cycles and g target grants,

```
max(0, (c - (N-1))/N) <= g
```

Thus `rr_backlogged_lr_service` derives the strict service curve with
rho=1/N and theta=N-1 from arbitration rules, instead of assuming that curve.
The two-client specialization is rho=1/2, theta=1, as in the multicore paper.
These are service-cycle units; a different grant duration needs an explicit
clock conversion. Requests spanning multiple units release arbitration
between units, so this is unit-grant, not whole-request nonpreemptive RR.

`rr_serve` models a selected client's FIFO head request. The selected client
remains ready until all its units are granted; other clients' readiness may
change arbitrarily. Its potential proves termination, population preservation
and completion within `(N-1)+N*size` cycles. `rr_request_completion_lr` states
that as theta+size/rho. It requires no external pending-service guarantee,
FIFO assumption or supplied departure: completion is the boundary returned
by the executable resource. The recursion fuel is a proved sufficient bound,
not an unproved assumption or an analyzer unfolding limit.

Tests exercise idle-client skipping, rotation, saturation, changing readiness,
multiple service units and the two-client parameters. Independent kernel and
assumption checks cover the resource and tests; it imports no machine or
analyzer. No analyzer default, controller inside the pipeline, or certificate
format changes.

Scope boundary: this discharges the arbitration service obligation for a
continuously pending client and proves local head-request completion. The
existing growing-stream theorem instead accounts service by arrival-defined
busy-period owner, including transitions between periods and possible older
pending work. Its full resource adapter is not yet proved; strict backlog
service must not simply be relabelled as owner service. Repeated-request FIFO
queue/accounting and busy-period attribution are the remaining bridge, along
with the independent source of locally finite arrivals. The generic LR
contract remains explicit until that bridge is instantiated.

## Repeated FIFO requests and persistent stream completion

`rr_request_tight_completion` strengthens the local progress proof to N*size
cycles. Its measure treats a completed request as finished immediately;
positive remaining work uses `N*(remaining-1)+rank+1`. This avoids charging a
fresh theta on each queued request, which would not establish the LR
recurrence for the sequence.

`RoundRobinFIFO` executes requests in FIFO order. A request becomes eligible
at `max(arrival, previous actual completion)`. During an arrival gap,
`rr_idle` executes the same arbiter for competing clients while the target is
idle. The global clock advances and the rotating client order is preserved
through every idle and active transition. Readiness of competitors remains
an arbitrary function of the global cycle and client identity.

`rr_fifo_completion` derives an actual departure for every finite request and
bounds each departure by the recurrence in `LRArithmetic.lr_finish`, with
rho=1/N and theta=N-1. There is no external service guarantee, assumed
completion, FIFO law or optimizer premise in this theorem: those local
properties follow from the executable resource/FIFO rules. The only initial
bound requirement is that the actual starting clock is covered by the
previous envelope; an empty run uses zero for both.

`rr_fifo_prefix_stable` proves appending requests cannot revise already
computed departures. `rr_fifo_every_stream_request_completes` consequently
provides a compatible operational departure and LR bound for every indexed
request of a potentially infinite FIFO sequence. It computes a finite prefix
for each index; no last request or finite completion of the entire stream is
assumed. This is a causal resource semantics, not a new analyzer/checker
algorithm. No claim about arrival-trace local finiteness or infinite-workload
termination is inferred from this per-index theorem.

This is a DIRECT resource completion adapter, separate from the generic
maximal-busy-owner service route. It proves the needed LR completion inequality
for the selected resource without assuming owner service. It does not prove
that this resource satisfies `lr_stream_pending_service`: that stronger
contract would additionally require the busy-period-owned accounting bridge.
The direct recurrence proof is not presented as a proof of that contract.

Tests cover queued arrivals, state evolution during idle gaps, arbitrary
competitor readiness, prefix stability and an infinite paced stream. In a
two-client saturation witness, arrivals [0,0,10] finish at [2,4,11], within LR
envelopes [3,5,13]; the last finish reflects priority retained through idle
arbitration. All resource/FIFO modules and tests compile and pass independent
kernel checking and closed-global-context assumption inspection. Dependency
audits retain separation from cache, pipeline, CFG and certificate modules.
The machine/consumer adapter remains separate work.

## Unit-owner service from actual round-robin completions

`RoundRobinOwnerService.rr_unit_owner_generic_contract` now instantiates the
existing `lr_cycle_owner_service` interface for an owner's unit requests.
It executes the FIFO resource, obtains actual completion boundaries, and
credits each unit only at its completion. The service sum contains no other
owner's units. Lists preserve multiplicity; completion observations are used
as the generic interface's unit descriptors, not as supplied finish guesses.
They have been derived by the executable resource termination theorem.

The entry conditions are explicit: the initial clock is at most the owner
base, and unit request i arrives no later than base+N*i (zero-based index).
Under those conditions, actual unit i completes by base+N*(i+1). If an owned
unit is pending at integer t, counting the completed units gives
`t <= base + N*delivered + N - 1`. This establishes the owner envelope with
rho=1/N, theta=N-1, including the precise inclusive-cycle boundary conversion.
No pending-service premise or unproved completion premise is used.

`rr_old_owner_finished_before_next` additionally proves that a preceding
owner's actual last completion is before a later base whenever the preceding
virtual endpoint is before that base. Older work is discharged using its
operational deadlines; it is not discarded by changing ownership.

Tests cover endpoint-tied arrivals, rejection of an arrival gap inside the
same owner, exclusion of earlier-owner work, partial owner service, previous
owner completion, and the generic service contract with arbitrary competitors.
The proofs and tests compile, pass independent kernel checking and report no
global assumptions; the independent-LR dependency audit includes the module.

Remaining boundary: this theorem handles unit requests and a supplied owner
arrival list satisfying the stated entry conditions. It does not yet derive
those conditions for every group of the existing `LRHistory` partition, map
completion-unit observations back to that catalogue's stable request IDs, or
instantiate `lr_stream_pending_service` for the full continuing trace. The
owner-service interface is now proved for this admitted owner execution;
the complete partition/stream adapter must not be inferred from that result.
Multi-unit requests need a proved unit-expansion correspondence before using
this particular service-count proof. The previously proved general-size
FIFO completion theorem remains unchanged.

## Computed owner arrival premises and stable request identities

`RoundRobinOwnerArrival.virtual_period_owner_arrivals` derives the arrival
condition by induction on the existing `lr_virtual_busy_period` constructors:
each request arrives by the owner's base plus preceding work divided by rho.
The rational theorem permits arbitrary sizes. `computed_unit_owner_arrivals`
converts it to the natural unit-request arrival condition used by the resource.
No guessed compatible schedule or supplied arrival-bound argument is needed.

`RoundRobinOwnerIdentity` replaces completion-observation descriptors with
stable unique request IDs. The resource's output list is paired with the
input IDs; lookup credits a unit at its actual completion. The proof preserves
the whole service sum and the pending witness. Duplicate IDs are excluded;
missing IDs receive zero credit. No finish time is supplied as evidence.

`rr_partition_unit_owner_contract` combines these results: an owner group in
the computed `LRHistory` partition yields the existing generic cycle-owned
service contract for its stable ID list. Arrival support is now derived from
partition construction. The remaining entry condition `clock <= owner base`
is explicit, as are fixed client membership and ID uniqueness.

Tests include endpoint-tied virtual periods, derived arrival support, distinct
IDs selecting different completions, missing IDs, duplicate-ID exclusion and
an identified contract under arbitrary competitor readiness. Compilation,
independent kernel checking, closed-global-context assumption inspection and
independent-LR dependency checks cover both new modules and their witnesses.

The full objective remains open: connect consecutive owner executions so the
entry-clock condition follows from earlier operational completion and computed
partition gaps; prove lookup/credit preservation in the concatenated full
trace; instantiate the continuing-stream contract. Multi-unit expansion also
needs its operational correspondence. This section supersedes the earlier
claim that owner arrival support and local stable-ID attribution are still
missing, but does not claim the complete resource/stream adapter.

## Consecutive computed owners in one operational execution

`RoundRobinComposition` proves FIFO execution composes by concatenation while
carrying both the actual final clock and rotating client order. For a chain
of owners, actual unit deadlines bound the next entry clock. `RoundRobinPartitionExecution`
derives the chain conditions from the existing computed partition: virtual
membership supplies arrival support, and partition separation supplies the
inter-owner gaps. Starting at clock zero, no separate owner-entry clock
premise remains. `rr_partition_preserves_request_sequence` additionally proves
that flattening the represented owners preserves the original history.

`RoundRobinGlobalCredits` constructs one catalogue pairing globally unique
request IDs with the completions of that same execution. It proves each
owner's local lookup agrees with its lookup in the full catalogue. The sum
for an owner includes exactly its ID list; earlier and later owners cannot
be credited to it. The generic cycle-owned service contract is lifted to
that shared lookup function.

`rr_computed_full_owner_contract` now states the finite unit-profile result:
from the computed partition representation, ordinary client/ID admission and
positive history, it obtains one complete executable FIFO run and the generic
cycle-owned service contract for EVERY computed owner using the SAME global
completion catalogue. No owner arrival or entry-clock bound, service curve,
completion bound or supplied schedule is assumed. Competitor readiness is
still arbitrary, and arbitration continues through idle gaps.

A two-owner regression has arrivals [0,2,7,8], stable IDs [42,7,99,100], and
saturated two-client departures [2,4,8,10]. Tests derive entry conditions from
the actual partition, verify idle arbitration, and distinguish old-owner
credits from the later owner's credits. Compilation, independent kernel
checking, closed-global-context assumption inspection and dependency audits
cover all new modules and tests.

This closes finite unit-profile composition across computed owners and shared
catalogue attribution. Remaining full-objective obligations: connect these
finite catalogues to one continuing stream's delivery function, address the
contract's quantification over arbitrary maximal intervals (not just generated
owners), and prove multi-unit expansion against the existing executable
resource. The generic growing-stream contract is NOT yet claimed instantiated.
Machine/consumer integration remains separate.

## One continuing-stream credit function

`RoundRobinStreamCredits` defines `rr_stream_finish` by executing the finite
prefix ending at the selected stream index. `rr_stream_finish_total` proves
that every index has a completion when the client population is admitted.
`rr_stream_finish_prefix` proves agreement with every longer finite execution;
it applies to arbitrary request sizes and does not assume chronological
arrivals. The executable function therefore needs neither choice nor a
supplied completion schedule. Stream indices provide stable identities.

`rr_computed_stream_owner_contract` transfers the proved finite unit-owner
contract to `rr_stream_credit`, the SAME function for every prefix. Its
hypotheses bind the computed partition and catalogue indices to the selected
stream prefix; catalogue lookup agreement is derived rather than assumed.
The resulting service contract holds at all observation times, including
after the chosen prefix's final arrival. Later stream entries cannot change
prior completion times. The regression theorem quantifies over arbitrary
future requests and competitor readiness, and checks credit before and at
the departure boundary.

This closes the finite-catalogue/continuing-credit consistency obligation for
computed unit owners. It does not yet instantiate `lr_stream_pending_service`:
that interface quantifies over arbitrary maximal intervals, whose correspondence
to the computed owners still needs proving. Multi-unit service accounting also
remains open: completion-only unit credit must not be applied to a multi-unit
request without its operational expansion proof. The stream credit function
is proof infrastructure, not a new consumer execution algorithm or a claimed
linear-time implementation.

## Arbitrary maximal intervals are computed owners

`LRCycleConverse.maximal_cycle_is_computed` closes the converse of the earlier
computed-owner maximality theorem. For positive chronological histories with
integer arrivals, sizes at least one and `0 < rho <= 1`, every maximal discrete
busy interval has a computed owner with the same base, last cycle and exact
ordered request list. The proof does not assume that the interval was generated
by the partition algorithm. It derives an arrival at the first cycle from
positive demand, finds its computed owner using partition coverage, and uses
uniqueness of overlapping maximal intervals. That uniqueness follows from an
explicit integer-boundary demand-splitting lemma and busy-interval union.

`rr_arbitrary_maximal_stream_owner` composes the converse with the executable
RR stream contract. It obtains the selected block and its stable request IDs
for any maximal interval in the encoded prefix, then proves owner service
using the single stream credit function. No service curve, completion bound
or compatible schedule is supplied as a premise. This supersedes the earlier
limitation to generated intervals.

Regressions classify all maximal intervals in a separated-period example
(including an arrival at a virtual endpoint), exercise fractional endpoints,
and instantiate RR service for arbitrary maximal intervals with arbitrary
competitor readiness and future stream entries. New theorems compile and are
independently kernel-checked; assumption inspection reports closed global
contexts. Their explicit profile hypotheses remain part of their statements.

Remaining: multi-unit operational expansion/partial-service accounting, and
packaging the stable stream-index representation into the generic growing-
stream interface (whose existing request representation is a history record).
The full generic resource instance is still not claimed complete. These are
representation and resource-service obligations, not changes to the analyzer
or its fixed-point checking architecture.

## Operational multi-unit request expansion

`RoundRobinUnits` proves execution fuel irrelevance and service composition:
serving sizes `s1` then `s2` with the carried clock/order yields the same result
as serving `s1+s2`. This concerns successful executable `rr_serve` runs, not an
assumed service trace. The existing request-termination theorem supplies the
required successful runs for admitted client populations.

`rr_units_execute` and `rr_units_preserve_success` show that the executable
unit-observation function records precisely the same request completion and
final rotating order as the original multi-unit service. `rr_units_observations`
proves each unit is completed after the entry clock, no later than the request
completion, with the last unit at that completion. `rr_request_unit_expansion`
then proves that replacing a positive-size FIFO request by same-arrival unit
requests preserves the final departure and arbiter order, including arbitration
before its arrival. Global competitor readiness is shared throughout.

Tests include saturated three-unit service with observations [2,4,6], a request
arriving after idle arbitration with observations [6,8,10], and partial credit
at time 2 while the original request remains pending until time 6. Thus the
multi-unit bridge does not mistake completed-request work for delivered work.
Tests also quantify over arbitrary readiness, arrivals and positive size.

Remaining obligations: lift this per-request expansion to whole FIFO histories
and prefixes; prove grouped unit credits provide original-request accounting,
FIFO and owner-service guarantees; compose with the generic growing-stream
representation. The full generic contract is still open. No analyzer scheduler
or consumer execution path is changed by these proof modules.

## Whole-history expansion and original-request accounting

`RoundRobinHistoryUnits.rr_history_unit_expansion` lifts unit expansion to every
successful finite FIFO history of positive-size requests for an admitted client.
The expanded run retains the same final arbiter order. A proved grouped
observation relation retains each original request's size and departure: its
unit group has exactly that size, ends at that departure, and every unit
completes after both entry and arrival and no later than departure. The next
request starts from the carried clock/order. No chronological-arrival premise
is needed for this operational FIFO result.

`RoundRobinUnitAccounting` defines original-request delivered work by summing
its group's actual unit completions. It proves:

- Group credit lies between zero and the original request size.
- FIFO: while a group lacks full credit, every younger group has zero credit.
- Full group credit implies the actual original departure is at or before the
  observation time; no departure is supplied in advance as an assumption.
- Grouping preserves total service exactly, and group lengths match original
  sizes. These are rational-time accounting statements.

The mixed-size regression uses requests [(0,3),(1,2),(10,1)], original
completions [6,10,12], and unit completions [2,4,6,8,10,12]. Its grouped
accounting and FIFO properties follow from the whole-history theorem. Partial
credit is tested before an original request completes.

Remaining: correspondence of original and unit-expanded computed busy-period
owners, then stable original-request identities and growing-stream composition.
The current accounting theorem is over the proved unit groups; it does not
silently identify distinct original requests merely because their arrival and
size agree. The full generic contract remains open pending those adapters.

## Busy-period ownership and service survive unit expansion

`RoundRobinExpansionDemand` embeds natural arrival/size requests in the existing
LR history. `rr_expansion_interval_demand` proves exact rational demand equality
for every interval after replacing each size-s request by s same-arrival units.
Consequently, `rr_expansion_cycle_busy` and `rr_expansion_cycle_maximal` prove
bidirectional preservation of busy and maximal busy intervals. These are
consequences of the existing definitions, without a new partition algorithm
or any scheduler/service assumption.

`rr_expansion_exact_owner` proves ordered owner selection commutes with
expansion: filtering an interval then expanding yields exactly the requests
obtained by expanding then filtering. Multiplicity is preserved, including
distinct occurrences with identical arrival and size. This closes the earlier
busy-period ownership obligation for the natural-size profile.

`rr_group_owner_service` transfers the unit service contract to the original
request groups. A pending group entails a pending unit; total service is
unchanged by grouping. Rate and latency are unchanged. The regression
`grouped_service_from_actual_rr_execution` derives service for sizes two and
one directly from the actual saturated two-client RR run, not from an assumed
service bound. Additional tests cover a new arrival at a virtual endpoint,
interval demand before/at that arrival and duplicate request occurrences.

Remaining: assemble original-request stable identities and continuing-stream
prefixes into the final generic contract. All local ingredients now have
proofs, but that composition is still required; no fully instantiated generic
resource theorem is claimed yet. The latest modules and regression proofs
are independently kernel-checked and have closed global assumption contexts.

## Stable original-request credits on continuing streams

`RoundRobinObservedFIFO` is an executable observation wrapper over the existing
unit expansion. `rr_observed_fifo_from_execution` proves agreement with actual
FIFO departures and grouped observations; `rr_observed_fifo_prefix` proves
later requests cannot revise earlier unit groups. No independent scheduling
rules or supplied observation trace are introduced.

`RoundRobinRequestCredits` defines `rr_request_units` and `rr_request_credit`
using the finite prefix ending at a stable original request index. It proves
agreement with every longer observed prefix, existence and exact size of the
unit group, credit bounds, FIFO between arbitrary request indices, and actual
departure from full credit. These results quantify over arbitrary global
competitor readiness and future request streams with positive integral sizes.
No choice axiom is used; observations are computed by executable functions.

The tests specifically distinguish two requests both having arrival 0 and size
2: their observed units are [2,4] and [6,8], and their credits at time 2 are
respectively one and zero. Other regressions exercise mixed-size grouping and
accounting/FIFO/departure for arbitrary continuing tails.

Remaining is the owner-service transfer to THIS indexed original-request
credit function, followed by the generic growing-stream interface instance.
The earlier owner expansion and grouped service proofs are available, but that
final identification and composition have not yet been proved. The resource
contract is therefore still not reported complete.

## Owner service transported to original request indices

`RoundRobinIndexedOwner.owner_transport_contract` is a generic relational
transport theorem: pointwise size/credit agreement and matching lists preserve
the owner-service contract. `rr_indexed_owner_correspondence` derives that
agreement from actual observed prefixes and in-range indices; it does not take
producer-supplied credit equality on trust. `rr_indexed_owner_service` composes
this with grouped service, using exactly `rr_request_credit` from the continuing
stream accounting/FIFO/departure proofs.

`rr_observed_fifo_expanded` additionally proves that executable observed groups
flatten to the same expanded FIFO execution used by unit-level service proofs.
The regression `indexed_multi_owner_service` obtains the indexed service
contract for requests (0,2),(1,1), with arbitrary competitor readiness and
arbitrary later stream entries. The unit service premise is discharged from
the executable RR theorem in this regression; no service bound is assumed.

The general transport theorem still explicitly takes the unit-owner service
contract as its premise. Remaining composition must derive that contract for
arbitrary maximal owners of arbitrary admitted prefixes, match their unit
observations to the selected original-index groups, and instantiate the generic
growing-stream interface. The worked regression is not claimed to replace that
universal composition theorem. No legacy history finish field has been used as
an assumed actual departure or silently repurposed as request identity.

## Automatic representation of every unit owner

`RoundRobinPartitionEncoding` removes a representation premise from the unit
service composition. It proves that every computed partition of natural unit
arrivals has a block representation, constructs dense occurrence ID ranges,
and proves the resulting request sequence is the original one. The derivation
uses partition coverage and virtual-period first-request/base preservation;
it needs neither a supplied block annotation nor a service assumption.

`rr_automatic_unit_owner_service` now gives service for an arbitrary maximal
interval of an arbitrary chronological natural unit stream prefix. Its inputs
are the fixed admitted client population and the actual arrival prefix. It
derives the partition representation, size consistency, dense IDs and unit
admission facts before applying the proved execution/service theorem. Other
client readiness and later stream entries remain arbitrary.

Regression proofs include empty partitions, repeated arrival occurrences,
separated periods and service for a tied-arrival owner with arbitrary competing
readiness, without supplying any block representation. New modules compile,
pass independent kernel checking, and report closed global assumption contexts.

Remaining universal composition: establish that the automatically derived unit
owner's occurrence list selects exactly the flattened unit observations of the
selected original request indices, then apply indexed service transport and
instantiate the growing-stream interface. The earlier multi-unit regression
alone does not discharge this universal list/identity correspondence. The full
resource instance remains open until that composition is checked.

## Exact occurrence selection across expansion

`RoundRobinObservationSelection.rr_prefix_owner_observations` proves that
filtering the expanded unit observations by an arrival predicate gives exactly
the flattened original groups selected by the corresponding stable prefix
indices. The only size correspondence comes from actual grouped execution.
Order and multiplicity are retained; equal arrival/size values do not merge
occurrences or permit substituting another occurrence's completion.

`rr_selected_component` supplies the generic partition-side bridge: if filtering
an input sequence selects exactly a component, filtering its positionally
paired output sequence selects exactly that output component. Equal component
lengths suffice, and the proof derives exclusion of the surrounding components
from exact input selection rather than assuming it.

`rr_filtered_owner_stream_service` now composes exact selection with indexed
service transport. Its remaining premise is the service contract on the
arrival-filtered unit completions. The next composition must discharge this
premise for arbitrary maximal owners using automatic partition encoding,
computed exact ownership and the generic selected-component theorem, then
connect the result to the generic growing-stream interface. No universal
resource instance is claimed before that discharge.

Regressions include duplicate arrivals, different original sizes, repeated
values within a selected component, and rejection of a substituted completion.
Compilation, independent kernel checks, closed-context assumption inspection
and the independent LR dependency audit cover the new module.

## Universal multi-unit owner service composition

`RoundRobinFiniteOwnerService.rr_finite_maximal_owner_service` discharges the
filtered-unit service premise universally. Starting from a chronological unit
arrival sequence and its executable FIFO run, it derives the partition, finds
the arbitrary maximal owner, splits the actual completion sequence at that
owner, and uses exact input/output selection to obtain its service contract.
No schedule, completion bound or service inequality is assumed.

`RoundRobinMultiOwnerService.rr_original_stream_owner_service` composes this
with expansion, actual grouped observations and stable-index transport. For
EVERY positive chronological natural-size prefix and EVERY maximal busy
interval, it proves `lr_cycle_owner_service` for its selected original request
indices using the ONE `rr_request_credit` function. Rate is `1/N`, latency is
`N-1`. Expanded arrival ordering is derived from the original ordering; no
additional expanded-profile or block representation premise remains. Competing
readiness and future stream entries are arbitrary.

This closes the previously open universal multi-unit owner-service composition.
The regression uses two distinct requests with identical arrival 0 and size 2,
arbitrary competitor readiness and arbitrary continuation; their stable-index
owner contract follows from the universal theorem, and their partial credits
remain distinct. Compilation, independent kernel checking and assumption/
dependency audits cover these results.

Remaining final interface work: adapt this index-based continuing-credit
contract to the legacy `lr_stream_pending_service` formulation, which represents
requests as history records and observes integer boundaries rather than cycle
ends. The index identity must remain explicit so identical arrival/size records
are not conflated. The already proved FIFO, credit bounds and actual-departure
lemmas use the same indexed credit function. No full legacy-interface instance
is yet claimed, and no hardware/analyzer integration is introduced here.

## Completed generic busy-period-owned RR service contract

The standalone requested resource obligation is discharged by
`RoundRobinGenericService.rr_generic_busy_period_owned_service`. For an admitted
fixed finite list of N clients, positive integral sizes and chronological
natural arrivals, it proves the generic pending-service contract with
rho = 1/N and Theta = N-1, using the SAME executable indexed credit function
on the continuing execution. All maximal busy intervals and multi-unit owners
are covered. Other-client readiness is arbitrary. No pending-service bound,
FIFO credit condition, departure implication, block encoding, compatible
schedule or supplied completion bound is assumed.

`rr_generic_service_accounting_departure` packages the resource contract with
credit bounds, FIFO and actual departure from full credit.
`rr_service_and_completion_recurrence` pairs it with the existing executable
FIFO proof of actual completion bounded by the LR recurrence. The latter
reuses the earlier direct RR recurrence derivation; it does not claim a new
generic completion theorem was proved by silently changing its hypotheses.

The generic interface now explicitly retains stream-index request identities:
`LRIndexedStream.lr_indexed_stream_pending_service`. Its demand/maximal-period
projection is unchanged. `lr_cycle_to_boundary_owner` bridges cycle-end
observations to integer boundaries, including the owner's starting boundary.
`lr_indexed_legacy_service_equivalence` proves equivalence to the existing
record-keyed `lr_stream_pending_service` whenever the credit projection is
compatible. That condition is necessary: two distinct requests with identical
arrival/size/history records can have different delivered work at the same
instant. A checked counterexample proves that no record-keyed credit function
can represent those observations. The RR instance retains such requests; it
neither assumes unique arrival/size pairs nor repurposes the legacy finish
field as an identity. The old interface and theorem remain available unchanged.

Model assumptions retained: one grant transfers one unit and consumes one
cycle; ready clients are scanned in rotating order with no extra scan delay;
request units may be interleaved between clients; the target stays ready while
its FIFO head is unfinished; initial clock is zero. This is unit-grant,
work-conserving RR, not whole-request nonpreemptive arbitration. These are the
selected resource's executable semantics, not assumptions that the resource
already satisfies an LR guarantee. Local finiteness of arrivals remains a
workload condition when applying generic growing-stream theorems; a resource
cannot establish it for an arbitrary externally supplied stream.

Completion evidence: all standalone RR modules, the maximal-interval converse,
the indexed generic interface and associated regression modules are rebuilt,
independently kernel-checked and assumption/dependency-audited. The key new
project theorems report closed global contexts (their stated model hypotheses
remain explicit). No admitted project theorem or hidden semantic axiom is
introduced. This closes the standalone resource/owned-service obligation;
analyzer integration, physical-hardware correspondence and a wholesale
migration of legacy record-keyed clients are separate tasks, not claimed here.

Final validation record for this milestone: 40 standalone RR/interface and
regression modules rebuilt from current repository sources and passed one
independent `rocq check` invocation. Source/build byte correspondence passed;
108 printed assumption inspections reported closed global contexts. The scoped
independent-LR dependency audit, five proof-layer policy tests, `git diff
--check`, and `cabal check` passed (the latter with no warnings). Cabal source
globs include all new theory/test files. No extracted consumer behavior changed;
no full Haskell runtime regression claim is made for this proof-only milestone.
The external build retains `round-robin-final-validation.json`, its compile/
kernel log and `round-robin-generic-service-boundary.json`.

Completion audit: the executable RR resource and global-clock FIFO history are
the authoritative semantics; the multi-unit expansion preserves those runs;
maximal owner coverage is universal; exact ordered selection preserves request
occurrences; partial credits, FIFO and departures use one prefix-consistent
index function; the generic boundary contract is instantiated without assumed
service; legacy compatibility and its necessary identity condition are proved;
and actual completions satisfy the established LR recurrence. The separate
workload local-finiteness condition and explicit resource timing/granularity
assumptions remain documented. No pending proof is hidden behind a new axiom,
unique-arrival restriction or a smaller request-size profile.
