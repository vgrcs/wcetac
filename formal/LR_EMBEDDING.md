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
