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
`max(oldClock + 1, actualFinish)`. Its premises concern cumulative service of
the whole owning period and FIFO prefix completion. They do **not** assume
`actualFinish <= Phi`; that inequality is derived by `LRService`.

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
- Connect the new pending-event theorems to machine traces before deriving
  whole-execution termination. `LRPendingEvents` represents departures
  separately and proves that FIFO, positive sizes and sufficient completed
  owner service imply an actual departure witness. The explicit pending-service
  guarantee then gives that witness by the calculated deadline.
  `LRPendingOwnership` computes owner IDs/base from arrivals alone and proves
  prefix-extension stability. Its bridge to the old partition holds for every
  assignment to the old finish field, which is never evidence of completion.
  Machine-derived event coherence, FIFO and catalogue coverage remain open;
  the finite-catalogue theorem is not a whole infinite-machine-trace theorem.
  The independent model now explicitly requires the service guarantee while
  requests remain pending. Its relationship to the paper's completed-period
  service definition remains a separate proof, not an asserted equivalence.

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

The deadline in this extension uses the computed owner's base and its filtered
prefix work. Identifying that work with the existing partition block's work
is a separate recurrence adapter unless explicitly proved. Ordered machine
arrivals, event coherence/FIFO and the admitted service model must also be
connected to the executable machine. The precise maximal-period correspondence
with the paper remains separate: these theorems do not infer pending service
from a completed-period-only definition. No new assumption about the producer
or the optimizer is introduced.

The next work-field adapter is structural: unique request IDs should make the
current period's owner distinct from every closed period's owner. Filtering
the partition catalogue by that owner then retains exactly the current period;
owner annotation preserves request sizes. This is the remaining proof route,
not an additional service premise or an already mechanized equality. Arrival
ordering, FIFO and rate positivity are not needed for this list identity.
