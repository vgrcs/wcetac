# Local pipeline composition under an LR service contract

This argument closes the absolute-finish-envelope obligation identified in
[the LR reassessment](LR_ABSTRACTION_REASSESSMENT.md). It applies to the
supported sequential, blocking fetch model, coordinated must-cache analysis,
and collecting pipeline alternatives. The objective is soundness. It does
not require equality with the architectural-interleaving analysis, a best
whole-program result, or an implementation of the resource arbiter.

The key distinction is between an **actual request response**, its **LR
completion envelope**, and the **calculated pipeline clock**. A fixed charge
at a calculated miss can bound complete execution even when an individual
actual response exceeds that charge. The proof maintains the LR envelope
jointly with a proof-only clock; it never assumes a uniform actual response
bound from concrete blocking alone.

## Contract and declared machine

For one requestor, the supplied LR contract has latency `Theta >= 0`, rate
`rho > 0`, and a positive request-size bound `S`. An instruction-cache service
event represents one request of size `s <= S`, in the same units as the rate.
The current instruction fetch uses one fixed request size. The parameters
remain constant throughout the analyzed execution and are part of its
certificate identity.

Let `a_k`, `f_k`, and `s_k` be the actual arrival, actual finish, and size of
the requestor's `k`th request. Define its LR completion envelope by

\[
 v_0=0,\qquad
 v_k=\Phi(a_k,v_{k-1},s_k)
     =\max(a_k+\Theta,v_{k-1})+s_k/\rho.
\]

The service premise is `f_k <= v_k` for every request in this ordered stream.
The reference semantics admits every causal blocking response history obeying
these finish inequalities. It can consequently overapproximate the histories
of a particular server: the inequalities are the sufficient premise used
here, not a characterization of every scheduler's realizable responses.
They follow from an eligible LR server under the request ordering and
busy-period assumptions of its service theorem. Their establishment
for a chosen scheduler is a premise supplied with the contract; neither
producer nor consumer enumerates the scheduler's competing instruction
streams. The independent local analysis does not require their control-flow
graphs.

The initial service history is empty. Later control transfers and calls do
not empty that history. The declared entry clock is zero; a common translation
of the clock and initial envelope is equivalent.

The machine-side premises are those already used in
[the scheduler derivation](FETCH_TIMING_ARGUMENT.md): three slots, in-order
arbitration, at most one fresh instruction fetch in a logical round, unit
nonservice round progression, the supported instruction/resource effects,
and the declared control-flush protocol. A real miss invokes the service
contract. A hit does not. A missing abstract must guarantee invokes its
conservative service calculation, even when the represented cache would hit.
Issued fetches retain their cache effects when a younger task is flushed.
Other local stage effects do not create additional requests in this model.

In a reference round starting at time `a`, let `a'` denote the next round's
time. If no new request is made, `a' = a+1`. If a new request finishes at `f`,
the blocking rule gives

\[
 a'=\max(a+1,f).
\]

Thus the next round starts after this request finishes. No assumption that
`v <= a` is made for the *actual* stream. Previous service can finish sooner
than its envelope, leaving `v > a` at the next request.

The size bound and rate use exact rational arithmetic in the implementation.
For the integer-cycle pipeline choose

\[
 d=\max\bigl(1,\lceil\Theta+S/\rho\rceil\bigr).
\]

The maximum with one accounts for the ordinary round even when the service
bound is less than a cycle. Rounding is outward. No floating-point comparison
is used to decide this bound. Conversion to the executable clock must retain
the exact integer or produce Unknown on range/representation failure.

## Joint envelope and clock induction

Consider the reference execution's own logical rounds and actual miss
sequence. Define a proof-only clock `U`, initially zero. Advance `U` by one
on a round without a real miss and by `d` on a round with a real miss. This
clock does not change the reference scheduler, its cache, or its request
arrivals. It is not a new analyzer state or a traversal counter.

At the start of every round maintain

\[
 a\le U\quad\text{and}\quad v\le U,
\]

where `v` is the most recent envelope of the actual request stream, or zero
before its first request. Both inequalities hold at initialization.

On a round without a new request, `v` is unchanged and `a'=a+1`, so both
inequalities hold with `U'=U+1`.

On a miss round, monotonicity of `Phi` and nonnegativity of `Theta` give

\[
 \begin{aligned}
 v'&=\Phi(a,v,s)\\
   &\le\Phi(U,U,S)\\
   &=U+\Theta+S/\rho\\
   &\le U+d.
 \end{aligned}
\]

The service premise and `d >= 1` therefore give

\[
 a'=\max(a+1,f)\le\max(U+1,v')\le U+d=U'.
\]

This proves the joint invariant by induction. If `r+1` rounds have completed
and `M(r)` true misses occurred, it yields

\[
 a(r)\le U(r)=r+1+(d-1)M(r).
\]

Crucially, the induction bounds an accumulated clock and the preceding
envelope together. It does **not** infer `f-a <= d`. With `Theta=1`,
`rho=1/2`, and unit requests, the first request can arrive at zero and finish
at one while its envelope is three. A second request arriving at one has
envelope five. Its permitted response can therefore be four, although
`d=3`. This history satisfies the stated finish-inequality interface; the
example does not claim that every eligible scheduler can realize it. The
proof-only clock after those two request rounds is six, which bounds both the
actual clock and the envelope. Thus the finish-inequality premise alone cannot
be replaced by a per-request response assertion.

## Extra abstract misses and the coordinated scheduler

The preceding induction applies to the reference execution's own miss
sequence. We next compare its proof-only clock with the analyzer's calculated
execution, which may introduce extra misses through must-cache abstraction.
These are separate arguments; cache containment is not inferred from a
timing comparison.

Their observations are corresponding instruction completions, rather than
identical stages after corresponding primitive updates. Each execution has
its own logical-round schedule. The
[semantic interface](CALCULATIONAL_PIPELINE_AUDIT.md) gives the resource and
timing interpretations separately and explains their composition at these
boundaries.

The existing scheduler calculation establishes, for every coherent ordinary
segment, the issue/decode/retirement recurrences

\[
 \begin{aligned}
 I_i&=\max(I_{i-1}+1,W_{i-3}+1),\\
 D_i&=\max\bigl(I_i+1+h_i,D_{i-1}+1,
             \{W_j+1:j<i,\ R_j\cap R_i\ne\varnothing\}\bigr),\\
 W_i&=D_i+2.
 \end{aligned}
\]

The first issue is round zero; missing predecessors are omitted. The bit
`h_i` indicates the extra FI completion round. These recurrences depend on
hit/miss handling and canonical reservations, not on the numerical response
duration of a blocking request. Blocking changes the physical duration of
a round, while each coordinate makes only its declared one-round step.

The same calculation establishes a fixed order of issued accesses and
retirement joins, `I0,I1,I2,J0,I3,J1,...`. At an ordinary retirement, both
executions have issued through the same two younger instructions when their
opcodes exist. The same immutable instruction image truncates this prefix
when a word is unavailable. Cache-transformer containment and the extensive
retirement join therefore apply to the same ordered access history. They
give

\[
 h_i^{\mathrm{reference}}\le h_i^{\mathrm{calculated}}.
\]

The max/add recurrence then gives `W_reference <= W_calculated`. At the
compared retirement, the common issued prefix also gives
`M_reference <= M_calculated`. Extra calculated requests need not correspond
to actual requests; they add nonnegative terms to this comparison.

In the calculated state, every new request starts after its preceding
calculated finish envelope. Its service calculation therefore advances the
clock by `d`. This gate follows from its blocking clock update and is checked
at the service boundary. The calculated segment clock is exactly

\[
 A_{\mathrm{entry}}+W_{\mathrm{calculated}}+1
                  +(d-1)M_{\mathrm{calculated}}.
\]

Since `d-1 >= 0`, the joint-envelope bound for the reference retirement is
no greater than this clock whenever its entering proof-only clock is no
greater than `A_entry`. No matching of other cores' events, search over
interleavings, or independent per-response bound is needed.

## Control, state joins, and continued histories

For a control segment the already established fetch gate admits no new fetch
after selection of the in-flight control occurrence. The fixed issued prefix
ends at the same point in both histories, including accesses by younger tasks
that are subsequently flushed. The control instruction retains the same
decode/WB recurrence; younger tasks cannot add a predecessor to its logical
stage guards. Previously issued service history is retained. The next segment
begins with the declared empty-slot availability and checked destination.

The control-timing mechanization derives its phase at selection. For `b > 0`
it is DI, EX or MEM, with remaining ranks 3, 2 or 1; for `b = 0` one initial
fetch leaves rank 3 or 4 according to the cache classification. Prefix rounds
plus that rank equal `W_b+1`. The actual and calculated suffix counts need
not be ordered: whole-segment timing is the comparison used here. A Haskell
witness has boundary clocks 6/9 and final clocks 8/10, giving suffixes 2/1.
Both configurations use the same fixed-service contract; the LR proof itself
still permits actual individual responses longer than its calculated increment.

Carry `U` and the actual LR envelope through this boundary. They are not reset
to the actual endpoint time: the envelope can still be larger than that time.
The inequalities above hold at control completion and supply the induction
hypothesis for the next segment. This proves complete execution domination
by induction over segments. The same reasoning applies when a CFG edge
groups several instructions or when execution revisits an instruction
address: immutable occurrences supply the order, while segmentation is a
proof device rather than a certificate partition.

Collecting union retains local pipeline alternatives together with their
timing properties. Each represented execution selects a covering alternative;
a maximal current clock does not identify its future configuration. The
checker may use a proved domain inclusion, but cannot discard configurations
solely because they currently cost less.

The sufficient `stateIncludedFor` inclusion preserves the exact scheduling,
cache, reservation and pending-task structure while admitting the established
value orders. Initialization and program-derived local closure transport coherent
histories through the supplied annotations; they do not infer reachability
from representation admission. The
[semantic interface](CALCULATIONAL_PIPELINE_AUDIT.md) states the required
transport through numeric widening and normalization. Common clock translation
is valid for LR because

\[
 \Phi(a+\delta,v+\delta,s)=\Phi(a,v,s)+\delta.
\]

For the rounded integer implementation `delta` is an integer, so outward
rounding commutes with that translation as well. This law needs no TDM phase.
Order-preserving occurrence renaming changes names only. Materialization
chooses a nonnegative representative; its offset is not elapsed time or an
additional charge. The proof-only `U` and actual envelope can be translated
along with the same continuous history. They do not require certificate
fields.

## Representation and the certificate theorem

The LR service theorem calculates a bound `b`. The representation function
then embeds that supplied bound in the chosen abstract domain. For a complete
lattice `A`, the thesis's representation construction is

\[
 \alpha(X)=\bigsqcup_{b\in X}\beta(b),\qquad
 \gamma(a)=\{b\mid\beta(b)\sqsubseteq a\}.
\]

This supplies the adjunction and best abstraction for the chosen domain.
The causal envelope argument above supplies the separate numerical
containment needed to interpret those bounds as upper bounds on execution.
Arrival and service history belong to the LR calculation, not to the input
of `beta` a second time. Outward rounding and conservative cache handling
may enlarge the calculated bound. The required transformer condition remains
`alpha . F . gamma <= F#`; equality or whole-analysis completeness is not
needed for this theorem.

For each covered complete execution `tau`, the argument establishes

\[
 \operatorname{time}(\tau)
 \le\operatorname{elapsed}(\text{covering calculated history}).
\]

The existing ledger charges each completed transition at least its elapsed
increment in that same history. Those differences telescope even though
individual increments need not be monotone between two different histories.
Checked local arc costs, independent traversal-count evidence, source/CFG
flow correspondence, and exact LP dual feasibility then give

\[
 \operatorname{time}(\tau)
 \le\operatorname{elapsed}(\text{covering calculated history})
 \le\sum_j q_j
 \le\sum_e C_e n_e
 \le B.
\]

The producer obtains invariants by domain operations and a justified
convergence strategy. The consumer checks initialization and every
program-derived closure obligation against immutable supplied invariants.
Neither convergence nor optimization is repeated by that consumer. Count
evidence supplies finite traversal capacities; invariant stabilization alone
supplies none. The new LR reasoning introduces no loop unfolding or comparison
of every pair of collecting alternatives. Contract validation and rounded
service calculation add only local exact-arithmetic work, with operand bit
lengths accounted for separately from the established sparse certificate
complexity.

## Scope and implementation correspondence

The [Rocq machine-event development](../formal/LR_MACHINE_EVENTS.md) mechanizes
the cache/service product, joint clock/envelope induction, per-occurrence
fetch-delay order and retiming comparison. Its ordinary scheduler derives the
max/add equations and ordered observation prefix. Local issue/retire clauses
now derive the timestamp-sorted word. A live-support invariant proves that
snapshot expansion succeeds and computes every retirement-join operand;
concrete and must cache lookups derive their respective delay-bit lists.
`lr_lru_observed_pipeline_timing_sound` composes these local premises into
clock/envelope containment, discharging cache laws and outward rounding. Its
schedule is restricted to the issued prefix, with unchanged local emissions
and no requirement to classify future fetches.
Projection and admission theorems preserve existing finite runs over the
derived events when adding this bookkeeping. They do not prove that a pending
request completes or that a cache-consistent operational schedule exists.

`PipelineControlTasks` now proves a metadata projection of gating, flushing,
selected completion and redirect. Only the selected pending/Done task keeps
snapshot ownership after flush. An old Done slot from an earlier synchronized
retirement is not an owner. The slot's cache value and prior fetch effects
survive the flush's ownership removal. Gated rounds rebuild inert Ready/Done
copies from the current cache while preserving live ownership. The driver
starts after the first selection round and flush, and stops at selected Done before another
round can issue a fresh fetch; its isolated stage rank counts logical steps
and does not assign an instruction cost.

`LRControlSnapshots` and `LRControlBoundary` compute the selected retirement
join, derive table/slot agreement after flush, and retain the entire concrete
LR service state. The continuation theorem starts from that retained history.
The driver/retirement theorem requires clock/envelope coverage at the end of
the counted control rounds; it does not infer it from the stage rank.
`PipelineControlTiming` now derives the selected phase and the total round
count from the ordinary scheduler. `LRControlWords` preserves the common
resource word through the ordinary prefix, explicitly discards younger
snapshot ownership, and computes selected synchronization. Its admission
lemmas derive successful expansion from local prefix emission.
`LRControlTiming.lr_control_timing_sound` then derives endpoint coverage from
entry coverage, LR service and each schedule's cache-derived classifications.
The LRU corollary discharges the generic cache laws and outward rounding.
No end-of-control coverage premise or ordering of suffix lengths is needed.

This is a finite control-timing theorem for the ideal scheduler/flush
projection. Compatible finite ordinary extensions, prefix observations and
cache-derived classifications remain explicit premises. Reachable ordinary
task/resource invariants, actual stage/ISA correspondence, cache-consistent
schedule existence and the first Haskell selection update before flush remain
open. Pending-service completion and the precise paper maximal-busy-period
connection also remain separate. This semantic work requires no proof of
producer search or optimization. The
[control-timing audit](../audit/2026-11-01/lr-control-timing/status.json) records
the checked development without promoting the executable consumer.

Model v21 maps this argument to the following interfaces:

- [`LRService.mkLRContract`](../src/Analyzer/LRService.hs) admits nonnegative
  exact rational latency and positive exact rational rate. Its private
  constructor preserves those premises. `lrCompletion` implements `Phi`;
  `lrCompletionCeiling` rounds its absolute result outward;
  `lrBlockingCompletion` requires the calculated prior envelope no later than
  its arrival. Unit requests make `lrBlockingDelay` positive, so its ceiling
  already equals the displayed maximum with one.
- [`PipelineModel.sharedAccess`](../src/Analyzer/PipelineModel.hs) applies
  that blocking calculation, checks clock representation, and stores the
  resulting finish and charge. `timeToContext` advances the blocking clock.
  `configuredTimingModel` reads the run's selected service; configuration is
  set before analysis or validation and remains fixed during that run.
- [`TimingModel.clockPeriod`](../src/Analyzer/TimingModel.hs) supplies period
  one for LR and two for the optional TDM comparator.
  [`InvariantState`](../src/Analyzer/InvariantState.hs) exposes
  `normalizeStateFor`, `materializeStateFor`, and `stateIncludedFor`;
  [`OnePass`](../src/Analyzer/OnePass.hs) snapshots the supplied model and
  passes it to these pure operations throughout discovery and local checking.
- [`Serializer`](../src/Analyzer/Serializer.hs) records `certificateService`
  with canonical rational parameters and unit request interpretation. The
  decoder validates that identity, and [`Main.validateFile`](../app/Main.hs)
  and [`ACC.receiverLocal`](../src/Analyzer/ACC.hs) compare it with independent
  consumer inputs. A matching rounded delay does not make two distinct
  contracts interchangeable. Model-v20 evidence requires regeneration.

This is a mathematical induction for the declared model, with executable
correspondence checked separately. `TimingRecurrenceTests` checks the actual
pipeline's round recurrence, fetch prefix, flush behavior and fixed calculated
clock. [`LRCompositionTests`](../tests/LRCompositionTests.hs) exercises histories
permitted by the finish-inequality interface,
including responses larger than `d`, outward rational rounding, conservative
extra misses, and preserved history across boundaries. These finite checks
retain witnesses and detect implementation drift; they do not replace the
quantified induction.

The theorem covers the supplied LR contract and the supported blocking local
pipeline. General overlapping local requests, additional request-producing
stages, shared-data effects outside the admitted value model, changing server
parameters during execution, and arbitrary initial outstanding requests are
extensions requiring new premises or transformers. The optional
phase-dependent TDM comparator has a different whole-pipeline timing
obligation; it is not required for this LR certificate route.

The pending-completion mechanization now includes growing arrival streams
(`LRPendingStreams`). Its finite observations need no global finite catalogue
and give no request a preassigned finishing time. Computed owner-prefix work,
positive sizes and FIFO establish that sufficient completed owner service
includes the selected request. The independent pending-service contract then
yields an actual departure witness by the owner-prefix deadline. `LRPendingWork`
now proves exact equality with the partition block under stable request IDs,
and `LRStreamRecurrence` identifies the deadline with the existing max-plus
recurrence. With coherent departure observations and unique IDs, every observed
matching departure satisfies the local service transition and the existing
abstract-interpretation transformer containment theorem. These are per-request
results: admitted machine events and sequential arrival/clock alignment must
still supply whole-run composition.

The bounded service horizon used for the local transition ends at the already
derived departure. It does not assert that the whole busy period has ended.
The paper's maximal-period correspondence remains separate; this result does
not prove pending service from the paper's completed-period formulation.

The causal control-prefix proof also establishes that the gated drain emits
only its remaining idle rounds and the selected synchronization. It preserves
the entire LR block and previously published cache effects. The source task
transition and the full actual/calculated prefix timing composition remain
open; neither producer correctness nor a per-response bound is substituted for
them. See [the current formal boundary](../formal/LR_EMBEDDING.md#pending-completion-over-growing-streams).


The later executable-round extension supplies sequential clock alignment for
an initial ordinary numeric fragment. Its request history is derived from
successful machine rounds: arrival is the incoming actual clock, prior requests
have completed, and resume retains the entire virtual LR block. A pending
request contains no finish time. The pending-service theorem supplies a real
observed departure before the executable transition is resumed. Coherence,
unique departure identities, causality, timely observation and the independent
pending-service contract are stated explicitly.

`machine_generated_run_embedding` composes these rounds with the existing
clock/envelope concretization and calculated transformer. It needs no supplied
compatible schedule or producer correctness premise. This finite-prefix result
still requires stronger semantic well-formedness, source/cache representation adapters,
control and richer ISA integration, completed-source exits and charge/count/flow
composition before it can establish the requested whole-program acceptance
theorem. Haskell v21 and the extracted component route remain unchanged.


The representation-preservation extension now shows that those successful
rounds also retain the core admission checks and the existing cache age/value
conditions, including active saved snapshots. The combined initial-run theorem
preserves representation, request history and the derived LR service run.
Operational representation preservation does not assume the service bound;
timing and completion still require it. Neither preservation nor the finite-run
embedding establishes source progress, terminal exits, phase/operand provenance
or correspondence of independently scheduled abstract executions.

The finite ordinary-program profile adds explicit completion rather than
inferring it from image exhaustion. Its independently constructed instruction
list has a checked cursor and a drained exit. A natural stage/issue rank proves
finite operational progress; the existing LR pending contract supplies the
actual departure needed for each miss. Public begin/await/resume transitions
retain phase consistency, and only successful transitions count in a run.
The rank's small integers are logical work weights, never instruction costs.
This profile leaves the representation adjunction, packetized-service
assumptions and generated-history timing theorem unchanged. Full source and
architectural correspondence, calculated-scheduler alignment and checked
timing/count/LP composition remain required for WCET certification.
