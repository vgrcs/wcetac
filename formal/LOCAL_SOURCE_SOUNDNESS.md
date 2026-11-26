# Local single-core source acceptance

`CfgSourceSoundness.v` exposes the existing local register/control composition at
`cfg_source_diagnostic_bytes limits source model certificate = CfgAccepted bound`.
`limits` is arbitrary. The proof does not require producer success, least
annotations, or separate assumptions of invariant, count or LP validity.

## Interface and guarantees

All public execution results require
`cfg_source_decode_inputs source model = NumericInputDecoded input`. Acceptance
provides a decoded witness through `cfg_source_accepted_refines`; deterministic
decoding identifies it with this input. The certificate is bound to the verified
loaded program image (including exit) and the independent parsed model tokens by
`cfg_source_packet_bound`. This is not raw source-byte identity or a source hash.

`cfg_source_maximal_bound` additionally requires:

- The actual register file belongs to the independent register interval region.
- Actual signed and unsigned flags satisfy their separate `order_flag_gamma`
  regions. The initial zero flag is the input's fixed `cfg_value_zero`.
- `local_pending_service` holds for `cfg_emitted_pending` from
  `cfg_finite_initial input file actualSigned actualUnsigned` at `start`, with
  the independent model's delay and the supplied departure relation.
- A `cfg_running_trace` from that exact initialization to `after, finish` and
  `cfg_finite_maximal` of that endpoint.

It concludes `cfg_finished_at` the decoded source-derived exit and
`finish - start <= bound` over exact rationals. The exit predicate includes
absence of an instruction at the architectural cursor, equality with the declared
exit, a drained pipeline, and fetch-PC equality with that exit.

`cfg_source_no_infinite` retains the same region and service premises, with
`states 0 = cfg_finite_initial ...` and service starting at `clocks 0`. It proves
that there is no sequence satisfying `cfg_running_update` at every natural index.

`cfg_source_accepted_steps` exposes `cfg_source_meaning_steps`: there exist parsed
statements whose sequential source steps correspond to loaded-code steps, and
the loaded image has no instruction at its declared exit. This correspondence
does not construct a pipeline execution.

`CfgSourceTermination.cfg_source_terminates_within_bound` now establishes
finite existence as well. Its premises are public acceptance, matching decoding,
the actual register and signed/unsigned flag memberships, and the same pending
service contract from `cfg_finite_initial ...` at arbitrary `start`. It concludes:

```
exists labels events after finish,
  cfg_running_trace ... initial start labels events after finish /\
  cfg_finite_maximal ... after finish /\
  cfg_finished_at ... decoded_exit after /\
  (finish - start <= bound)%Q.
```

It assumes neither a trace nor its maximality. This is a constructive existential
proof in `Prop`, not an extracted execution scheduler. No choice, excluded-middle
or new existence axiom is used. The earlier universal finite-maximal bound and
no-infinite-sequence theorems remain unchanged; together these results cover
finite maximal runs and exclude infinite modeled running sequences.

## State interpretation and composition

Register intervals describe signed Word32 values, with the established modular
instruction semantics and backward-calculated guards. Independent flag regions
are part of the architectural interpretation. Cache information describes the
existing cache abstraction; collecting pipeline alternatives retain live tasks,
operands, ownership and phases needed for later execution. Initial machine
construction fixes the empty pipeline and cold cache. This interface does not
generalize initialization to warm caches or live tasks.

Fixpoint calculation belongs to the producer. Fixpoint validation checks initial
inclusion and local successor coverage of immutable supplied annotations.
Traversal/count and progress evidence remain separate. Timing charges and exact
flow/LP validation then compose with execution coverage. The wrappers call
`cfg_finite_maximal_bound` and `cfg_finite_no_infinite`, after deriving finite
acceptance from public source acceptance. The existing chain uses initialized
machine invariants (`cfg_initialized_update_progress`), not a claim that every
abstract-row member can execute. The inconsistent buffered-state witness in
`CfgProgressTests` remains valid and unchanged.

Admission is still `cfg_code_supported` / `comparison_round_fetch_supported`:
supported ADD/SUB immediate, CMP and ordering/unconditional branches. BEQ/BNE
support in the separate value tool does not admit them into this timing route.
Calls, memory instructions and LR/multicore extensions are outside this note.
Optional CFG exact-cache preservation lifting remains deferred; existing raw-cache
containment is unchanged. No abstract domain or capacity policy is changed.

## Environment obligation

For the pending requests derived from executable initialized prefixes,
`LocalRoundTiming.local_pending_service` requires nonnegative delay d, every
associated departure satisfying arrival <= finish <= arrival+d, and existence
of a departure for every pending request. Bounding only departures that happen
to occur is insufficient. `CfgServiceRealization` connects emitted requests to
this contract; `LocalServiceInterface` packages the same premise, rather than
discharging it for a physical device.

The inspected local route contains no target-specific device/reset refinement
that discharges this premise. It remains an explicit environment obligation,
along with applicability of the cold-cache/empty-pipeline reset. No artificial
departure definition or new hardware assumption is introduced.

## Frozen local loop

The source is `paper/rewrite/examples/countdown/countdown.s`:

```
loop:
  sub r0, r0, #1
  cmp r0, #0
  bgt loop
```

`local.model` declares entry 0, r0=[3,3], r1 through r15=[0,0], zero=false,
signed=Some false, unsigned=Some false, cache capacity 3 and local delay 3/2.
The source-derived exit is 12. `local.cert` is used unchanged. Fresh validation
commands, binary/source hashes and observed outputs are recorded separately in
`audit/2026-11-20/local-source/`; those records distinguish kernel checking,
extraction/rebuild and runtime replay from the theorem exposition.

The fresh source-consumer replay observed:

```
PROFILE=cfg-assembly-local-v3
CHECK_RESULT=Accepted
ACCEPTED_BOUND=34/1
```

The new results retain the existing approved primitive-array/native-integer
logical dependencies recorded in `formal/assumptions.json`. No project axiom or
new semantic assumption is introduced. Extraction and runtime bindings remain
part of the documented executable trust boundary. This interface note does not
revise the fixpoint-calculation-validation v1.2 mathematical baseline.

## Finite-existence construction and dependency map

The gap was finite trace existence, not timing validation. Deterministic
`cfg_prepare` computes the next machine configuration and label, whereas the
relational `local_round_step` allows rational departure-time choices on misses.
The pending-service contract supplies each needed existential completion within
`Prop`. Finite induction consumes these witnesses without selecting an infinite
sequence. The source-step correspondence is not used as a pipeline scheduler.

| Obligation | Exact source/declaration |
| --- | --- |
| Deterministic preparation | `CfgRound.v:114`, `cfg_prepare` |
| Reachable round completion | `CfgServiceRealization.v:62`, `cfg_reachable_update_completes` |
| Initialized nonterminal successor | `CfgMaximalExecution.v:26`, `cfg_initialized_nonterminal_successor` |
| Finite extension with a retirement | `CfgEmptyProgress.v:92`, `cfg_initialized_nonterminal_retirement` |
| All-prefix retirement bound | `CfgProgressAccounting.v:52`, `cfg_checked_progress_bounds_retirement_observations` |
| Finite terminal trace construction | `CfgFiniteExistence.v:26`, `cfg_initialized_finite_terminal` |
| Stop completed trace at first absent instruction | `CfgFiniteExistence.v:10`, `cfg_completed_terminal_running_prefix` |
| Source existence and elapsed bound | `CfgSourceTermination.v:10`, `cfg_source_terminates_within_bound` |
| Universal finite maximal bound | `CfgSourceSoundness.v:10`, `cfg_source_maximal_bound` |
| No infinite running sequence | `CfgSourceSoundness.v:34`, `cfg_source_no_infinite` |

The all-prefix allowance is `Z.to_nat ((cap+1)*upper+cap)`, derived from checked
count/progress evidence. Induction maintains `allowance <= retired + remaining`.
A nonterminal prefix has a finite extension with positive retirements, so the
remaining allowance decreases. At zero, such an extension contradicts the
all-prefix bound. The construction therefore reaches an absent instruction.
Trimming at the first such point gives a running trace; absence rules out a
running successor and thus proves maximality. The unchanged source maximal-bound
theorem then supplies the declared drained exit and the accepted rational bound.
Neither this allowance nor the accepted WCET is assumed to bound pipeline rounds.
No traversal counts control invariant convergence or checker execution.

The independent service investigation found adapters and timing relations, not
an operational local-fetch device with a proved service refinement.
`CfgServiceTiming` transports timing traces; `LocalServiceInterface` transports
the existing pending-service premise. A separate future service model must specify
request admission/identity, queue and processing evolution, completion events,
latency and no-loss/progress rules, and prove the contract for emitted requests.
No such model is invented in this increment. Physical reset and device refinement
remain external; the 34/1 example is a model-conditional bound, not a measurement.

New proof/build and replay records are in
`audit/2026-11-20/local-termination/`. The earlier `local-source/` records describe
the preceding wrapper milestone and are retained unchanged.

## Operational local resource supplement (20 November review follow-up)

The earlier service survey above describes the pre-supplement baseline. The
new `LocalBlockingService.v` specifies the agreed mathematical single-client
resource. It has an idle state, a one-entry request queue and a ready-to-depart
state. Admission records the machine-emitted request identity and arrival;
processing advances time by a fixed nonnegative rational delay; departure
releases the queue. Only idle states can admit a request. Idle time may pass
between transactions, but there is no pending-job waiting/stuttering rule.
This is a timed resource specification, not a verified physical implementation.

`blocking_completion_exact` derives the completion time from these transitions.
`blocking_pending_progress` and `blocking_internal_decreases` prove internal
progress with rank two/one/zero. `blocking_pending_service` proves the existing
service predicate for transaction completions and any set of pending inputs,
independently of certificates. It describes an idle-start transaction, not
concurrent service for the union of alternative CFG histories.

`CfgBlockingService.v` supplies the missing sequential connection:

- Each miss transaction is tied to `cfg_prepare`'s emitted request and its ID.
- The service completes before the round endpoint, which is the maximum of the
  round's unit advance and the actual service completion. Hits require no fetch
  transaction and retain the existing one-unit round advance.
- `cfg_blocking_trace_resource` composes these transactions into a resource
  evolution, idle at each round boundary. There is no overlapping admission.
- `cfg_running_trace_blocking_retime` preserves the entire machine-state and
  observation sequence while constructing fixed-latency clocks. It does not
  claim equality with the clock sequence of every variable-delay local run.

`CfgSourceBlocking.cfg_source_blocking_terminates_within_bound` constructs a
finite operational blocking trace to the same declared drained exit within the
accepted bound. Its premises are byte-checker acceptance, matching decoding,
actual initial register/flag membership and nonnegative model delay. There is
no supplied departure relation or pending-service hypothesis: the operational
resource discharges it. The existing termination construction supplies a finite
machine path; retiming realizes that path in this resource; the existing
universal timing theorem bounds the resulting clock. The bound is therefore
checked after retiming, rather than transferred from the original clock.

`cfg_source_blocking_maximal_bound` also bounds every supplied finite maximal
blocking trace under those premises. `cfg_blocking_maximal_equivalent` proves
that operational and existing local maximality coincide for nonnegative delay;
there is no extra local-maximality assumption on the operational-bound theorem.
`cfg_source_blocking_no_infinite` excludes
infinite sequences of operational blocking updates from the same initialization.
The generic service-based source theorems
remain unchanged. No checker, format, value domain, traversal bound or LP rule
is changed. This supplement covers local register/control only; it does not add
RR/memory constructive existence or physical reset/device correspondence.

Validation for this supplement is recorded separately in
`audit/2026-11-20/review-followup/`. Historical failed-build records remain intact.
