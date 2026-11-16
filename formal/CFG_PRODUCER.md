# GLPK-backed CFG certificate production

This development route produces format-3 bound CFG certificates from independent
**typed program and model files**. It reuses the existing OCaml value/potential
producer, the extracted CFG transitions, and GLPK. It is not an assembly parser
or a replacement for the historical Haskell producer. The existing Haskell CLI
and its default profiles remain unchanged.

The producer computes value invariants with the existing threshold strategy,
searches affine potential and progress evidence, and independently stabilizes a
collecting cache/pipeline worklist. Traversal bounds do not control the pipeline
worklist. The operational timing graph is derived from those stabilized
annotations; capacities come from the checked count/progress evidence. GLPK
solves the flow LP and proposes primal/dual witnesses. Neither graph cycles nor
backward source edges are excluded by the LP producer.

GLPK is loaded from the system shared library by the untrusted Python bridge.
It runs simplex followed by exact refinement. Conversion of returned numerical
values is still untrusted: the extracted consumer checks every rational witness
and objective equality exactly. Input coefficients outside the bridge's exact
binary64 integer range produce `Unknown`. A failed proposal is never published
as a valid certificate. Integer rounding is a proposal, not a soundness premise.

## Build and run

Use the pinned opam environment, without modifying the global proof environment.
Given a completed proof build at `BUILD` (the full build command is
`python3 formal/build.py --build-dir BUILD`), run:

```sh
OPAMROOT=/tmp/wcetac-formal-opam opam exec --switch=wcetac -- \
  python3 formal/build_cfg_producer.py BUILD /tmp/wcetac-cfg-production

/tmp/wcetac-cfg-production/wcetac-cfg-producer \
  formal/examples/cfg/increasing.program formal/examples/cfg/zero.model \
  0 /tmp/increasing.cert /tmp/wcetac-cfg-production/cfg_glpk.py

/tmp/wcetac-cfg-production/wcetac-cfg-verify \
  formal/examples/cfg/increasing.program formal/examples/cfg/zero.model \
  /tmp/increasing.cert
```

The producer arguments are `PROGRAM MODEL COUNT_PCS CERTIFICATE GLPK_BRIDGE`.
`COUNT_PCS` selects the architectural instruction visits to bound, as comma-separated
addresses; progress evidence accounts for uncounted control transitions. It is
not a pipeline unfolding limit. The candidate search currently uses the existing
256-candidate affine family. Failure to find a potential returns `Unknown`.

The consumer has only three file arguments: `PROGRAM MODEL CERTIFICATE`.
It does not link the producer, invoke GLPK, or perform invariant convergence.
Exit codes are 0 for acceptance, 1 for invalid evidence, and 2 for unsupported
semantics or exhausted resources. The supported initialized profile uses the
model's explicit 16-register interval region, initial flags, cache capacity and
local memory delay, with an initially empty pipeline and cold cache.

The examples cover ADD/SUB immediate, immediate comparison and signed conditional
branches. Legacy BEQ/BNE encodings are not admitted by this pipeline
profile; the producer does not silently rewrite them. The numeric input files
are the verified `CfgInputWire` format, with explicit addresses and exit location.

## Automated checks

```sh
OPAMROOT=/tmp/wcetac-formal-opam opam exec --switch=wcetac -- \
  python3 formal/test_cfg_producer.py BUILD /tmp/wcetac-cfg-production
```

The test generates fresh certificates and validates them in a separate process
whose `PATH` cannot find external executables. Expected bounds for the supplied
models are 54 (increasing loop), 34 (countdown), and 10 (two instructions).
These are model-specific timing bounds, not instruction constants. It also checks
understated objectives, model mismatch, trailing data, unsuccessful progress
inference, and GLPK on a bounded cyclic flow graph. Reports are written to the
build output directory.

## Remaining boundaries

This completes the standalone producer-to-consumer route for the admitted typed
CFG profile, not broad CLI promotion or the entire CFG soundness plan. Assembly
input integration, convergence/coverage completion audit, the complete regression
gate, and checker cost accounting remain separate obligations. The worklist may
be expensive; no compact-certificate or complete-inference guarantee is made.
The GLPK bridge and all search are outside the trusted consumer. The checker
retains the existing semantic and local-service-progress assumptions.

Checker cost accounting is explicitly deferred until after this producer
milestone. Annotation counts are not a complete operation or bit-complexity bound.

## Independent memory CFG consumer

The memory extension now has a separate extracted consumer. It admits the
supported aligned Word32 LDR/STR forms together with the existing register/control
subset. Calls, byte/multiple accesses, writeback and PC destinations remain
unsupported. Its certificate is format 3/profile 3 with a `-2` input-binding
packet; register-only formats and defaults are unchanged.

After compiling `MemoryPipelineDiagnosticBytes` and its dependencies into `BUILD`:

```sh
OPAMROOT=/tmp/wcetac-formal-opam opam exec --switch=wcetac -- \
  python3 formal/build_memory_consumer.py BUILD /tmp/wcetac-memory-consumer
OPAMROOT=/tmp/wcetac-formal-opam opam exec --switch=wcetac -- \
  python3 formal/test_memory_consumer.py BUILD /tmp/wcetac-memory-consumer/wcetac-memory-verify
/tmp/wcetac-memory-consumer/wcetac-memory-verify PROGRAM MODEL CERTIFICATE
```

The integration test generates fresh untrusted store/load evidence, then runs the
consumer with an empty `PATH`. The demonstrated bound is 15 for that fixture's
model and deliberately coarse flow graph; it is not a per-instruction cost or a
tightness claim. The test generator is not linked into the consumer. General
producer support for this profile remains separate.

Exit status 0 reports `Accepted` with an exact rational bound; status 1 reports
`InvalidEvidence`; status 2 reports `Unknown`. Document and structural-evidence
limits reject further checking, never program executions. Structural size is not
a complete runtime or arithmetic-bit complexity measure. The independent model's
address-enumeration budget can also produce `Unknown`.

`memory_diagnostic_bytes_bound_refines` connects this executable entry to the
bound-packet checker, whose maximal-execution and no-infinite-completed-run
results are `memory_bound_bytes_maximal_bound` and
`memory_bound_bytes_no_infinite`. Pending service remains an explicit assumption.
The OCaml wrapper performs file I/O and printing; exact integer and primitive-array
runtime bindings remain part of the documented extraction boundary. The explicit memory route passes the full Haskell regression suite, fresh
standalone and CLI verification, and register-only GLPK compatibility tests.
It remains an explicit profile; the reference default is unchanged.

The Haskell process adapter exposes this route explicitly:

```sh
WCETAC_MEMORY_KERNEL=/tmp/wcetac-memory-consumer/wcetac-memory-verify \
  wcetac --profile cfg-memory --model-file MODEL --verify CERTIFICATE PROGRAM
```

This profile currently requires supplied evidence (`--verify`); it does not
pretend that the register-only producer generates memory certificates. Reference
LR/TDM flags cannot override the independent model. The adapter requires a unique
matching profile, successful process exit, and exact accepted bound. The
standalone executable also prints these structured fields. Run
`formal/test_memory_cli.py BUILD WCETAC KERNEL` for the full routing regression.

## Optional-service integration: interface milestone

`ServiceTiming` extends the existing service-interface organization with a
model-indexed transition/clock/charge interface and a generic telescoping
bound. It does not supply progress or transformer containment by definition:
those remain separate proved obligations, including the existing
`pending_service_interface` and `service_embedding` laws.

`LocalServiceInterface` instantiates it with exactly `local_round_step` and
`local_round_charge`. Trace embedding and reflection preserve the existing
charge sum; the pending adapter derives a causal completion witness from the
existing local contract. `CfgServiceTiming` connects both current register/control
and memory completed traces to this instance. Certificate formats, numerical
bounds, runtime behavior and default profiles are unchanged.

`LRCalculatedTiming` supplies a separate instance for calculated clock/envelope
pairs. Its charges are calculated clock differences. The existing LR service-run
observation theorem establishes whole-run actual-time coverage, assuming initial
clock alignment and envelope coverage. This does not assert an actual per-request
response bound by each calculated increment. The semantic service-run premise is
not yet derived from CFG machine executions; this is not an LR consumer theorem.

The current Harvard memory profile emits service requests for instruction-fetch
misses. Architectural LDR/STR effects do not currently emit shared data-resource
requests. The first adapter scope preserves that declared behavior; shared data
service requires an explicit extension and must not be silently inferred from
memory-instruction admission.

Remaining integration obligations are request mapping/coherence, indexed stream
completion and history preservation through CFG boundaries, LR normalization and
collecting coverage, real memory/LR production, source frontend composition,
consumer instantiation and checker-operation accounting. The completed standalone
RR service theorem is an independent resource instance, not an analyzer controller.

`MachineServiceEvents` projects requests from prepared executable rounds,
retaining identity/owner/size and supplying the external clock as arrival.
It proves miss/request equivalence, CFG and memory request identity/arrival,
and preservation of service observations by control completion. Global unique
request histories and indexed-stream correspondence are still uninstantiated.
The LR calculated adapter also proves common-clock translation preserves each
calculated charge when both clock and envelope are translated together.

| Obligation | Current status |
| --- | --- |
| Common timing telescope | Proved, model-independent |
| Local pending completion and trace/charge preservation | Interface instantiated |
| Current local CFG and memory trace adapters | Proved; existing acceptance results unchanged |
| LR calculated-run charge coverage and clock translation | Proved from existing service-run semantics |
| Executable request identity/arrival and control preservation | Proved projection; global coherence remains open |
| Indexed pending service to CFG LR execution | Uninstantiated |
| LR collecting invariants and arbitrary-certificate consumer | Uninstantiated |
| RR satisfies generic owned service | Independently proved in the preceding milestone |
| Memory/LR producer, source integration, checker runtime accounting | Remaining work |

Dependency auditing separates semantic assumptions from source imports. Legacy
CFG state/preparation types still transitively import LR structural definitions;
this does not add an LR service premise to local execution theorems. The common
and local timing interfaces have no LR dependency, and the CFG adapters have no
round-robin dependency. No new profile has been exposed at this milestone.

Validation for this interface milestone: all six new proof/test modules compile
and pass independent `rocq check`; all 30 theorem/lemma/example assumption
inspections report closed global contexts. Compiled sources match repository
sources. Three scoped dependency boundaries pass across 132 transitive modules,
as do the five proof-layer policy tests, `cabal check` and whitespace checking.
Regressions cover local trace preservation, fractional service charges,
history-dependent LR charges, idle history preservation, sequential charges and
rejection of a vacuous completion contract. No executable consumer or format was
changed; extraction and full runtime/profile promotion gates remain outstanding.

The agreed first LR profile covers instruction-fetch requests only; current
architectural data-memory semantics are retained. Regressions explicitly check
that store/load completion does not introduce a shared-service request.

`MachineLRExecution` decorates the existing CFG and memory preparation functions
with LR service transitions; it does not introduce new instruction execution or
arbitration rules. Executable publication and control completion preserve the
request counter, advancing it exactly once for a request. Consequently emitted
requests have consecutive identities starting at the incoming request counter,
including across backward edges and repeated source addresses. Arrival times
lie between the entry and exit execution clocks. The LR service-run projection
and calculated timing bound are proved for these decorated traces. Their service
transitions are still premises: deriving their existence from indexed pending
service, and coverage by collecting annotations, remain necessary before consumer
acceptance. No producer-supplied request schedule substitutes for these proofs.

Follow-up validation: all eight optional-service proof/test modules passed
independent kernel checking; all 48 statement inspections report closed global
contexts. The scoped dependency audit covers 133 modules. Source/build comparison,
proof-layer policy tests, package checks and whitespace checks pass. The new
regressions cover unchanged data-service behavior, authoritative arrival clocks,
request-size preservation and control-event preservation. Consumer extraction
and end-to-end LR acceptance are not claimed by this intermediate result.

## Indexed pending completion bridge

`LRIndexedPendingStep` reuses the rational service-unit completion theorem to
obtain an actual departure and an `lr_service_step`. It retains distinct request
indices even for identical payloads. Its explicit contract requires valid LR
parameters, nonnegative work/size, owner-prefix work correspondence, bounded
unit accounting, FIFO, service while the prefix is pending, delivery-to-departure,
unique departure time and causality. Completion and its deadline are conclusions,
not input witnesses. Uniqueness connects the derived witness to every observation
where sufficient prefix work has been delivered.

`MachineLRPending.machine_pending_preparation_realized` connects that result to
one step of the existing executable preparation function and the emitted request.
It preserves architectural/data-memory behavior and the published request identity.
This is conditional local progress, not whole-CFG pending-service realization:
the owner/history premises must still be derived for each represented execution.
No consumer profile is promoted by this theorem.

The earlier RR indexed-stream contract observes integer cycle boundaries and
has an integer-arrival profile. It is not silently treated as a rational-time
contract. The new completion adapter is rational; a clock/granularity adapter is
still required when using the discrete RR instance. In particular its rounded
deadline theorem must not be substituted for the exact rational recurrence
without a proved timing correspondence.

The indexed completion bridge also bounds every permitted selected-request
departure, using uniqueness to relate it to the derived completion witness.
The three new proof/test modules compile and pass independent kernel checking;
all nine statement assumption inspections report closed global contexts. Source
comparison, four scoped dependency boundaries (136 transitive modules), five
policy tests, `cabal check` and whitespace checks pass. Regressions exercise a
valid pending-service completion and exclusion of absent departures despite full
delivered work. No extracted consumer or certificate format changes are claimed.

## Execution-derived history correspondence

`MachineLRHistory.machine_lr_prefix_history` derives the arrival-only history
invariant from executable preparation prefixes and their LR transitions. It
supports any incoming history represented by the service block; the initialized
corollary starts with an empty history. Idle rounds preserve the history, and
request rounds append their externally timestamped request exactly once. No
producer-origin or independently supplied scheduling premise is introduced.

The selected prefix's work equation now follows from that invariant and the
computed virtual busy-period partition (`machine_history_selected_work` and
`machine_emitted_history_work`). Its indexed-work adapter preserves sizes through
request IDs. This discharges the numerical history/block correspondence, not the
external delivered-service/FIFO premises. Busy-period ownership is computed from
the partition, not inferred from the structural request's legacy owner field.

The same traces establish strict arrival order and at least one elapsed time
unit per completed round. The latter is a local elapsed-time lower bound, not a
loop bound or a termination proof, and is not used to control fixed-point
iteration. A global infinite-stream/local-finiteness adapter remains separate.
Past LR transitions remain premises of a completed prefix; the pending-completion
bridge supplies the next transition once its remaining service/accounting
premises hold. Collecting annotation coverage and full consumer instantiation
remain open.

Validation of the history milestone and preceding uncommitted completion bridge:
five proof/test modules pass independent kernel checking; 22 statement assumption
inspections report closed global contexts. Four scoped dependency boundaries
cover 137 transitive modules. Source/build correspondence, five policy tests,
`cabal check` and whitespace checks pass. History regressions cover nonempty entry,
endpoint ties, new busy periods and idle preservation. No extraction/profile
promotion or full runtime regression claim is made by this proof-only milestone.

## Global-to-owner delivered-unit accounting

`LRGlobalAccounting` restricts the resource's accounting and FIFO laws for one
client's complete indexed request stream to each computed busy-period segment.
Partition exactness gives a contiguous history segment; consecutive identities
establish its order. FIFO is about this client's requests, not an ordering of
requests from different clients. These resource laws remain explicit model
assumptions; the analyzer does not infer them from a producer's certificate.

`MachineLROwnerAccounting` combines that restriction with the derived service
history/block invariant. It establishes selected-prefix work, accounting and FIFO
without a supplied per-owner accounting witness. Next-request index extension is
proved for the executable register/control and memory preparations. Request-size
agreement with the external resource's indexed size map remains explicit, as do
pending service, departure coherence and its eventual connection to complete
execution histories. The first LR profile still models instruction-fetch service
only; no data-resource request was added.

Validation: the three accounting proof/test modules compile and pass independent
kernel checking; all 19 statement assumption inspections report closed global
contexts. Five scoped boundaries cover 139 transitive modules. Source/build
comparison, policy tests, `cabal check` and whitespace checks pass. Regressions
retain distinct identities for identical payloads, reject a reversed owner list's
FIFO claim, and exclude reused IDs from fresh append. Consumer execution and
certificate formats remain unchanged.

### Fetch-size correspondence and initialized owner accounting

`MachineLRRequestSizes` derives the size of every emitted request from
`round_core_model_request_size` in executable CFG and memory preparation.
The proof follows publication through control finishing and extends by induction
to completed LR prefixes and their next emitted request. It holds for arbitrary
successful preparations, not only producer-generated states. Data accesses do
not gain shared-service requests.

The initialized instances in `MachineLROwnerAccounting` now derive the busy-period
history, consecutive request identities and size-map correspondence. Their
resource-wide accounting and FIFO premises remain explicit. The resulting
owner-prefix accounting is no longer conditional on supplied history, ordering
or size witnesses for these initialized traces.

This is a service-accounting bridge, not complete LR CFG coverage: past steps
still form a completed LR trace. Pending-service realization, arbitrary admitted
annotation coverage, normalization, producer and consumer integration remain.
No new certificate profile is exposed.

Validation: both profiles compile; wrong emitted size and wrong historical size
regression theorems compile. Eighteen inspected statements are closed under the
global context (with their explicit hypotheses). Five scoped dependency
boundaries cover 140 modules; the dependency-audit tests, cabal check and whitespace
checks pass. Independent kernel checking is recorded in the external build's
request-sizes-kernel.log.

### Pending completion from derived owner accounting

`MachineLRRealization` connects the derived machine-history accounting to the
indexed pending-completion theorem. Owner membership is retained explicitly:
service is credited only to the computed busy-period prefix containing the
selected request. The theorem does not accept an arbitrary list of earlier
requests or a proposed completion endpoint.

For both register/control and memory preparation,
`cfg_lr_next_fetch_realized` and `memory_lr_next_fetch_realized` derive an actual
departure, its LR recurrence bound, and the corresponding one-round LR trace.
Starting from a completed prefix with the initial LR service state, they derive
history correspondence, request order, size agreement and nonnegative prior
work. External premises are the resource's indexed accounting/FIFO,
computed-owner pending service, delivery-to-departure, departure uniqueness and
causality. These remain service assumptions, not producer assertions.

This discharges local pending-request realization for such prefixes. It does
not yet establish arbitrary-annotation collecting coverage or maximal-execution
soundness. In particular, normalization and future service state must still be
related across collecting successors. The rational contract is not silently
identified with the discrete RR instance.

Validation: both machine instances compile; eleven inspected statements are
closed under the global context with their stated hypotheses. Five dependency
boundaries cover 141 modules and the audit regression suite passes. Independent
kernel results are recorded in realization-kernel.log in the external build.

### Finite preparation-path realization

`MachineLRPaths` lifts next-fetch realization to the reflexive-transitive
closure of the existing CFG and memory successful-preparation relations.
No completed LR schedule is supplied at entry: the initialized theorems
construct one for the given finite preparation path. The induction appends each
realized step, uses the derived pending-service result for emitted requests,
and handles no-request rounds with the existing idle service transition.
Architectural preparation, cache effects and control handling are unchanged.

The `machine_path_resource` assumptions state indexed accounting/FIFO and,
for each emitted request along a completed prefix, pending service for its
computed owner, delivery-to-departure, uniqueness and causality. They neither
supply a completion endpoint nor assert the existence of a completed next step.
This retains the analyzer's parameterization by resource guarantees.

Scope: finite-path realization is proved for both profiles. It does not prove
that all maximal source executions terminate, that all preparations succeed,
or that collecting annotations cover the LR state. Those obligations still
require the collecting containment, normalization and count/progress composition.

Validation: five path/append/idle statements compile with closed assumptions;
independent kernel checking is recorded in paths-kernel.log. The scoped
dependency audit covers 142 modules; dependency-audit tests, cabal check and
whitespace checks pass. No executable profile or certificate format changes.

### Collecting LR successor containment

`CfgLRTiming` and `MemoryLRTiming` decorate the existing normalized collecting
successors with calculated clock/envelope pairs. The service event is derived
from the round's cache observation and the independent model's fetch size.
Hit/no-access alternatives use idle service; miss alternatives use LR service.
All successor configurations are retained.

The new containment theorems quantify over every represented incoming state
(and the memory profile's existing admission condition), not just reachable or
producer-generated states. Given a successful concrete preparation and an LR
service step, a kernel-derived collecting successor covers its architectural,
cache/pipeline and service endpoint. The existing calculated LR recurrence
provides the joint clock/envelope inequality. No claim bounds each actual
response by an envelope increment.

This is **transformer containment proved** for the service decoration of both
profiles. Absolute calculated clocks are still present: these modules are not
yet the convergent normalized invariant representation for cyclic production.
Common-clock normalization, service-state inclusion, fixed-point/checker
instantiation and end-to-end count/charge composition remain open. Local
service defaults and certificate formats are unchanged.

Validation: both modules and regression witnesses compile. The witnesses
distinguish cache-hit/miss service cases, retain a pending envelope, and exercise
fractional service parameters. Eight inspected statements are closed under the
global context; five dependency boundaries cover 153 modules. Kernel results
are in collecting-lr-kernel.log; audit tests, cabal check and whitespace pass.

### Blocking LR normalization and invariant-state reuse

`LRResidualTiming` separates an external accumulated calculated origin from
a nonnegative residual envelope bound. Its interpretation requires actual clock
<= origin and actual envelope <= origin + residual. This is an upper-bound
abstraction, not equality with the actual history. The generic transition retains
positive residuals when necessary.

For the initialized blocking profile, residual zero is inductive: calculated
requests place their new envelope at or behind the new calculated clock, and
idle rounds preserve this bound. The proof does **not** assert that actual
envelopes lie behind actual clocks. Concrete histories and pending-service
assumptions remain in the semantic execution and realization proofs.

`CfgLRNormalized` proves containment for CFG and memory successors decorated
with LR charges while retaining only their existing structural annotations.
Its two projection theorems show that forgetting charges gives exactly the
existing local invariant successors. Thus LR adds no accumulating state to
that worklist and can reuse its structural convergence argument. This does
not establish termination from invariant stabilization.

Service-run induction proves composition of the charges. A whole-run elapsed
bound requires initial origin alignment and envelope coverage; it does not
claim that a charge bounds an individual actual response. These are
pipeline-round cache-event charges, not instruction opcode constants.

Status: normalized transformer containment and unchanged invariant-successor
projection proved for both profiles. Instantiation of LR timing-graph/count/LP
composition, actual producer/profile wiring and independent consumer migration
remain open. Arbitrary annotations remain permitted when their represented
states satisfy the declared interpretation.

Validation: twenty statements compile and their assumptions are closed under
the global context. Regression witnesses cover actual envelopes ahead of
actual clocks, positive residuals and fractional parameters. Five scoped
dependency boundaries cover 155 modules. Independent kernel output is in
residual-kernel.log; dependency-audit tests, cabal check and whitespace pass.

### LR graph-edge charge checking

`LRLabelCharges` proves exact equality between the normalized LR round
charges and existing graph-label arithmetic with derived increment
theta + fetch-size/rho. This is arithmetic reuse only: it introduces no
local-memory response assumption and does not identify actual LR response
times with that increment.

`CfgLRGraph` derives checked timing edges directly from successful executable
preparations and immutable invariant coverage for both supported profiles.
The memory admission condition is obtained from the checked invariant row.
Combining these edges with the existing flow-binding check produces a
kernel-validated graph dimension and cost that preserves the LR clock/envelope
bound when added to the accumulated calculated origin.

Thus the **graph-edge timing adapter is instantiated** for both profiles.
Traversal capacities remain independent, and whole LR trace-to-flow/count
composition, maximal-execution acceptance, producer/profile wiring and migration
are still open. No optimizer or invariant convergence search enters this check.

Validation: eleven inspected statements compile with closed assumptions.
Regression witnesses reject an understated miss charge and cover hits and mixed
round labels with fractional rates. Five dependency boundaries cover 164
modules; independent kernel checking is recorded in lr-graph-kernel.log.
Dependency-audit tests, cabal check and whitespace checks pass.

### LR trace-to-flow and independent count projection

`MachineLRObserved` records labels and retirement observations from the same
executable preparation and LR service steps. Its projection theorem yields the
existing `machine_lr_trace`; this relation adds no scheduling rule.

`CfgLRFlow` composes the checked graph-edge adapter over observed LR traces
for both profiles. It preserves final annotation coverage and clock/envelope
coverage by the accumulated graph charge. Each graph count increases by at
most the number of executed pipeline rounds.

`CfgLRCountProjection` reuses the independent count/progress theorems by
erasing LR timestamps to an existential auxiliary local clock. States, labels,
cache/pipeline effects and retirement observations are unchanged. The auxiliary
clock is a proof device with no claim about actual LR response times.
The resulting capacity theorems use the existing checked count evidence and
initialized structural-reachability premises, without invariant-convergence
bounds or service-dependent loop unfolding.

Status: **LR trace-to-flow and checked round-capacity adapters instantiated**
for both profiles. Finite terminal LP-bound composition, exclusion of infinite
or stuck maximal executions, producer/consumer wiring and migration remain.

Validation: eight inspected statements compile and have closed assumptions.
Independent kernel checking includes the existing residual and label-charge
regression witnesses; results are in lr-flow-kernel.log. Five scoped dependency
boundaries cover 199 modules. Dependency-audit tests, cabal check and whitespace
checks pass.

### Finite terminal LP bounds and infinite-execution exclusion

`CfgLRTerminalBound` composes checked invariant coverage, LR graph charges,
independent traversal/progress evidence, capacity validation and exact LP
validation for both profiles. It proves the final clock bound for terminal
executions starting at the initial LR service state. Both reference and indexed
LP checker instances are provided. There is no producer, optimizer-correctness
or TU hypothesis.

`MachineLRInfinite` derives finite observed prefixes of every length from a
sequence of executable preparations and LR service steps.
`CfgLRNoInfinite` applies each profile's checked round capacity to exclude
infinite executions. This is independent of the LP bound.

These results are not yet the complete maximal-execution theorem: finite
nonterminal deadlock exclusion must still combine machine preparation progress
with resource pending completion, and the new route is not exposed through
producer/consumer decoding or CLI profiles.

Validation: twelve composed statements/instances compile. Ten are closed under
the global context; the two indexed LP variants use only the already allowlisted
Rocq primitive-array/Uint63 specifications in assumptions.json. No new semantic
axiom is introduced. Five dependency boundaries cover 202 modules. Independent
kernel output is recorded in lr-terminal-kernel.log; dependency-audit tests,
cabal check and whitespace checks pass.

### Nonterminal LR progress and finite maximal exits

`CfgLRProgress` obtains successful preparation from the existing initialized
machine invariants (and checked memory-value coverage), then derives service
completion from the resource's pending guarantees. Idle rounds use the existing
idle service transition. No nonterminal state is converted to an empty set of
successors and no control-boundary draining is introduced.

`CfgLRMaximal` proves that a finite maximal observed LR execution reaches
the declared source exit, with no pending pipeline work and a matching fetch
cursor. Draining is derived from cursor/source preservation and absence of a
next source instruction. The memory result identifies the memory program's
declared exit; composition with a separate timing problem must still bind its
exit field to that source exit.

Status: initialized nonterminal progress and finite maximal exit correspondence
are proved for both profiles, under explicit LR resource guarantees. Together
with the earlier no-infinite and terminal LP-bound results, these supply the
main semantic pieces. Their final acceptance composition, model/program
binding, producer integration, extraction and migration gates remain open.

Validation: eight inspected statements compile and are closed under the global
context. Five scoped dependency boundaries cover 206 modules; kernel results
are in lr-maximal-kernel.log. Dependency-audit tests, cabal check and whitespace
checks pass.

### Typed LR component acceptance composition

`CfgLRBound` supplies boolean checker compositions for both profiles.
Independent theta/rho and the model's request size are checked for validity;
the certificate does not choose these parameters. Existing immutable invariant,
count/progress, graph binding, capacity and indexed exact-LP checks are reused
with the proved LR label-charge arithmetic. The memory composition retains the
checked equality of the timing exit and memory program exit.

The composed soundness results quantify over arbitrary supplied evidence:
accepted checks bound finite maximal executions and exclude infinite
executions. Their current boundary still has explicit supported-source,
initial-state containment and resource-service premises. The resource contract
is intentionally a model assumption. The source/entry premises must be
discharged by the verified input/frontend instance before the full byte-facing
consumer is promoted.

Status: **typed component acceptance theorem composed** for local-initialized
blocking LR in both profiles. This is not yet a fresh source-to-certificate
executable route. Source/model decoding, certificate version binding,
producer/optimizer witness wiring, extraction and migration tests remain open.

Validation: eleven proof/test statements compile. Five are closed under the
global context; six statements involving the indexed checker depend only on
the existing allowlisted primitive-array/Uint63 specifications. Parameter
regressions include fractional rates, invalid latency/size, and zero-rate
rejection for arbitrary evidence. Five dependency boundaries cover 210 modules.
Kernel output is in lr-bound-kernel.log; audit tests, cabal check and whitespace
checks pass.

### Independent typed input instantiation

`CfgLRInputBound` instantiates LR component soundness with the existing
verified input-admission and initialization proofs for both profiles.
Supported source instructions, the count initial region and cold initial
pipeline coverage are derived from checked input fields. The certificate
cannot select initial live tasks or override the code/model.

The resulting finite-maximal bounds and no-infinite results apply to arbitrary
evidence and any concrete initial state in the independently supplied region.
Region membership and the LR resource contract remain explicit execution/model
assumptions; source-supported and initial-annotation containment are no longer
caller-supplied proof premises.

Status: **typed input acceptance instantiated** for both profiles. This still
uses typed values: finite certificate transport, explicit version/model binding,
extracted decoding, producer generation and CLI migration remain open.
The existing local route is unchanged.

Validation: four soundness statements compile; their logical dependencies are
limited to the existing allowlisted primitive-array/Uint63 specifications.
Five dependency boundaries cover 214 modules. Kernel output is in
lr-input-kernel.log; dependency-audit tests, cabal check and whitespace pass.

### Finite LR certificate adapters

`CfgLRFinite` adds finite checkers for both profiles using existing data-only
certificate records and checked immutable annotation/projection tables.
Acceptance refines to typed LR input validation and yields both finite-maximal
bounds and infinite-execution exclusion. Theta/rho remain independent inputs;
the certificate cannot replace them.

The inherited input containers still have a local-delay field. The LR route
explicitly ignores it, including the local-delay admission condition; tests
prove that canonicalizing that field does not change LR checking. This is an
internal representation reuse, not the final LR wire model.

Status: **finite LR checker acceptance instantiated**. No new CLI or wire
profile is exposed yet. The next transport must bind distinct LR profile/version
and independent program/model identity. Fresh production/validation,
extraction, result classification and full release gates remain open.
Although annotation and projection tables use checked arrays, this module
makes no new linear-runtime claim: the remaining count/flow lookup refinements
and operation accounting must be completed before such a claim.

Validation: nine proof/test statements compile with only existing permitted
primitive-array/Uint63 dependencies. Regression witnesses cover local-delay
independence and empty-evidence rejection. Five dependency boundaries cover
239 modules. Kernel output is in lr-finite-kernel.log; audit tests, cabal check
and whitespace checks pass.

### Distinct LR wire profiles and independent input binding

`LRInputWire` introduces independent LR model documents:
register/control model magic 57435081 and memory model magic 57435091,
document version 1. Each includes cache capacity, exact theta/rho and the
initial region (plus memory address budget where applicable). There is no local
delay field. The current finite profile emits unit-size instruction-fetch
requests; data-memory semantics remain unchanged.

`LRBoundWire` uses certificate format 3, profiles 4 and 5 respectively, with
the existing -2 binding envelope and reused evidence bodies. Local profiles
2/3 and cross-LR profiles are rejected. Acceptance requires exact equality of
the independent program/model integer token streams with those in the packet,
and refines to finite LR validation under independently decoded inputs.
Model and packet parsers require full input consumption.

Status: **LR transport/refinement and exact input binding proved**. Existing
local formats are unchanged. CLI exposure, extraction, fresh producer evidence,
classification/budget handling and migration gates remain pending; the option
return at this internal boundary is not the final user-facing verdict API.

Validation: nineteen proof/test statements compile; assumptions are limited to
existing permitted primitives. Tests reject zero rational denominators, local
model headers and cross-profile certificates. Five dependency boundaries cover
257 modules. Kernel output is in lr-wire-kernel.log; dependency-audit tests,
cabal check and whitespace pass.

### Standalone extracted LR checking

`LRDiagnostic` exposes Accepted/InvalidEvidence/Unknown results with document
and structural-work limits. Acceptance comes only from the finite LR checker.
On failure, existing component diagnostics classify evidence using the proved
equal label-charge arithmetic; a disagreement is Unknown, never acceptance.
Failure diagnostics may repeat checks; successful validation does not run the
diagnostic fallback. Final operation accounting and detailed component/work
reporting remain pending.

`ExtractLRConsumer.v` and `runtime/lr_verify.ml` build an independent OCaml
consumer with exact integers/rationals and the existing primitive-array
bindings. The wrapper handles file I/O, profile selection and result output.
It contains no producer or optimizer linkage.

Reproducible development test (inside the pinned environment):

    python3 formal/test_lr_runtime.py /tmp/wcetac-loop-build /tmp/wcetac-lr-runtime-rebuild

The memory test generates fresh cold-entry load/store evidence with the existing
untrusted fixture generator, then constructs a freshly bound LR packet. The
standalone checker accepts bound 15 for theta=0,rho=1 and theta=1/2,rho=2,
with an empty PATH. It rejects identity mismatches, understated charges,
old/cross profiles, trailing tokens and zero denominators; oversized documents
yield Unknown. This is a fresh test-evidence route, not yet the general LR
producer integration.

Status: **standalone LR consumer extraction exercised**, with positive memory
evidence and rejection tests. Positive CFG producer integration, detailed
result/work reporting, assembly/source frontends, top-level --verify wiring,
full regression/source-package gates and final promotion remain open.
Local consumer defaults are unchanged.

Validation: four diagnostic refinement statements compile with only permitted
primitive dependencies; five boundaries cover 266 modules. Independent kernel
output is in lr-diagnostic-kernel.log and clean extraction/runtime test output
in lr-runtime-tests.log. Audit tests, cabal check and whitespace pass.

### CFG production with optional LR fetch service

The real CFG producer now accepts `--lr` before its existing arguments. Supply
an independent CFG LR model (magic `57435081`, version 1), containing cache
capacity, exact theta/rho fractions and the initial value region. Local mode
and its model/packet formats remain unchanged.

The producer reuses its value, potential/progress, collecting worklist and GLPK
searches. For timing-graph proposals it uses the proved zero-residual LR label
charge `theta + 1/rho` for a unit fetch miss. This is an envelope charge, not an
assumption bounding each actual request's response time. The proposed format-3
profile-4 packet binds the original independent LR model. Before publishing it,
the producer invokes the LR byte checker on those original inputs; successful
local diagnostic checking alone cannot publish an LR certificate.

```sh
/tmp/wcetac-cfg-production/wcetac-cfg-producer --lr \
  PROGRAM LR_MODEL COUNT_PCS CERTIFICATE \
  /tmp/wcetac-cfg-production/cfg_glpk.py

/tmp/wcetac-lr-runtime/lr-verify cfg PROGRAM LR_MODEL CERTIFICATE

OPAMROOT=/tmp/wcetac-formal-opam opam exec --switch=wcetac -- \
  python3 formal/test_cfg_lr_producer.py \
  /tmp/wcetac-cfg-production /tmp/wcetac-lr-runtime/lr-verify
```

The integration regression generates fresh certificates for countdown,
increasing-loop and straight-line programs under four LR parameter pairs,
including fractional parameters, outward-rounded fractional charges and a slower service. Separate-process checking
runs with an empty executable search path. It also checks understated LP
objectives, changed independent models and failure to publish evidence for an
unbounded loop. Existing local production tests are run separately.

Status: **CFG producer connected** for the typed register/control LR profile.
General memory-profile production, assembly/frontend and top-level CLI
integration, detailed checker operation accounting and full release gates remain
open. The LR consumer's explicit service assumptions are unchanged.

Ready-to-run fractional LR examples are `formal/examples/cfg/zero.lr.model`
and `formal/examples/cfg/three.lr.model` (theta = 1/2, rho = 1). Use the latter
with `countdown.program` and count site `0`; use the former with
`increasing.program` and count site `0`, or `straight.program` and `0,4`.

### General aligned-word memory production

`build_cfg_producer.py` also builds `wcetac-memory-producer` and the independent
`wcetac-memory-verify`. Inputs use the existing typed memory program/model
transport. The producer does not import fixture annotations, schedules, count
bounds or LP witnesses.

Its value search applies the existing architectural memory and backward guard
transfers. Rows with the same program location and flag representation merge
using the existing register threshold widening and cell operations; initialized
cell intervals use the same threshold widening. The final immutable rows and
coverage references must pass the memory invariant checker. Widening may lose
precision and cause `Unknown`; successful search is not assumed complete.

Affine candidates reuse the register producer's candidate family and offset
constraint solver, with `memory_affine_effects` supplying checked Word32 effects.
Uncounted-transition ranks are inferred separately. The collecting pipeline
worklist receives no count bound and retains represented future configurations.
The timing graph and capacities reuse the existing checked memory composition;
GLPK supplies an untrusted exact-witness proposal. The selected local or LR byte
checker must accept the complete packet before atomic publication.

```sh
/tmp/wcetac-memory-production/wcetac-memory-producer \
  formal/examples/memory/countdown-store-load.program \
  formal/examples/memory/cold.model 0 /tmp/memory-local.cert \
  /tmp/wcetac-memory-production/cfg_glpk.py

/tmp/wcetac-memory-production/wcetac-memory-verify \
  formal/examples/memory/countdown-store-load.program \
  formal/examples/memory/cold.model /tmp/memory-local.cert

/tmp/wcetac-memory-production/wcetac-memory-producer --lr \
  formal/examples/memory/countdown-store-load.program \
  formal/examples/memory/cold.lr.model 0 /tmp/memory-lr.cert \
  /tmp/wcetac-memory-production/cfg_glpk.py

/tmp/wcetac-lr-runtime/lr-verify memory \
  formal/examples/memory/countdown-store-load.program \
  formal/examples/memory/cold.lr.model /tmp/memory-lr.cert
```

The examples include an overlapping store/load sequence and a countdown CFG
with repeated store/load visits. LR still covers instruction fetch only; the
architectural data-memory semantics is unchanged. These are typed-input routes;
assembly/frontend and top-level CLI integration remain outstanding. Search can
exhaust resources, and the producer is not part of the trusted acceptance base.

### Verified register/control assembly input

`CfgAssemblyInput` connects the existing verified lexer/parser and ordering
instruction loader to the CFG finite inputs. It reuses source instruction
meaning, label uniqueness, address layout, step correspondence and exit proofs.
The image base is zero; the independent model supplies the architectural entry
PC, which may point later in the image. The exit is `4 * instruction_count`,
proved equal to the source-layout end. Unsupported instructions return Unknown;
malformed source and duplicate labels are invalid input.

`CfgAssemblyCheck` loads the independent source inside the extracted consumer.
Its acceptance theorems produce source meaning and acceptance by the existing
finite local/LR checker. Therefore the finite maximal-execution and no-infinite-
execution theorems apply with the same independent model and service premises.
No producer-generated parse, CFG, schedule or loading result is trusted.

Certificate identity is the **verified loaded image**, together with the exact
independent model token sequence. Whitespace-only source changes are equivalent;
a changed instruction or target must match the packet's image or is rejected.
Existing typed packet profiles 2/4 are reused; no raw-source hash is claimed.
The wrapper reports distinct `cfg-assembly-local-v3` / `cfg-assembly-lr-v3`
execution profiles to identify that loading occurred inside the kernel.

```sh
/tmp/wcetac-cfg-source/wcetac-cfg-producer --assembly \
  formal/examples/cfg/countdown.s formal/examples/cfg/three.model \
  0 /tmp/countdown-source.cert /tmp/wcetac-cfg-source/cfg_glpk.py

/tmp/wcetac-cfg-source/wcetac-cfg-source-verify \
  formal/examples/cfg/countdown.s formal/examples/cfg/three.model \
  /tmp/countdown-source.cert
```

Add `--lr` to both commands and select `three.lr.model` for LR fetch service.
`test_cfg_source_producer.py BUILD` covers fresh local/LR production, independent
checking with no optimizer on PATH, changed instructions, malformed trailing
source, duplicate labels, unsupported instructions, understated objectives,
whitespace equivalence and independent nonzero entry.

Status: **register/control assembly adapter proved and extracted**. Memory
address syntax is not yet in the verified grammar; memory production/checking
still takes typed input. The top-level Haskell CLI has not been promoted to
these new routes. Checker operation accounting and the complete release gates
remain outstanding.

### Verified memory assembly input

The declared grammar now includes `[register]` and `[register, #offset]` operands.
The lexer consumes brackets explicitly, including directly adjacent numeric
literals such as `#4]`; comment erasure, signed decimals and full-input
consumption retain their existing proofs. The parser is regenerated with pinned
Menhir 20260209 and checked through the existing library and packaging adapter.
Ordinary numeric loaders still reject memory operands.

`MemoryAssemblySource` independently defines the meaning of `ldr` and `str`,
proves decoder soundness/completeness, layout/address/exit correspondence and
source-step equivalence with `memory_cfg_next`. Its supported instruction
inventory reuses the register/control source semantics and the existing
architectural Word32 load/store operations. Alignment, address coverage and
register admission remain checked by the existing machine semantics.

`MemoryAssemblyInput` derives independent finite inputs from that source;
`MemoryAssemblyCheck` connects source acceptance to finite local/LR validation.
Identity uses the verified loaded image and exact independent model tokens,
as with the register/control frontend. The image starts at zero, while the
model independently selects the entry; source layout determines the exit.

```sh
/tmp/wcetac-memory-source/wcetac-memory-producer --assembly \
  formal/examples/memory/countdown-store-load.s \
  formal/examples/memory/cold.model 0 /tmp/memory-source.cert \
  /tmp/wcetac-memory-source/cfg_glpk.py

/tmp/wcetac-memory-source/wcetac-memory-source-verify \
  formal/examples/memory/countdown-store-load.s \
  formal/examples/memory/cold.model /tmp/memory-source.cert
```

For LR, add `--lr` to both commands and use `cold.lr.model`. The checker reports
`cfg-memory-assembly-local-v3` or `cfg-memory-assembly-lr-v3`. Data-memory behavior
is unchanged; only instruction fetch uses LR. No writeback, post-indexing,
register-offset or nested-address syntax is admitted.

`MemoryAssemblySourceTests` covers bracket boundaries, aliases, negative and
omitted offsets, comments, malformed suffixes and unsupported address forms.
`test_memory_source_producer.py BUILD` produces fresh local/LR certificates for
store/load and looping store/load source, validates them independently without
an optimizer, and exercises changed source, understated bounds, invalid
addresses and failure to certify an unbounded source loop.

The remaining integration work is the top-level CLI, checker operation
accounting and complete release validation. The broad source-dependent
regression rebuild must finish before promoting the grammar change.

### Top-level CLI routes

The Haskell `wcetac` command now dispatches explicit CFG profiles to the extracted
consumers. The default `reference` profile and the older collecting profiles
are unchanged. Local certificates do not require LR parameters.

| `--profile` | Independent program | Service | Kernel executable / override |
|---|---|---|---|
| `cfg-register` | typed register/control | local | `wcetac-cfg-verify` / `WCETAC_CFG_KERNEL` |
| `cfg-register-lr` | typed register/control | fetch LR | `lr-verify cfg` / `WCETAC_LR_KERNEL` |
| `cfg-memory` | typed aligned-word memory | local | `wcetac-memory-verify` / `WCETAC_MEMORY_KERNEL` |
| `cfg-memory-lr` | typed aligned-word memory | fetch LR | `lr-verify memory` / `WCETAC_LR_KERNEL` |
| `cfg-assembly` | register/control assembly | local | `wcetac-cfg-source-verify` / `WCETAC_CFG_SOURCE_KERNEL` |
| `cfg-assembly-lr` | register/control assembly | fetch LR | same executable, `--lr` |
| `cfg-memory-assembly` | aligned-word memory assembly | local | `wcetac-memory-source-verify` / `WCETAC_MEMORY_SOURCE_KERNEL` |
| `cfg-memory-assembly-lr` | aligned-word memory assembly | fetch LR | same executable, `--lr` |

Every route requires `--model-file`. The independent model must match the
selected local/LR profile; certificate contents cannot select or override it.
Reference flags such as `--lr-rate`, `--tdm` and `--one-pass` are rejected on CFG
routes. Their parameters come from the independent model, not those flags.

Without `--verify`, the CLI invokes `wcetac-cfg-producer` or
`wcetac-memory-producer` (overrides `WCETAC_CFG_PRODUCER` and
`WCETAC_MEMORY_PRODUCER`), then independently checks the resulting certificate.
The GLPK bridge defaults to `cfg_glpk.py` beside the producer executable; use
`--glpk-bridge` or `WCETAC_GLPK_BRIDGE` to override it. Production failure never
substitutes for successful validation.

`--count-sites` defaults to `all`, meaning the addresses of every instruction
in the independently decoded program. A comma-separated list selects a smaller
set of visits to bound. These sites never control invariant iteration. For
all-site counting, the bounded candidate search also proposes single-register
coefficients scaled by the number of selected sites; the same immutable checker
validates their local inequalities. The candidate budget remains 256, and no
completeness claim is added. Existing search users retain their default family.
The legacy `--flow-budget` option is not a CFG pipeline iteration bound.

```sh
wcetac --profile=cfg-memory-assembly-lr \
  --model-file formal/examples/memory/cold.lr.model \
  formal/examples/memory/countdown-store-load.s \
  --certificate /tmp/memory.cert

wcetac --profile=cfg-memory-assembly-lr \
  --model-file formal/examples/memory/cold.lr.model \
  formal/examples/memory/countdown-store-load.s \
  --verify /tmp/memory.cert
```

Verification invokes only the extracted kernel, with program, model and
certificate as separate arguments. The process adapter requires successful
exit, an unambiguous matching profile, Accepted result and exact nonnegative
rational bound. Missing, duplicate, malformed or mismatched acceptance fields
never authorize a WCET result.

`scripts/check_cfg_cli.py` tests dispatch and malformed process responses for
all eight routes. `scripts/check_cfg_runtime_cli.py` tests fresh real production
and independent verification, with producer paths, GLPK bridge and executable
search path disabled during verification. It also tests default all-site
counting on register and memory countdown loops. These routes remain subject
to the documented machine/service assumptions; final release validation and
checker operation accounting are still separate outstanding gates.

### Container guard cost and remaining accounting

`Wire.read_size` now uses the prefix guard in `WireSize`, rather than computing
the length of the entire remaining token stream at every container. The
`read_size_reference` theorem proves exactly the same parser result as the old
guard, so this change requires no certificate migration. The actual guard
returns a work count: a successful size `n` takes `n + 2` inspections, regardless
of unrelated suffix length. Malformed enormous lengths stop at the end of the
available input, before converting the claimed size to an allocation count.
Integer arithmetic costs are separate from these inspection counts.

`WireSizeTests.v` checks empty, negative, zero, truncated and enormous lengths,
and suffix-independent costs. `test_wire_size.py` extracts the counted function
and tests it with suffixes up to 100,000 tokens. Run it in the pinned switch:

```sh
python3 formal/test_wire_size.py /path/to/compiled/proofs
```

This is a proved cost for container guards, not a complete decoder or consumer
complexity theorem. The accounting audit currently distinguishes:

| Executed component | Current boundary |
| --- | --- |
| Container length guard | Prefix cost and exact compatibility proved |
| Tokenization, decimal decoding, nested parser composition | Total operation composition remains to be proved; operand bit costs separate |
| Invariant coverage | Supplied coverage references use validated arrays; existing work measures cover local obligation visits |
| CFG diagnostics | `cfg_diagnostic_prepared_work` reports invariant work only, not total checking work |
| Program lookup | `order_code_image` / `memory_code_image` build shared binary maps; lookup inspection bound proved in key bits |
| Potential and progress checks | Shared binary maps replace offset/rank and selected-site scans; exact obligation correspondence proved |
| Sparse LP | Integrated measured route combines shape/conversion, scan buffers, edge/vertex visits; whole-consumer composition remains open |
| Resource limits | Structural-size budgets are limits, not proofs of actual runtime |

Offset, rank and selected-site lookup now use shared indexed tables. Complete
accounting must still include their construction and each key-dependent lookup,
rather than hiding these costs inside a constant cost assumption for local checks. None of these accounting obligations changes
the semantic acceptance theorem or introduces inference into the consumer.


### Sparse program lookup

`IntegerLookup` reuses Stdlib 9.0.0's `FMapPositive.PositiveMap`. It encodes signed
integer keys injectively and builds tables in reverse binding order, preserving
first-match semantics even for duplicate addresses. Both register/control and
memory program images now build this table once and return a lookup closure.
The source layout and supported-image proofs use the proved correspondence with
the old list lookup. No address-range restriction, certificate-format change or
new semantic assumption is introduced.

The executed counted lookup visits at most `Pos.size_nat (integer_key address)`
nodes, independently of the number of code bindings. Zero takes one node;
nonzero keys take at most one more node than their magnitude's binary length.
Thus even a sparse near-Word32-limit program does not allocate an address-sized
array. Key arithmetic and bit costs remain separate; the exact table-construction
count is proved below, while complete consumer accounting still requires composition. This is not a claim
that arbitrary-precision key lookup takes constant work.

`IntegerLookupTests.v` preserves duplicate, absent, negative and sparse-address
witnesses. `test_integer_lookup.py` compares 2,006 extracted queries with the
reference list semantics and checks the per-key work bound. Extraction checks
in `build_cfg_producer.py` require the program table to be outside the lookup
closure and reject leakage of the list specification into the consumer.


### Prepared count tables and indexed LR value coverage

`PotentialLookup`, `OrderCountLookup` and `MemoryCountLookup` prepare sparse
lookup closures for offsets, progress ranks and selected sites before scanning
annotations. Missing offsets/ranks still mean zero; duplicate bindings retain
the first value; duplicate sites retain ordinary set-membership behavior.
The row and complete-count refinement theorems establish exact boolean equality
with the reference obligations, including rejection of invalid evidence. This
changes neither interval invariants nor the potential/progress semantics.

The register LR finite route now also uses `CfgLRIndexed`: it checks supplied
value-coverage references and uses the existing indexed timing projection.
Previously that route used reference value-coverage search, despite carrying
coverage-reference fields. The new route refines the same LR acceptance theorem.
Valid producer output remains accepted; missing, omitted or out-of-range value
coverage references are now rejected rather than ignored. The wire format and
independently supplied LR parameters are unchanged.

`PotentialLookupTests.v` preserves first-binding, absent-key and invalid-offset
witnesses. `test_lr_coverage.py` generates a fresh LR countdown certificate,
keeps its semantic/count/LP evidence fixed, and checks rejection of three
coverage-reference mutations with optimizer access disabled. Extraction checks
reject `order_covered`, `potential_offset` and the list program-lookup
specification in the exposed consumers; the shared-table closure is checked too.

Remaining operation accounting includes table construction, total decoding,
all admission/inclusion operations, sparse LP initialization and composition.
Lookup bounds depend on key bit lengths; the deferred full bit-complexity
result is not claimed. Existing structural budgets and local-obligation visit
counts still must not be presented as a complete consumer runtime theorem.


### Counted sparse table construction

`IntegerLookup.integer_table_with_work` is now the builder used by
`integer_table`. Its projection is proved equal to the previous fold of
`PositiveMap.add`, so program, offset, rank and site lookup meanings are
unchanged. The counted insertion refines the Stdlib operation and records
exactly one node inspection per encoded key bit.

For any binding list `xs`, including duplicate or negative keys, the recorded
construction count is exactly

```text
1 + length(xs) + sum(encoded_key_bits(key) for (key, value) in xs)
```

The first two terms count list traversal, including its empty endpoint; the
sum counts insertion traversal. This exposes initialization cost instead of
charging lookup operations alone. Key encoding, integer arithmetic, compiler
instructions and physical allocation costs are not asserted to have unit bit
cost. The counted insertion creates the same persistent nodes as the reference
algorithm; runtime allocation behavior remains part of the extraction/runtime
model.

The extracted lookup test also checks this construction count on 2,004 bindings
with duplicates, negative keys, sparse Word32 addresses and an arbitrary-precision
key. The existing 2,006 lookup queries still match the list specification. The
full consumer accounting theorem remains open: these construction counts must
be composed with decoding, local operations and sparse LP initialization/scans.

`IntegerLookupWork` supplies composition corollaries: for keys of at most `w`
encoded bits, construction takes at most `1 + (w + 1) * length(xs)` inspections.
Lookup takes at most 33 node inspections when the key lies in
`[-4294967295, 4294967295]`. These are conditional fixed-width results, not a
restriction on admitted certificate keys or a constant-time claim for arbitrary
integers.


### LP shape validation and witness-array conversion

The LP checker now executes `flow_input_shape_work` and
`flow_array_witness_of_list_work`; their result projections preserve the old
shape predicate and conversion exactly. `ArrayConstructionWork` computes each
array's input length once, checks native limits, allocates, checks the actual
length and fills it. It records list-node inspections, array writes and
requested initialization slots. On successful conversion of a list of length
`k`, these are `(2*k + 2, k, k)`. Failed native admission performs no allocation;
a shape failure after allocation retains the requested-slot charge.

`FlowConversionWork` proves the following counts for successful LP witness
conversion with `m` edges and `n` vertices:

- Shape-validation list visits: `6*m + n + 7`.
- Column-index mapping list visits: `m + 1`.
- Array-construction list visits: `8*m + 2*n + 10`.
- Array writes and requested initialization slots: `4*m + n` each.

Their sum is `23*m + 5*n + 18`. For arbitrary evidence, including malformed
shapes, the sum is at most `m + 7*L + 18`, where `L` is the combined length of
the five supplied witness vectors. Invalid shapes return before constructing
arrays. Valid fractional witnesses and column-permutation checks are preserved.

These are explicit traversal/write/allocation-slot units, not elapsed runtime
or a complete scalar/bit-operation count. Primitive allocation cost, scalar
comparisons and integer/rational bit costs retain their declared runtime model.
The diagnostic route currently invokes shape validation both before conversion
and within it; composition must account for both passes. Scan-buffer
initialization, sparse-scan work and all other consumer components remain to be
combined. The existing edge-visit counter alone is still not a total-work result.

`FlowConversionWorkTests.v` and `test_flow_conversion_work.py` exercise exact
counts, a fractional optimum, malformed dimensions, out-of-range and duplicate
columns, empty arrays and growing chain graphs through 257 edges.


### Composed LP structural accounting

The supported local and LR consumers now use `FlowCheckWork` through
`flow_complete_check` and `cfg_lp_result_work`. Its boolean result equals
`check_flow_indexed` for arbitrary evidence. Diagnostics preserve invalid
shape/LP evidence versus allocation failure; the older reference checker
remains available for proofs and comparison.

The measured route combines its existing shape precheck, witness conversion,
two scan-buffer allocation requests, requested buffer slots, one cached edge
length, vertex-index list construction, and sparse edge/vertex visits.
`flow_scan_checked` caches the edge count for all array-shape comparisons,
rather than reevaluating graph length for each comparison.

For an accepted witness with `m` edges and `n` vertices,
`flow_check_work_success` proves the exact sum of these structural units is
`32*m + 9*n + 29`. For arbitrary evidence, `flow_check_work_bound` proves a
bound of `5*m + 12*L + 29`, where `L` is the combined length of the five witness
vectors. An input-shape failure performs neither witness-array conversion nor scan
buffer allocation. A converted but infeasible witness retains all scan work in
its recorded result. Untrusted vertex counts cannot silently add an uncharged
scan: reaching the scan requires witness dimensions to have passed conversion.

This is a linear bound for the stated structural units. Each edge visit still
performs a fixed collection of array operations and exact arithmetic; their
primitive and bit costs are separate. This theorem is not a complete consumer
runtime theorem. Decoder, invariant/count/timing checks and their data
construction still need a common accounting composition and exposed overall
statistics.

`FlowCheckWorkTests.v` checks fractional acceptance, exact composed counts,
shape rejection and duplicate-column rejection after scanning. The extracted
LP test now checks both conversion counts and the composed checker on growing
graphs. No optimizer or convergence algorithm is added to the consumer.
