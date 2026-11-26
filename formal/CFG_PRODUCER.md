# GLPK-backed CFG certificate production

This development route produces format-3 bound CFG certificates from independent
**typed program or supported assembly source and model files**. It reuses the
OCaml value/potential producer, extracted CFG transitions, and GLPK. The assembly
routes use the verified lexer, parser and loader. The Haskell CLI exposes the
register/control and aligned Word32 memory profiles, each with local or fetch-only
LR service; historical defaults remain unchanged. Data loads/stores retain the
current architectural memory semantics in the LR profiles.

## Acceptance chain and remaining release work

The source and typed-byte routes refine to the same finite certificate checks.
The following statements identify the boundary; a source decoding/refinement
theorem alone is not the WCET theorem.

| Route | Input/acceptance adapter | Execution results |
| --- | --- | --- |
| Register/control local | `CfgAssemblyCheck.cfg_source_accepted_refines`, `CfgDiagnosticBytes.cfg_diagnostic_bytes_refines` | `CfgFiniteCertificate.cfg_finite_maximal_bound`, `cfg_finite_no_infinite` |
| Memory local | `MemoryAssemblyCheck.memory_source_accepted_refines`, `MemoryPipelineDiagnosticBytes.memory_diagnostic_bytes_refines` | `MemoryPipelineFinite.memory_finite_maximal_bound`, `memory_finite_no_infinite` |
| Register/control LR | `CfgAssemblyCheck.cfg_source_lr_accepted_refines`, `LRDiagnostic.cfg_lr_diagnostic_bytes_refines` | `CfgLRFinite.cfg_lr_finite_maximal_bound`, `cfg_lr_finite_no_infinite` |
| Memory LR | `MemoryAssemblyCheck.memory_source_lr_accepted_refines`, `LRDiagnostic.memory_lr_diagnostic_bytes_refines` | `CfgLRFinite.memory_lr_finite_maximal_bound`, `memory_lr_finite_no_infinite` |

The execution results quantify over arbitrary certificates and represented
initial register/flag values (plus memory for the memory profiles). The initial
regions come from the independent model. Local finite-maximal results require
`local_pending_service` for emitted requests. LR finite-maximal results require
`machine_path_resource`: indexed delivery accounting, FIFO, pending service,
delivery-to-departure, unique departure and no departure before arrival. These
are explicit model premises, not certificate assertions. Finite maximality is
an execution property; the conclusion establishes a genuine program exit and
the bound. The separate no-infinite results exclude infinite transition runs.
Neither result assumes correctness of producer search or GLPK.

`audit_cfg_acceptance.py` checks this chain with Rocq's independent kernel,
compares its transitive dependency sources with the build copies, and inspects
the logical assumptions of all sixteen listed adapter/execution statements.
Run it in the pinned environment after compiling the theories:

```sh
python3 formal/audit_cfg_acceptance.py BUILD /tmp/wcetac-acceptance-audit \
  --polyhedra POLYHEDRA_BUILD
```

After the proof build, re-extract and test every exposed profile with:

```sh
python3 formal/validate_cfg_profiles.py BUILD /tmp/wcetac-profile-validation \
  /absolute/path/to/wcetac
```

This runner builds new producer and consumer executables, tests local and LR
typed/source production, corrupted evidence and model binding, exercises the
existing decoder/lookup/LP extraction tests, and runs CLI dispatch and runtime
tests. It records each command, test hash, exit status and log in
`profile-validation.json`; the overall result is false until every stage passes.
It also records hashes of the helper scripts, extraction directives, fixtures,
compiled proof inputs and CLI executable, and checks that those inputs remain
unchanged throughout the run. These artifact hashes identify the tested inputs;
the independent acceptance audit establishes their proof-source correspondence.
It complements the clean proof build and Haskell regression suite. Producer
tests require GLPK; independent consumer checks disable optimizer access.

This targeted audit does not replace a clean whole-project build, extraction
testing or review of explicit theorem premises. Complete consumer operation
accounting remains unfinished; detailed invariant accounting is paused. The
proved LP structural-operation counts are not a whole-consumer runtime bound.
Full arithmetic bit-complexity remains deferred. A different pipeline merging
domain and extraction of models from hardware descriptions are not release
requirements for these profiles.

Validation checkpoint (2026-11-16, implementation commit `36f4450`): the targeted
acceptance audit passed for 16 statements and 304 matching transitive source
modules, with only allowlisted logical dependencies. Fresh CLI production and
independent validation passed for all eight profiles (ten cases including
assembly loops). Three LR coverage-reference mutations were rejected with the
optimizer unavailable. The Haskell regression suite, CLI dispatch tests,
`cabal check`, whitespace checks and source-package content checks passed.
Clean-build follow-up: all 756 modules compiled and passed independent kernel
checking; all 7,896 audited statements use only the 29 allowlisted logical
dependencies reported by Rocq. All 56 dependency boundaries and the complete
`build.py` extraction suite passed. A fresh run of all twelve profile-validation
stages against the clean proof artifacts also passed. The source files for every
released project theory and test match the clean build copies.

The completed reports are `/tmp/wcetac-release-proof-36f4450/validation.json`
and `/tmp/wcetac-clean-profile-validation/profile-validation.json`. The clean
snapshot predates the build helper's streaming-log improvement; that improvement
was checked separately for early log visibility, exact captured output and
nonzero-exit propagation. It changes no proof or extracted semantic operation.
Whole-consumer accounting remains incomplete and is not established by these
release tests.

The sections below retain the development history; their intermediate status
notes describe the state at that stage rather than the current release status.

### Optional-service plan: evidence and open gates

| Planned obligation | Current evidence | Boundary or remaining gate |
| --- | --- | --- |
| Common/local service interface | `LocalServiceInterface.local_service_step_exact`, `local_service_trace_adapter`, `local_service_trace_reflection` | Preserves the local contract; it does not derive service from hardware. |
| LR request events and coherence | `MachineLRHistory`, `MachineLROwnerAccounting`, `MachineLRRequestSizes` derive histories, identities, ownership and sizes from preparation/trace semantics | Instruction fetch only; data-memory semantics unchanged. |
| Pending completion and progress | `MachineLRRealization` derives pending contracts and realizes the next emitted fetch; `CfgLRMaximal` proves finite maximal traces are exits | Explicit `machine_path_resource` assumptions remain. |
| Normalized timing coverage | `CfgLRNormalized` proves successor containment and exact structural projection for register and memory profiles; `LRResidualTiming` composes clock/envelope coverage | Zero residual is justified for the initialized blocking profile, not arbitrary asynchronous service. |
| Producer and exact validation | `validate_cfg_profiles.py` re-extracts executables and runs fresh GLPK-backed production plus independent checking for local/LR and typed/source profiles | Passing tests are implementation evidence, not a replacement for acceptance theorems. |
| Source input and model binding | `CfgAssemblyCheck`, `MemoryAssemblyCheck`, typed-byte diagnostic adapters | Supported assembly grammar and loaded-image identity; no C-compiler correctness claim. |
| Maximal execution bound | Finite acceptance theorems listed above compose coverage, counts, progress and LP evidence | No producer/optimizer correctness premise; TU is separate from the upper-bound argument. |
| Checker operation accounting | `WireSize`, `IntegerLookupWork`, `FlowConversionWork`, `FlowCheckWork` | Whole-consumer composition incomplete; invariant accounting paused; full bit-complexity deferred. |
| Clean release validation | Clean compilation of 756 modules, independent kernel check, 7,896-statement assumption audit, 56 dependency boundaries, `build.py` extraction suite and 12-stage profile runner passed | Whole-consumer accounting remains a separate unfinished deliverable. |

The clean release snapshot excludes `InvariantDetailedWork.v`, the unfinished
and uncommitted accounting draft. A working-tree build that includes that draft
is not the same validation target. Do not report the whole optional-service plan
as complete while the accounting obligation remains open.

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

`ExtractLRConsumer.v` and `../ocaml/consumer/lr_verify.ml` build an independent OCaml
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

### Affine count traversal accounting

`CountListWork.v` measures short-circuit traversal with explicit callback costs.
`OrderCountWork.v` applies it to the existing affine count rows, including the
successor inequalities generated by `order_effects`. Its boolean refinement
proves agreement with `order_lookup_potential_row` for arbitrary inputs.
For each visited row with `e` generated effects, its structural budget is
`2 + 2*e`; terminal or unsupported-effect rows cost one unit. The outer traversal
is bounded by `1 + number_of_rows + sum(row_budgets)`. Accepted traversals have
exactly the outer constructor cost plus the measured local row costs.

These units cover list constructors and inequality calls, not the internal cost
of generating effects, interval calculations, indexed lookup or integer
arithmetic. Unknown comparison flags may generate several alternatives with the
same destination; accounting covers the actual list, without deduplicating it
or assuming only two entries. `OrderCountWorkTests.v` and
`test_order_count_work.py` preserve that case and early failure behavior.

The measured adapter is used by register CFG component diagnostics through
`cfg_count_result_work`; `cfg_count_result` projects the same component verdict
as before. It does not complete count-component or whole-consumer accounting. Invariant accounting
remains paused, and its draft is unchanged. These new modules received separate
compilation, assumption inspection, kernel and extraction checks; they are not
part of the earlier 756-module release validation report.

The measured adapter also provides `order_progress_work` and
`order_potential_work`, with refinement to the complete existing lookup-based
progress and potential predicates. Progress checks retain the cap, exit,
nonnegative-rank and successor-decrease obligations. Their structural budget is
again `1 + number_of_rows + sum(row_budgets)`; counted sites and terminal rows
have unit local cost, while an uncounted row with `e` successor alternatives has
budget `2 + 2*e`. The initial affine-bound and progress-cap/exit predicates are
computed but their internal operations are not included in this traversal
metric. In particular this is not a full count-component runtime theorem.
Extraction tests include valid and nondecreasing ranks, invalid exits, negative
caps and understated initial potential bounds. The register CFG component now uses these adapters; its reference theorem
preserves all component verdicts. Invariant accounting is untouched.


The integrated extraction regression checks a terminal count component with
six traversal units (three for potential, three for progress), failure of the
initial potential bound with three units and no progress pass, and malformed
row/reference shape with zero count-traversal units. Zero does not mean the
whole component did no work: excluded shape and invariant checks may already
have run. The accessor exposes this component metric; the CLI's existing
work-limit semantics and statistics are unchanged.

Integration validation rebuilt all eight downstream modules, independently
kernel-checked the component and local/LR diagnostic entry points, regenerated
local CFG certificates and tested the standalone LR consumer. These checks
supplement, rather than replace, the earlier clean release validation.

### Memory count traversal integration

`MemoryCountWork.v` extends the same structural metric to aligned-word memory
annotations. It preserves `memory_lookup_potential` and
`memory_lookup_progress`, including annotation admission and unsupported-effect
failure. `MemoryPipelineDiagnostic.memory_count_result_work` exposes the
combined metric, while `memory_count_result` projects exactly the previous
component verdict. Progress is skipped after a failed potential check; both
passes are skipped when value-invariant validation fails or is unsupported.

The outer traversal visits explicit annotation indices. Missing annotations
cost one local unit; present annotations add one unit to their measured row.
A row with `e` effects or successor alternatives has budget `2 + 2*e`;
counted progress sites and unsupported rows have unit row budget. The generic
outer bound sums those callback budgets and adds `1 + annotation_count`.
Index-list construction, annotation lookup/admission, value-invariant checking,
effect generation, interval operations and integer arithmetic are excluded
from this metric and still need separate composition. No claim of total
checker complexity follows from these counters.

`MemoryCountWorkTests.v` and `test_memory_count_work.py` cover a store/load
witness, understated initial potential and invalid progress limits. The
extracted witness has 17 potential and 11 progress traversal units; the negative
progress limit stops after 3 units. The new memory-row theorems and component
refinement are closed under the global context. Invariant accounting remains
paused; no invariant-accounting code was changed.

### Tokenizer reversal and structural accounting

The shared `Wire.wire_words` now uses `rev_append current []` instead of the
append-based `rev current`. The previous extracted reversal repeatedly appended
to growing lists, making a long decimal token quadratic to reverse.
`WireWordWork.wire_words_preserves_legacy` proves identical token lists for all
strings and pending token prefixes. No certificate format or accepted whitespace
convention changes.

The separate measured tokenizer accounts for input constructors and nonempty
list-node visits in length calculation, tail-recursive reversal and conversion
back to strings. Its additional length pass is included in the metric.
`wire_words_work_linear` bounds this work by
`4 * input_length + 3 * pending_length + 1`; an empty pending prefix gives
`4 * input_length + 1`. Whitespace classification has fixed bounded cost.
This does not account for decimal-to-integer conversion, parser combinators,
allocation costs or arithmetic bit complexity. The consumer uses the repaired
unmeasured tokenizer; tokenizer counters are not yet exposed in CLI statistics.

`WireWordWorkTests.v` covers empty input, repeated whitespace and pending
prefixes; `test_wire_words.py` checks extracted long-token scaling. Both
validation workflows include this extraction test. Invariant accounting
remains paused.

### Integer-token traversal

`WireIntegerWork.v` preserves the existing eager suffix evaluation of
`wire_integers`. Its exact work theorem is `1 + token_count + sum(conversion_cost)`
for both valid and malformed input, where conversion costs are supplied
explicitly. The specialized invocation metric records one unit per conversion,
giving `2 * token_count + 1`. It is not a claim that decimal conversion takes
constant time. The module also proves how independent per-token conversion
bounds compose with traversal; those conversion bounds remain to be supplied.

`WireIntegerWorkTests.v` and `test_wire_integers.py` exercise signed values and
invalid prefixes/suffixes. The extraction test instruments the callback and
confirms all three conversions occur after an invalid first token. This measured
adapter is not yet wired into consumer statistics, and it changes no decoding
result. Both validation workflows include its extraction test; the prior
16-stage report predates this additional stage. Invariant accounting and the
full arithmetic bit-complexity proof remain deferred as instructed.

### Composed token decoding

`WireDecodeWork.v` composes tokenizer work and integer-token traversal without
repeating tokenization. It proves the same decoded integer list as
`wire_integers (wire_words input [])`. The word-count lemma derives the number
of tokens from input length, so the structural bound is
`5 * input_length + 2 + sum(conversion_costs)`. Independent per-token cost bounds
can be substituted through `wire_decode_work_conversion_bound`.

If a conversion invocation is counted as one unit, the bound becomes
`6 * input_length + 2`; invocation units are not decimal arithmetic costs.
Both statements cover malformed input. The measured adapter is still separate
from consumer statistics and does not cover format-specific parsers.
Compilation, assumption inspection, independent kernel checking and extraction
tests cover empty, whitespace-only, signed and malformed inputs, with callback
instrumentation for conversion costs. Both validation workflows include the
new test; earlier 16-stage reports do not include these later additions.

### Guarded container parser accounting

`WireParserWork.v` supplies measured adapters for `read_many` and the guarded
`read_size`/`read_many` composition used by certificate lists. Both preserve
their existing parser results, including the residual token list. If each
invocation of the element parser has work at most `B`, repetition work is at
most `count * (B + 1) + 1`. The length guard establishes that a successful
header's count cannot exceed the available input length; the composed list
bound is `input_tokens * (B + 2) + 2` even for malformed evidence.

The assumption on element-parser work is explicit and remains to be
instantiated for variable-size/nested record parsers. This is not a bound for
an entire certificate decoder. `read_z_work` provides the primitive token-read
instance. Extraction tests confirm that a billion-element header with one
remaining token is rejected in three measured units without calling the element
parser. Empty containers, residual input, negative headers and truncated
repetitions are also covered. The adapter remains separate from CLI counters;
invariant accounting is unchanged and paused.

### Consumed-token parser composition

`WireParserComposition.v` defines a cost contract based on consumed tokens.
Successful parsing must not increase the residual input length and has cost at
most `rate * consumed_tokens + overhead`; failure is bounded by
`rate * input_tokens + overhead`. The sequential composition theorem preserves
the rate and adds the two overheads plus one bind unit. Thus sequential fields
do not each charge for the same unconsumed suffix. The reference theorem proves
that measured binding agrees with `pbind`, including failure short-circuiting.

Primitive token-read and return instances and an extracted two-field witness
are checked. This supplies a composition rule, not the remaining instances for
all nested certificate records. The consumer's decoding behavior and work
statistics are unchanged; invariant accounting remains paused.

For repetition, `read_many_consumed_contract` requires every successful element
parse to consume at least one token, in addition to its consumed-token cost
contract. It then proves a contract with rate `rate + overhead + 1` and overhead
`overhead + 1`, independent of the requested repetition count. Successful
iteration overhead is charged to consumed tokens; the final failure is charged
once. No declared count is trusted as an input-size bound.

The primitive-token instance proves `3 * available_tokens + 2` for arbitrary
counts, including oversized requests. Extraction checks a billion requested
reads with one available token: it calls the element parser twice and reports
four units before failure. A regression proves that a non-consuming return
parser does not meet the consumption premise. This premise must still be
instantiated for nested format parsers; it is not an admission restriction on
program execution or a new invariant assumption.

`read_list_consumed_contract` now lifts an element contract with rate `r` and
overhead `h` to a length-prefixed list contract with rate `r + h + 2` and
overhead `h + 3`. Successful headers scan only the declared prefix; successful
body parsing consumes at least one token per element. Failed bodies are bounded
by the available suffix. `read_list_work_consumes` proves that even an empty
list consumes its header, allowing this rule to be reapplied for nested lists.

The two-level primitive-token list instance has rate 10 and overhead 7, with
no dependence on unchecked declared lengths. Kernel and extraction regressions
include an empty inner list, a nonempty inner list and a truncated outer list.
The general list rule is complete; format-specific record/primitive instances
and full decoder integration remain outstanding. This is structural accounting,
not the deferred arithmetic bit-complexity result.

### Natural and rational scalar instances

`WireScalarWork.v` proves reference equivalence, consumed-token cost contracts
and strict consumption for `read_nat_work` and `read_q_work`. Each has rate 1
and overhead 1 in the declared structural metric; their length-prefixed lists
therefore have rate 4 and overhead 4 by the generic list theorem. Units count
token inspections and scalar validation invocations. Costs of integer
comparison and `Z.to_nat`/`Z.to_pos` conversion remain separate.

Kernel and extraction tests preserve negative-natural rejection, signed
numerators, positive-denominator requirements, truncated rationals and trailing
input after rational lists. These are measured adapters, not changes to the
accepted format or current consumer statistics. Record-level instantiation and
full parser accounting remain open; invariant accounting remains paused.

### LP witness record parser instance

`WireFlowWork.v` instantiates measured binding and list contracts for the
complete `collecting_read_flow_witness` record: column indices, primal values,
vertex potentials, lower and upper multipliers, and claimed objective. Its
reference theorem preserves the entire parsed record and residual input. Its
consumed-token contract has rate 4 and overhead 28, yielding a bound of
`4 * available_tokens + 28` even on malformed records.

This is a structural transport bound, not an LP feasibility or arithmetic-cost
result. The exact sparse LP checker remains separate. Kernel and extraction
tests cover empty and populated vectors, fractional values, trailing input,
truncation, negative lengths and invalid denominators; extracted results are
compared against the existing parser. This adapter is not yet substituted into
full certificate decoding or CLI work statistics. Other record instances and
whole-decoder composition remain open; invariant accounting stays paused.

The same module now covers `read_flow_edge` and
`collecting_read_flow_graph`. An edge has consumed-token rate 1 and overhead 9,
and every accepted edge consumes four tokens. The graph composes three natural
fields and a guarded edge list, with rate 12 and overhead 20. Consequently its
structural work is bounded by `12 * available_tokens + 20` on successful and
failed parses. The reference theorem preserves graph values and trailing input.

Extraction compares graph results with the existing parser on empty and
populated graphs, negative vertex counts and truncated edge records. The bound
covers graph transport only: endpoint validity, capacities and LP feasibility
remain the independently checked semantic obligations. These measured record
adapters still await full certificate-decoder integration; no CLI metric or
invariant-accounting behavior changes.

### Reference count-witness transport

`WireCountWork.v` instantiates nested-list accounting for
`collecting_read_count_witness`, preserving its matrix of rows, upper vector
and residual input. It has consumed-token rate 10 and overhead 14. This record
belongs to the component/collecting reference formats; the current register CFG
profile carries affine potential/progress evidence in its own fields, whose
full record parsing remains to be accounted for. This result must not be
reported as complete CFG count-evidence decoding.

Kernel and extraction tests cover populated rows, empty rows/vectors, trailing
input and negative inner lengths. The generic contract-widening lemma now
resides in `WireParserComposition`, shared by count and flow record adapters.
All affected proof modules rebuilt and flow extraction regressions passed.
The change is independent of count inference and invariant checking; invariant
accounting remains paused.

### Current CFG affine fields

`WireCfgCountWork.v` covers the current profile's register tags, affine terms
and signed offset/rank pairs. It counts each visited entry of the fixed
23-entry register table, proving at most 25 structural units including input
inspection. The reference result preserves alias constructors and wire tags;
semantic canonicalization remains a separate operation.

Affine terms have consumed-token rate 1/overhead 29; signed pairs have rate
1/overhead 5. Their list contracts have rate/overhead 32/32 and 8/8 respectively.
These are conservative structural bounds, not bit-cost estimates. Kernel and
extraction tests cover all register constructors, aliases, signed coefficients,
invalid tags, truncated terms and trailing input. This is current-profile field
coverage, not yet complete `cfg_read_certificate` accounting. Invariant
checking/accounting remains unchanged and paused.

### CFG flags and coverage-table transport

`WireCfgTagsWork.v` proves reference equivalence and consumption/cost contracts
for Boolean tags, optional comparison flags and optional coverage indices.
A successful tag consumes one token; its structural metric counts one token
inspection and one classifier invocation. Classifier arithmetic costs remain
separate. Nested coverage tables have consumed-token rate 10 and overhead 7.

Kernel and extraction regressions preserve unknown flags, absent-reference
sentinels, nonnegative indices, invalid negative tags, empty rows and trailing
input. Decoding a coverage index does not validate the index or its inclusion
obligation. Those checks remain in the existing invariant checker, and their
accounting is still paused. This module changes neither invariant semantics nor
consumer admission; full certificate parser composition remains outstanding.

### CFG value-record transport

`WireCfgValueWork.v` composes decoding of the saved PC, register intervals and
zero/signed/unsigned flag encodings. It preserves `cfg_read_value` exactly,
including residual input. The record has consumed-token rate 8 and overhead 18;
its list parser has rate 28 and overhead 21. Successful records consume input,
so nesting does not rely on a producer-supplied traversal count.

Kernel and extraction tests cover empty and populated interval lists, signed
bounds, unknown flags, invalid tags and trailing input. Interval admission,
register-vector shape, inclusion and inductiveness remain independent checker
obligations; syntactic decoding does not establish them. Their invariant
accounting remains paused. The measured record is not yet substituted into the
complete certificate decoder or CLI statistics.

### Pipeline task-record transport

`WirePipelineFieldsWork.v` covers cache entries, buffered register results,
phase tags and the complete `collecting_read_task` record. It preserves saved
occurrence/address/PC data and all operand/result/cache vectors, with an exact
reference theorem for decoded values and residual input. The task has
consumed-token rate 36 and overhead 64 and consumes input on success.

Kernel and extraction regressions cover all four phase encodings, negative
cache ages, invalid phase/occurrence tags, empty and populated vectors, signed
intervals and trailing input. A populated task uses 50 structural units in the
test metric. These proofs concern transport only, not stage scheduling,
publication, snapshot consistency or state admission. Those semantic checks
are unchanged, and their invariant accounting remains paused. Slot/core and
whole-certificate parser composition are still required.

### Pipeline slot/core transport

`WirePipelineCoreWork.v` preserves `collecting_read_slot` and
`collecting_read_core`, including all active/reusable slot forms and invalid-tag
failure. Slot and core consumed-token contracts have rate/overhead 36/66 and
36/226 respectively. Successful core records consume input, including records
whose vector fields are empty. This supplies the remaining core-record building
block for current CFG certificate parser composition.

Kernel and extraction tests cover ready/old-done slots, active tasks, residual
input and invalid slot tags. Test costs are 26 units for the reusable-slot core
and 49 with one active task. These are transport operations, not execution
cycles. Pipeline scheduling, state admission and invariant accounting are
unchanged; invariant accounting remains paused.

### Complete certificate transport composition (2026-11-17)

`WireCfgCertificateWork.v` now composes the complete register/control certificate
body, including annotations, count evidence, graph and rational LP witness.
Its measured parser preserves `cfg_read_certificate` for every token list,
including malformed evidence and residual input. The consumed-token contract is
rate 285/overhead 436. The versioned, full-input decoder has bound
`285 * token_count + 440`. Composition with tokenization and integer traversal
has bound `290 * byte_count + 443 + conversion_work`; integer-conversion and
arithmetic bit costs remain separate. These constants are conservative proof
bounds on the declared structural metric, not execution-cycle estimates.

`WireCfgPacketWork.v` covers the independently bound program/model envelope
used by local profile 2 and LR profile 4. Both token decoders preserve the
existing results exactly and have bound `285 * token_count + 453`.
`WireMemoryCertificateWork.v` covers uninitialized/initialized memory cells,
value/annotation records and the complete memory certificate body, with bound
`298 * token_count + 443`. `WireMemoryPacketWork.v` extends this to the bound
local profile 3 and LR profile 5 envelopes, with bound
`298 * token_count + 460`. Decoding a packet does not establish equality with
independently supplied program/model inputs; that check remains separate.

Compilation, independent kernel checking and assumption inspection cover the
new theorems. Extraction regressions compare the measured parsers with the
existing parsers, checking every truncation and individual field corruption
of representative certificates, trailing input, incompatible profiles,
oversized length declarations and memory cell encodings. The two new extraction
scripts are registered in both proof-build and profile-validation workflows.

**Boundary:** whole-certificate *token-parser composition* is now proved for
both supported certificate bodies and all four local/LR bound envelopes.
These measured adapters have not replaced the production CLI decoding path or
its reported statistics. Independent program/model parsing, transport binding,
semantic checker composition and all runtime work must still be connected
before claiming whole-consumer complexity. In particular, invariant accounting
remains paused pending explicit clarification of the request to finish the
whole-consumer theorem. Successful parser tests do not discharge those
remaining obligations, and no full arithmetic bit-complexity claim is made.

### Resumed invariant accounting (2026-11-17)

The user explicitly resumed invariant accounting to finish whole-consumer
complexity. The earlier pause and the outstanding clarification above are no
longer active.

`InvariantDetailedWork.v` now compiles and refines `check_invariant_result` for
arbitrary interfaces and supplied evidence. It counts attempted annotation
rows, coverage references, table queries, initialization, admission, transfer
and inclusion invocations. Its bound is
`3 + 5 * annotation_count + 3 * coverage_reference_slots`. Internal costs of
domain operations, lookup implementations, counter arithmetic and array
construction remain separate. This is an invocation-level bound, not an
unqualified elapsed-runtime or bit-complexity bound.

The register CFG diagnostic now invokes `invariant_detailed` on its actual
pipeline-invariant path, exposing the detailed record through
`cfg_diagnostic_prepared_detailed`. The public attempted-row statistic is
preserved: `invariant_detailed_row_count` proves equality with the previous
measured checker, for valid and invalid evidence. The local diagnostic proof
also bounds this component's recorded work. The extracted regression checks
actual callback counts up to 1000 annotations and verifies that an unsupported
transfer stops row traversal. Coverage processing retains the existing
measured convention of traversing an available reference suffix even after a
failed inclusion; this can perform more work than short-circuit Boolean
checking, but remains within the proved reference-size bound.

`WireBindingWork.v` additionally proves exact token-identity result preservation
and linear list-traversal bounds for independent program/model comparisons.
Its metric counts comparison invocations; large-integer comparison costs are
separate. Byte decoding and integration with packet identity checks remain to
be composed. The new parser, invariant and identity results do not yet amount
to the whole-consumer theorem: other value/count and memory invariant paths,
timing checks, preparation/admission and the final operation sum still require
explicit accounting and integration.

### Value/memory integration and indexed memory timing (2026-11-17)

Detailed invariant accounting now runs in `cfg_count_result_detailed`,
`memory_count_result_detailed` and `memory_diagnostic_prepared_detailed` as well
as the register pipeline diagnostic. The first two preserve the complete
previous `(verdict, count-work)` result, not merely successful acceptance.
Their detailed invariant record is additional data available for composition.
`invariant_array_detailed` checks array shape before invoking local validation;
its reference theorem carries the existing primitive-array/runtime assumptions.
Array shape checking and construction costs are still separate.

Review of actual memory timing code exposed repeated linked-list edge access.
`MemoryFlowArrayBinding.v` adapts the existing register-profile refinement:
construct the edge array once, then validate supplied dimension references by
bounded indexing. The local memory diagnostic now uses this route through
`memory_timing_result`. Its acceptance implies the original memory flow-binding
check; allocation failure is `Unknown CfgAllocation`. Original timing charges,
architectural coverage and count capacities are unchanged. The reference
semantic checker remains available. LR's direct acceptance path still needs
its own accounting/integration review; changing the local diagnostic is not a
claim that every LR execution path uses the new memory adapter.

`LabelledFlowWork.v` provides a reusable measured indexed-output validator,
with exact Boolean refinement and at most `8 * dimension_count + 1` structural
invocation units. Primitive lookups, projections, charge evaluation and
integer/rational comparisons have separately stated costs. The measured
adapter is not yet substituted into all timing-result paths. Extraction checks
one visit per dimension on growing graphs and failure on an out-of-range edge;
kernel regressions preserve overlapping memory execution, understated-charge
rejection and missing-dimension rejection.

Validation for this integration: all 33 stages in
`/tmp/wcetac-memory-indexed-profile-validation/profile-validation.json` passed,
including fresh local/LR production and independent checking, memory/source
profiles and CLI dispatch. The acceptance-chain audit in
`/tmp/wcetac-memory-indexed-acceptance/report.json` kernel-checked eight entry
modules and inspected sixteen acceptance statements. This is acceptance-chain
validation, not a clean full-project release build or proof of the still-open
whole-consumer operation bound.

### LR memory edge indexing and executable timing accounting (2026-11-17)

`MemoryLRIndexed.v` supplies a separate refinement from indexed LR memory
component/input checking to the established LR semantic checks. The direct
`memory_lr_check_finite` acceptance path now uses it through
`memory_lr_finite_check_with`; both maximal-execution and no-infinite-execution
proofs explicitly invoke that refinement. LR parameters, request sizes,
pending-service premises and charges are unchanged. This closes the repeated
edge-list lookup issue on the LR memory acceptance path, not just its local
fallback diagnostic.

`TimingRowsWork.v` proves a shared one-pass bound of
`1 + 10 * row_count + 8 * supplied_dimension_slots` for timing validation.
`TimingInstanceWork.v` instantiates exact result preservation for register and
memory rows. Both local component diagnostics now invoke those measured row
traversals, exposing work through `cfg_timing_result_work` and
`memory_timing_result_work`; their complete component verdicts refine the
previous implementations, including allocation failures. `TimingResultBounds.v`
bounds the component invocation metrics by
`2 + 10 * annotation_count + 8 * supplied_dimension_slots`.

The metric separates array construction, domain-transformer execution and
primitive arithmetic costs. It counts neither execution cycles nor invariant
convergence. The extracted overlapping-memory fixture takes 47 row-traversal
units and agrees with the unmeasured check. The whole-consumer theorem still
requires preparation and admission accounting, measured LR-path composition,
independent-input transport and the final sum; these row results alone do not
establish that theorem.

Validation of the LR/timing integration: all 33 stages passed in
`/tmp/wcetac-timing-work-profile-validation/profile-validation.json`.
`/tmp/wcetac-timing-work-acceptance/report.json` records the successful
acceptance-chain kernel and assumption audit. The new timing and LR refinement
modules were independently kernel-checked as well. No new semantic axiom was
introduced; indexed results retain the declared primitive-array/uint63 runtime
assumptions.

### Independent program/model decoding (2026-11-17)

`WireInputWork.v` accounts for independent program frames and all four
register/memory local/LR model records, with exact result/refinement theorems.
`WireDocumentWork.v` composes header validation, full-input consumption,
tokenization, integer-token traversal and a supplied body-parser contract.
With body contract `(rate, overhead)`, its byte bound is
`(rate + 5) * byte_count + overhead + 6 + conversion_work`. Conversion bit costs
are explicit; the concrete invocation adapter charges one call, not constant
internal conversion time.

Both program document families have bound `19 * byte_count + 21 + conversion_work`.
Register local/LR models have bounds `13 * byte_count + 30/32 + conversion_work`;
memory local/LR models have `15 * byte_count + 45/47 + conversion_work`.
Successful record parsing does not establish instruction support, register
shape, region validity or LR service-parameter admission.

The measured combined-input adapters preserve all four original input-decoding
results, including `Invalid`/`Unsupported` distinctions. Their decoding metric
is explicitly separate from the invoked semantic admission costs. Register,
memory and LR diagnostic **byte** consumers now call these adapters; source
assembly frontend work remains a separate preprocessing obligation. The
extracted regression uses actual local/LR example files and checks wrong
headers, unsupported versions, invalid integers and trailing tokens.

Input integration validation passed all 34 stages in
`/tmp/wcetac-input-work-profile-validation/profile-validation.json`.
`/tmp/wcetac-input-work-acceptance/report.json` records a successful kernel and
assumption audit of the acceptance chain; the new document/input modules and
byte entry modules were independently kernel-checked. These results validate
the decoding integration, not the remaining whole-consumer cost composition.

### Certificate byte decoding and typed identity binding (2026-11-17)

`WirePacketDecodeWork.v` composes any measured packet-token decoder with the
existing byte tokenizer and integer conversion traversal.
`WireConsumerPacketWork.v` instantiates this for all four bound certificate
profiles. Register packets have bound
`290 * byte_count + 456 + conversion_work`; memory packets have
`303 * byte_count + 463 + conversion_work`. Header/profile rejection and
full-input consumption retain the original classifications. Both typed and
assembly-source diagnostic consumers now use these measured certificate
adapters, rather than merely possessing a separate parser-cost theorem.

`WireConsumerBindingWork.v` composes decoding of the independent typed program
and model with exact token identity comparison. Its bound is
`7 * (program_bytes + model_bytes) + 8 + program_conversion_work + model_conversion_work`.
Register/memory local/LR typed byte consumers now use the measured binding
adapter. Source bindings additionally reconstruct program tokens from admitted
assembly and remain a separate preprocessing/binding accounting obligation.
Repeated input decoding is a fixed number of passes; no cache or approximate
identity test is substituted for exact matching.

The extracted packet/binding regression covers all four profiles, mismatched
profiles, malformed integers, trailing input, missing tokens and mismatched
models. Integer-conversion and comparison bit costs remain separate. This
integration does not yet compose shape admission, table construction,
source-preprocessing and all component costs into the whole-consumer theorem.

### Measured-tokenizer stack regression and repair

The first full packet-integration run failed the existing larger countdown
memory certificate during producer-side byte validation. The measured tokenizer
had retained one call frame per input character. `WireWordTailWork.v` replaces
that packet-transport step with a tail-recursive accumulator, proving exact
token equivalence and charging the final output-list reversal explicitly.
The bound is `5 * byte_count + 1` for this tokenizer. Consequently the current
packet byte bounds are **291** times byte count plus 456/conversion work for
register packets, and **304** times byte count plus 463/conversion work for
memory packets; these supersede the packet coefficients above.

The larger memory production/validation case passes after this repair. An
extracted 600,000-character whitespace regression exercises the tail-recursive
path. This does not claim a stack bound for every other recursive decoder
operation. The LR coverage mutation test now calls the active measured decoder;
its three omitted/incorrect-reference rejection cases are preserved.

After the repair, all 35 stages passed in
`/tmp/wcetac-final-packet-profile-validation/profile-validation.json`.
Independent kernel checks cover the tail tokenizer and packet/binding adapters;
`/tmp/wcetac-tail-packet-acceptance/report.json` validates eight acceptance-entry
modules and sixteen statements. Whole-consumer preparation/admission and final
operation-bound composition remain outstanding.

### Immutable preparation accounting (2026-11-17)

`TableConstructionWork.v` composes measured mapping, length scans and primitive
array construction. `finite_table_build_work` preserves the original builder
and has bound `5 * entries + 3`, including requested initialization slots.
`invariant_array_of_lists_work` preserves shape failure and both table results,
with bound `6 * (annotations + reference_rows) + 9`.
`translated_invariant_array_work` additionally accounts for the annotation-map
traversal, with bound `7 * annotations + 6 * reference_rows + 10`. Translation
callback internals, scalar arithmetic and the declared primitive runtime model
remain explicit costs rather than assumed unit-time computations.

`InvariantPreparationWork.v` instantiates these results for register pipeline,
memory pipeline and memory-value tables. Local diagnostics and direct LR
acceptance now use the measured annotation/projection/dimension constructors;
the register count component also uses measured value-table construction.
All reference proofs preserve arbitrary successful and failed construction
results, not just producer-generated examples. Extraction tests check exact
successful counts, immutable lookups, translated tables, empty tables and
mismatched lengths.

Preparation integration passed all 36 profile-validation stages in
`/tmp/wcetac-preparation-profile-validation/profile-validation.json`; the
acceptance audit checked 16 statements and 338 matching dependency sources in
`/tmp/wcetac-preparation-acceptance/report.json`.

### Shape accounting adapters (2026-11-17)

`InvariantShapeWork.v` proves verdict equivalence and structural work bounds for
both finite certificate shape checks, including malformed shapes. Measured
length traversals and short-circuit annotation admission scans are explicit.
The adapters evaluate the listed scans eagerly; their bounds cover this work
even when an earlier shape comparison fails. Domain admission internals and
scalar comparison costs remain separate. Local diagnostics and direct LR acceptance now use these adapters. Their
metrics are not yet part of a whole-consumer total.
The reference and bound theorems are closed under the global context;
`rocq check` independently checked the new module.

After shape-adapter integration, all 36 extraction/profile stages passed in
`/tmp/wcetac-shape-profile-validation/profile-validation.json`. The independent
acceptance audit checked 16 statements and 339 matching dependency sources in
`/tmp/wcetac-shape-acceptance/report.json`. This does not replace the pending
clean whole-project release build or establish the final composed cost bound.

### Budget scan accounting (2026-11-17)

`BudgetScanWork.v` measures the byte-document guards and nested list scans.
Its byte scan uses an accumulator; it retains the original fuel-limit verdict
and short-circuits at exhaustion. The three-document guard visits at most the
sum of document lengths plus five structural units. Scalar arithmetic costs
are separate. Extraction exercises 600,000 characters, exact-limit acceptance,
early rejection without scanning later documents, and nested-row visits.

`CertificateBudgetWork.v` preserves the exact existing structural-size values
for both certificate profiles. Its work bounds are `3 * cfg_structural_size +
39` and `3 * memory_structural_size + 43`, including the limit comparison.
Memory-cell lists and nested coverage/dimension lists are explicitly scanned.
The structural size includes declared graph dimensions, so these bounds may
conservatively exceed the work needed to reject an oversized declaration.
They do not authorize allocation before the existing budget guard succeeds.

Typed and assembly diagnostic consumers, for local and LR service, now invoke
these measured guards. Their semantic refinement proofs continue to use the
original budget predicates via exact verdict equivalence. Whole-consumer
counter retention and composition remain open.

Budget integration passed all 37 extraction/profile stages in
`/tmp/wcetac-budget-profile-validation/profile-validation.json`. The acceptance
audit independently checked 16 statements and 341 matching dependency sources
in `/tmp/wcetac-budget-acceptance/report.json`, including the final accumulator
version of the byte-budget scan. No new project assumptions were introduced by
the budget reference or bound theorems.

### Retained consumer counters (2026-11-17)

`ValidationWork.v` and `ConsumerWork.v` package the existing component metrics
and prove that charging a component adds its units while preserving its result.
`CfgValidationWork.v` and `MemoryValidationWork.v` compose the actual checks in
their existing order. A reached check executes once; an earlier failure skips
later checks. Both finite verdicts refine their previous consumers for arbitrary
evidence, including allocation failure and unsupported transfers.

The public typed local byte consumers now project their result from
`cfg_diagnostic_bytes_work` and `memory_diagnostic_bytes_work`. These functions
retain document, decoding, structural-budget, identity-binding and finite-check
counters on every return path. Finite counters distinguish shape, table
preparation, entry-check invocations, pipeline/value invariants, count rows,
timing rows, capacity edges and exact LP work. Existing verdict-only APIs and
acceptance theorems remain available through exact reference equalities.

This is partial accounting composition. The record currently retains the
metrics already exposed by each component; it does not account for omitted
internal work merely by assigning that work to a field. In particular, count
lookup/table preparation, timing-edge allocation, and domain operation internals
still need their documented bounds connected. Direct LR acceptance and assembly
source routes still need equivalent total-counter composition. CLI statistics
and the final whole-consumer operation theorem remain pending.

`test_consumer_work.py` extracts the work-returning entry points, generates fresh
register and memory certificates with GLPK, and checks them in a separate
process without external executables on PATH. Successful checking produces
positive counters for all reached validation stages. Document exhaustion and
malformed packet tests assert zero work for skipped stages. A callback witness
also checks that short-circuit composition does not evaluate its continuation.

Retained-counter integration passed all 38 profile-validation stages in
`/tmp/wcetac-retained-profile-validation/profile-validation.json`. Independent
acceptance auditing checked 16 statements and 345 matching dependency sources
in `/tmp/wcetac-retained-acceptance/report.json`. The final whole-consumer bound
and clean release validation remain outstanding.

### Count and timing preparation composition (2026-11-17)

`TimingDiagnosticPreparation.v` retains the work for constructing the immutable
edge array and generating timing-row indices. It preserves both the existing
timing verdict and row-work count. Its additional preparation bound is
`5 * flow_size + annotation_count + 4`, including allocation failure paths.

`CountLookupPreparation.v` retains the already proved sparse-table construction
cost alongside each lookup closure. Offset/rank construction costs
`1 + binding_count + integer_binding_bits`; site construction additionally
counts mapping sites to bindings. The key-bit term remains explicit for
arbitrary supplied integers. Tables are shared by subsequent lookup calls.

`CountDiagnosticPreparation.v` retains these lookup costs, the register value
shape scans and immutable value-table construction. `CfgValidationWork.v` also
accounts for translating the supplied value rows. The concrete bounds on the
retained counters are in `ValidationPreparationBounds.v`. The memory value
tables remain covered by the existing outer preparation stage.

These costs are now included in the local typed consumer's preparation field.
The extraction audit recognizes the measured lookup constructors and checks that
table construction occurs before the returned per-key closure. Domain-operation
internals, remaining count index-list scans, LR/source composition and the final
whole-consumer theorem remain outstanding.

Independent `rocq check` passed for `ValidationPreparationBounds`; the acceptance
audit checked 16 statements and 348 matching dependency sources in
`/tmp/wcetac-innerprep-acceptance/report.json`. All 38 profile-validation stages
passed in `/tmp/wcetac-innerprep-profile-validation-fixed/profile-validation.json`.
The first profile attempt failed because the extraction audit mistook the site
mapping lambda for the returned lookup closure; the audit now selects the
returned closure explicitly and still rejects construction inside that closure.

### Memory count indices and LR counter composition (2026-11-17)

`MemoryCountIndexPreparation.v` accounts for the index lists built by the
potential and progress scans. Each reached scan generates `annotation_count +
1` list-construction units. `CountDiagnosticPreparation.v` retains these costs
alongside sparse lookup preparation; two scans add at most
`2 * annotation_count + 2`. The retained memory-count preparation theorem is now
an upper bound because progress checking is skipped after potential failure.

`DiagnosticBooleanReference.v` and `DiagnosticPreparedBoolean.v` establish exact
Boolean views of the diagnostic component checks and their composition.
`LRValidationWork.v` uses those equalities to reuse measured structural
validation with the existing calculated LR label charge. Its finite-result
identities cover arbitrary evidence and invalid LR parameters. This does not
interpret the calculated LR increment as an actual per-request response bound;
acceptance still refines the existing independent LR semantic theorem.

The public typed LR entry points now return their verdict by projecting
`cfg_lr_diagnostic_bytes_work` or `memory_lr_diagnostic_bytes_work`. Work records
retain decoding, budgets, binding, finite acceptance and any diagnostic fallback.
The fallback's work is added even when it repeats a component checked by the
initial acceptance route. Exact reference proofs preserve existing verdicts.

`test_consumer_work.py` now exercises all four typed local/LR profiles. It checks
that understated LP objectives fail and, for LR, that both the acceptance and
fallback LP passes are included in the retained counter. Fresh evidence is
checked in a separate process with no optimizer on PATH. Source-interface
composition, remaining local operation bounds, CLI statistics, the final
whole-consumer theorem and clean release gates remain outstanding.

All 38 profile-validation stages passed after LR counter integration in
`/tmp/wcetac-lrretained-profile-validation/profile-validation.json`. The
acceptance audit checked 16 statements and 352 matching dependency sources in
`/tmp/wcetac-lrretained-acceptance/report.json`. Independent `rocq check` also
passed for `ValidationPreparationBounds` and `LRValidationWork`. These checks
validate this integration; they do not establish the pending final operation
bound or substitute for clean whole-project release validation.

### Source-interface counter composition (2026-11-17)

`SourceInputWork.v` preserves the four assembly input-admission results while
retaining model-decoding work. Its transport/invocation bounds are
`13 * model_bytes + 31` (register local), `13 * model_bytes + 33` (register LR),
`15 * model_bytes + 46` (memory local), and `15 * model_bytes + 48` (memory LR),
plus the supplied integer-conversion costs. Admission internals retain their
separate domain-operation costs.

`SourceBindingWork.v` measures independent model transport and exact token
comparison against the loaded source program. The bound is
`7 * model_bytes + 2 * loaded_program_tokens + 6`, plus integer-conversion work.
Program encoding and the parse/layout/reconstruction work retain the explicit
`F(source)` term. The measured source counters therefore do not claim to include
a mechanized parser-runtime cost. Model-dependent work is not assigned to that
source-only term.

All four public assembly entry points now project their verdict from functions
returning `consumer_work`, using the measured local or LR finite consumer.
Exact reference theorems preserve earlier verdicts for arbitrary inputs.
`test_consumer_work.py` now generates and checks evidence through all eight typed
and assembly entry points, covering register/memory and local/LR combinations.
It also checks understated objectives, skipped stages and LR diagnostic fallback
costs. Source parsing/loading remains independently executed by the kernel.

Remaining complexity work includes composing the per-component bounds into the
final theorem, accounting for the remaining local-operation premises, exposing
CLI work statistics, and completing clean release validation. Full arithmetic
bit complexity remains deferred.

Source counter integration passed all 38 profile-validation stages in
`/tmp/wcetac-sourcework-profile-validation/profile-validation.json`. Independent
acceptance auditing checked 16 statements and 354 matching dependency sources in
`/tmp/wcetac-sourcework-acceptance/report.json`; independent `rocq check` also
passed for `SourceInputWork` and `SourceBindingWork`.

### Composed finite-validation bounds (2026-11-17)

Invariant accounting is resumed. `CountComponentBounds.v`,
`ValidationComponentBounds.v` and `ValidationPreparedBounds.v` compose the
retained invariant, count, timing, capacity and exact-LP metrics. The bounds
cover early failures as well as accepted evidence. They are proof-side budgets,
not additional calculations performed by the extracted checker.

`ValidationFiniteBounds.v` adds shape checking and actual table construction.
`ValidationListBounds.v` and `MemoryValidationListBounds.v` relate the resulting
array budgets to explicit certificate lists, coverage-reference slots, timing
dimension entries and local count obligations. No premise requires annotations
to be least or producer-generated. Dimension tables may be malformed or have a
different length; their scan bound still follows from the supplied entries.
The final local finite-counter bounds are:

- `cfg_validation_explicit_evidence_bound`;
- `memory_validation_explicit_evidence_bound`.

`LRValidationBounds.v` reuses those structural budgets with the LR calculated
label charge and includes the LR-parameter check. Its diagnostic bounds also
include the possible second, local diagnostic pass:

- `cfg_lr_diagnostic_units_bound`;
- `memory_lr_diagnostic_units_bound`.

These results concern the existing documented structural/invocation metrics.
They do not turn domain callbacks, integer arithmetic or source loading into
constant-time operations. Count row budgets retain their local effect costs;
lookup preparation retains integer-key path sizes. No convergence, optimization
or loop-bound-dependent unfolding is added to consumer execution.

The remaining whole-consumer work is to compose these finite bounds with the
byte/source entry-point bounds, close the remaining local-operation accounting
premises, expose accurate CLI statistics, and run clean release validation.
The source frontend retains the separate `F(source)` term, and full arithmetic
bit complexity remains deferred. The new finite proofs do not by themselves
establish the final whole-consumer operation theorem.

Compilation and independent `rocq check` passed for the composed finite bounds,
including `LRValidationBounds` and its local/list-bound dependencies. Logs:
`/tmp/wcetac-composed-finite-kernel.log`,
`/tmp/wcetac-list-bounds-kernel.log`,
`/tmp/wcetac-memory-list-bounds-kernel.log`, and
`/tmp/wcetac-lr-bounds-kernel.log`.
Assumption inspection retains the existing primitive-array/Int63 library
assumptions; no project axiom or admitted theorem was added. The new dependency
boundary passed over 330 transitive modules in
`/tmp/wcetac-composed-bounds-dependencies.json`, excluding producer inference,
round-robin, TU and polyhedra imports. Proof-layer unit tests and whitespace
checks passed. These additions are proof-only: the existing 38-stage source
counter integration remains the runtime checkpoint, not a new release run.

### Whole-entry retained-counter bounds and CLI reports (2026-11-17)

`ConsumerTransportBounds.v`, `ConsumerByteBounds.v` and
`ConsumerSourceBounds.v` compose the finite-validation budgets with the actual
short-circuit typed/source entry points. They cover document-limit exits,
invalid or unsupported decodings, failed size guards, false program/model
bindings and all finite-checker outcomes. LR diagnostic fallback is included.
There is no premise that the supplied certificate is accepted.

`ConsumerOperationBounds.v` proves `*_whole_retained_bound` for all eight
entry points. The transport contribution is bounded by:

- typed input: `29 * program_bytes + 25 * model_bytes + 306 * certificate_bytes + 545`;
- source input: `source_bytes + 25 * model_bytes + 306 * certificate_bytes + 522`,
  plus two visits per loaded program token for identity comparison.

Each bound adds the decoded certificate's explicit structural, reference,
local-obligation, count-table and sparse-LP budgets proved previously. Decimal
conversion contributes one invocation per token; its arithmetic bit cost is
not silently assigned unit cost. Parsing, layout and program encoding retain
`F(source)`. Domain-operation internals, count lookup paths and arithmetic
retain their documented separate costs. These are composed bounds on retained
metrics, not yet a closed proof charging every operation in the runtime.

The independent consumer executables accept optional `--statistics`, including
with `--lr` for assembly inputs. For example:

```sh
wcetac-cfg-verify --statistics PROGRAM MODEL CERTIFICATE
wcetac-cfg-source-verify --statistics --lr SOURCE MODEL CERTIFICATE
lr-verify cfg --statistics PROGRAM MODEL CERTIFICATE
```

The option reports `WORK_DOCUMENTS`, `WORK_DECODING`, `WORK_BUDGET`,
`WORK_BINDING`, the finite-validation component counts and `WORK_TOTAL` from
one execution of the extracted checker. Default output and verdicts remain
unchanged. `WORK_SCOPE` and `WORK_EXCLUDES` identify the accounting model;
these numbers are neither elapsed seconds nor the certified program's WCET.
No statistics are fabricated if the runtime cannot finish checking.

`test_consumer_statistics.py` generates fresh evidence and checks all eight
profiles in separate processes without an optimizer on PATH. It compares
normal and statistics-mode verdicts and bounds, verifies component sums, and
checks that malformed packets leave skipped stages at zero. This test passed
with `/tmp/wcetac-statistics-build` and `/tmp/wcetac-statistics-lr/lr-verify`.
It is included in the profile-validation runner.

Independent kernel checking passed for `ConsumerOperationBounds` and its typed,
source and finite dependencies (`/tmp/wcetac-consumer-operation-kernel.log`).
The dependency boundary passed over 367 modules in
`/tmp/wcetac-consumer-bounds-dependencies.json`, with no producer, arbitration
or integrality dependency. All 39 profile-validation stages passed in
`/tmp/wcetac-wholecounter-profile-validation/profile-validation.json`.
This includes extraction, fresh evidence, separate-process checking, the CLI
statistics regressions and existing profile/format rejection witnesses.

To close the stronger whole-consumer operation claim, the remaining cost-model
bridge must explicitly charge model/code-image preparation and support scans,
lookup invocation paths, and the domain callbacks invoked by admission,
inclusion, successor generation and affine inequalities. The current counters
already bound their surrounding scans and invocation sites, but do not prove
an operational cost semantics for those callback bodies. Their domain and
arithmetic costs must be composed as explicit parameters, not erased by
calling the retained-counter theorem a runtime theorem. Clean whole-project
release validation also remains required.

The independent acceptance audit also passed: 16 acceptance statements and
354 matching dependency sources in
`/tmp/wcetac-wholecounter-acceptance/report.json`. No acceptance theorem was
weakened to obtain the accounting results.

### Executed support scans and model preparation (2026-11-17)

`ProgramSupportWork.v` measures the program-support scan used by the finite
register and memory validators. Each reached instruction predicate and list
step is retained; the scan bound is `2 * code_length + 1`. Exact reference
proofs preserve support decisions, including short-circuit failure. The
extraction regression checks two accepted instructions (five units) and an
unsupported first address (two units, without scanning the suffix).

`ModelPreparationWork.v` constructs the actual problem used by invariant,
count and timing validation. It retains sparse code-table construction,
address-list construction and, for memory inputs, the cell-count scan. The
exact preparation budgets are:

- register: `2 * code_length + code_key_bits + 3`;
- memory: `2 * code_length + code_key_bits + initial_memory_length + 5`.

`code_key_bits` is the sum of encoded signed-address key lengths. Arbitrary
malformed inputs therefore keep an explicit bit-sensitive budget; no Word32
premise is silently imposed before admission. Initial domain interpretation,
scalar model construction and arithmetic retain their separate callback/bit
cost model.

The executable validators consume these measured constructors, rather than
recomputing a work estimate alongside an unmeasured constructor. Exact
reference theorems preserve their original machine problem. The `PREPARATION`
field includes each reached construction, including distinct constructions
for invariant, count and timing validation. Failed earlier components do not
charge skipped later ones. The finite, typed and source bounds now include
these costs; LR fallback retains both passes when reached.

The extraction audit checks that each `*_problem_work` builds its sparse table
outside the returned address-lookup function and that the function queries
that table. It still excludes producer inference and optimizer symbols. The
new dependency audit passed over 369 modules in
`/tmp/wcetac-modelprep-dependencies.json`.

This closes explicit program-support scanning and executable model-preparation
accounting. The remaining stronger cost-model bridge concerns per-query lookup
paths and domain-operation costs at the retained invocation sites. It must not
be replaced by a claim that all callback bodies are constant time.

This integration passed independent kernel checking of
`ConsumerOperationBounds`, `ProgramSupportWork` and `ModelPreparationWork`
(`/tmp/wcetac-modelprep-kernel.log`). All 39 profile-validation stages passed in
`/tmp/wcetac-modelprep-profile-validation/profile-validation.json`.
The acceptance audit checked 16 statements and 356 matching dependency sources
in `/tmp/wcetac-modelprep-acceptance/report.json`. Proof-layer unit tests,
Python syntax checks and whitespace checks also passed. These are incremental
integration gates; the clean whole-project release gate remains outstanding.

### Lookup height and parameterized invariant costs (2026-11-17)

`IntegerLookupHeight.v` proves that the actual `integer_lookup_work` cost is
bounded by table height, independently of the query key's size. A table built
from signed keys of at most `w` encoded bits has lookup cost at most `w + 1`.
This covers misses and duplicate bindings as well as successful queries.

`ProgramLookupBounds.v` derives the width premise from the executable code
support check. Supported program tables admit at most 34 node inspections per
query, including an arbitrarily large or missing program counter. A sequence
of queries therefore costs at most `34 * query_count` in the node-inspection
model. The theorem does not restrict the represented state to reachable PCs.
It also specializes model preparation to `35 * code_length + 3` for register
inputs, or `35 * code_length + initial_memory_length + 5` for memory inputs.
Before support succeeds, arbitrary input retains its earlier bit-sensitive
construction bound. Count-offset/site tables are not silently assigned the
program table's width premise.

`InvariantCostModel.v` gives the executed detailed invariant checker separate
nonnegative prices for row steps, reference steps, lookups, initialization,
admission, transfers and inclusion. For `N` annotations and `R` supplied
coverage-reference slots, its weighted bound is:

```text
lookup + initialization + inclusion
+ N * (row + 2 * lookup + admission + transfer)
+ R * (reference + lookup + inclusion)
```

This is a cost-model theorem over actual retained invocation categories,
valid also for failed checks and nonleast annotations. Choosing unit prices
recovers the previous `3 + 5*N + 3*R` bound. Prices are parameters: an application
must justify them for its domain implementations or retain those costs
separately. This result does not prove constant-time inclusion, transfer,
decimal arithmetic or native runtime behavior.

The extracted lookup regression covers hits, misses, duplicate first-match
behavior, 4096-bit query magnitudes, an empty table, and a table with a key wider
than Word32. The latter explicitly exceeds 34 inspections, preventing the
conditional bound from being treated as universal. The regression passed in
`/tmp/wcetac-lookupheight-test.log` and is included in both proof-build tooling
and profile validation. The dependency boundaries passed over 373 modules in
`/tmp/wcetac-lookup-cost-dependencies.json`.

Remaining work is to instantiate and compose the separate domain-cost model
at all whole-consumer call sites, including count-table lookup costs, and run
clean whole-project release validation. The new results do not replace those
obligations with an assumption of unit-cost domain operations.

The generic `integer_table_query_budget` also composes construction with an
arbitrary explicit query sequence:

```text
1 + binding_count + sum_of_key_widths
+ (1 + maximum_key_width) * query_count
```

It has no Word32 or successful-query premise. Thus evidence lookup tables can
retain their own width parameter. Connecting the number of such queries to
all count-checker call sites remains an integration obligation; the theorem
does not assume those queries have already been counted by another field.

Compilation and independent kernel checking passed for the final lookup and
weighted-invariant developments (`/tmp/wcetac-lookup-cost-final-kernel.log`).
Their printed assumptions are closed under the global context. The extraction
regression and proof-layer unit tests passed again after composing the generic
query budget; whitespace checks passed. These are proof additions, with no
consumer verdict or runtime implementation change since the model-preparation
checkpoint. The new lookup regression is a fortieth profile-validation stage;
no new complete 40-stage or clean release run is claimed here.

### Count-table query accounting integrated into consumer bounds

`CountQueryWork`, `OrderQueryRows`, `MemoryQueryRows`, `MemoryQueryChecks`
and `CountQueryPreparation` now supply the executed count-checking path. They
retain sparse offset, site and progress-rank lookup inspections separately
from table construction, invariant validation and the previous row counters.
Tables are built once outside the query closure. Current-location offsets and
ranks are shared within a row; successor queries retain their actual tree
inspection counts. Initial potential lookup is included. Failure paths count
only reached rows and checks.

The reference theorems preserve the complete prior count result and its
preparation work, not only acceptance. `COUNT_ROWS` now adds the measured
lookup inspections. `ValidationComponentBounds` and
`MemoryValidationListBounds` include their budgets; the latter proves the
array-index scan equals a fold over the supplied rows. These additions compose
through the existing finite, byte and source bounds for all local/LR routes.
Certificate tables may contain arbitrary integer keys: the bound retains
`1 + maximum_key_width`, rather than assuming every lookup costs at most 34.

This closes the count-table query integration obligation identified above.
It does not price the bodies of value, memory or pipeline domain operations,
or prove full arithmetic bit complexity. The separate weighted invariant
model still requires its whole-consumer instantiation and justified domain
costs. The full complexity objective therefore remains unfinished.

Validation for this integration passed: affected proofs compiled through
`ConsumerOperationBounds`; independent `rocq check` accepted that module and
`CountQueryPreparation` (`/tmp/query-kernel.log`); all 40 profile stages passed
(`/tmp/wcetac-query-profile-validation/profile-validation.json`); the acceptance
audit checked 16 statements and 363 matching dependency sources
(`/tmp/wcetac-query-acceptance/report.json`). The dependency audit passed all
60 boundaries over 983 compiled modules
(`/tmp/wcetac-query-dependencies.json`). The count-query adapters belong to the
count/assembly layer; only the generic lookup-height and weighted-invariant
modules carry the machine-independent boundary. Existing primitive-array and
integer runtime assumptions remain explicit. This was incremental validation,
not a new clean whole-project release build.

### Weighted invariant costs retained through whole consumers

The executed validation work record now retains `validation_pipeline_detail`
and `validation_values_detail`: rows, coverage references, immutable lookups,
initializations, admissions, successor calculations and inclusion calls.
`validation_add` preserves these categories across component composition.
Register/memory count checking and pipeline checking attach the records already
produced by their invariant validators; there is no additional validation run.
The existing scalar counters and default CLI output retain their meanings.

`ValidationCostModel` defines additional, nonnegative prices for these
invocations, separately for pipeline and value invariants. `InvariantInstanceCosts`
instantiates the generic weighted invariant bound at the executed count and
pipeline checks. `InvariantFiniteCosts`, `InvariantLRCosts`, `InvariantByteCosts`
and `InvariantSourceCosts` compose it through arrays, failure paths, decoding,
model binding and source loading. LR diagnostic fallback contributes a possible
second validation pass. Every invocation price remains an explicit parameter;
no inclusion, admission or transformer implementation is assumed constant time.

`ConsumerPricedBounds` supplies all eight whole-entry bounds of the form

```text
retained structural/invocation units
+ separately priced pipeline/value invariant invocations
<= previous explicit transport-and-validation budget
 + weighted invariant budget of the decoded certificate
```

For one invariant the added budget is
`initial_price + row_price * annotation_count + reference_price * coverage_slots`,
where the prices expand to the generic operation categories. Invalid encodings
perform no invariant work. Invalid semantic evidence and nonleast annotations
are included in the bounds. Pricing is a specification, not executable evidence
and not an authority for certificate acceptance.

This completes composition of the weighted **invariant** model, not the full
runtime claim. Count-effect/interval calculations, timing successors and label
charges, and entry/admission checks outside invariant validation still require
explicit cost treatment. `F(source)`, integer/rational bit costs and runtime I/O
remain separate. Full arithmetic bit-complexity remains deferred.

Validation passed for this integration: independent kernel checking of
`ConsumerPricedBounds` (`/tmp/priced-kernel.log`), all 40 extraction/profile
stages (`/tmp/wcetac-priced-profile-validation/profile-validation.json`),
and 16 acceptance statements with 363 matching dependency sources
(`/tmp/wcetac-priced-acceptance/report.json`). The extracted consumer regression
checks that detailed invariant counts sum to the unchanged scalar totals and
that distinct pipeline/value prices produce the expected surcharge, on valid
and failed evidence. The 60 dependency boundaries passed over 990 compiled
modules. These checks are incremental; the final clean release gate remains.

### Timing-bound checker cost accounting

This milestone addresses the **cost of checking timing evidence**, not the
program's execution-time charges themselves. `TimingDetailedWork` retains
successor-generation calls, terminal-predicate calls and charge-evaluation
attempts during the same row traversal that validates timing edges.
`TimingDetailedPreparation` preserves the previous complete result, structural
counter and preparation counter. No successor generation is repeated to obtain
statistics. The consumer retains these categories in
`validation_timing_detail`, and composition adds them across reached checks.

For nonnegative additional callback prices `Cs`, `Ct`, `Cc`, the timing component
has the proved additional budget

```text
N * (Cs + Ct) + D * Cc
```

Here `N` is the number of supplied timing annotations and `D` the total length
of supplied dimension lists. `Cs` prices a successor calculation, `Ct` a terminal
predicate, and `Cc` the calculation of one charge. These are explicit cost-model
parameters: the theorem does not claim constant-time cache/pipeline transformers
or constant-time rational arithmetic. Primitive immutable-table accesses and
structural traversal retain their existing accounting. Charge attempts can
conservatively count a calculation skipped by Boolean short circuiting; this
cannot understate cost. Invalid edge indices contribute no charge attempt,
and invalid or unsupported rows stop subsequent row traversal.

`TimingValidationCosts` instantiates the accounting for register and aligned
memory profiles. `TimingFiniteCosts` relates the array work to explicit
certificate lengths. `TimingByteCosts` and `TimingSourceCosts` cover malformed
inputs, resource limits, binding failures and LR diagnostic fallback.
`ConsumerTimingBounds` composes this contribution with the existing structural
and invariant-price budgets at all eight entry points. LR fallback can perform
a second validation pass and is budgeted accordingly. Local checking continues
to require no LR assumptions. No inference, optimization or convergence search
has been added to the checker.

The extracted timing regression covers one traversal per row, fractional
charges, invalid dimensions, unsupported successors, absent annotations and
short-circuit stopping. Consumer regressions additionally price the retained
timing categories independently of invariant categories. Existing scalar
statistics and accepted bounds retain their meanings.

At the user's request this is the stopping boundary. Count-effect calculations,
other admission checks, the full whole-consumer completion audit and clean
release validation remain subsequent work. Full arithmetic bit-complexity
remains deferred.

Timing milestone validation passed: `ConsumerTimingBounds` independently
kernel-checked (`/tmp/timing-cost-kernel.log`); all 40 profile stages passed
(`/tmp/wcetac-timing-cost-profile-validation/profile-validation.json`);
the acceptance audit checked 16 statements and 366 matching dependency sources
(`/tmp/wcetac-timing-cost-acceptance/report.json`); 61 dependency boundaries
passed over 998 compiled modules
(`/tmp/wcetac-timing-cost-dependencies.json`). Targeted extraction tests,
`cabal check` and whitespace checks passed. These are component/incremental
validation results; no clean whole-project release is claimed. Work stops at
this timing-accounting milestone as requested.

### Resumed traversal-calculation accounting

The subsequent request to finish the remaining work resumes accounting beyond
that stopping boundary. `CountCalculationWork` adds a priced short-circuit
traversal that preserves both existing structural work and table-query work.
It evaluates each reached callback once. Its bound is a per-row allowance plus
a price times existing local structural work; rejected suffixes are skipped.
`CountCalculationRows` instantiates this for register and memory potential and
progress rows, distinguishing interval lower bounds, instruction effects,
successor calculations and inequalities. `OrderCalculationChecks` extends the
register adapter to initial affine validity, upper-bound and rank checks.
These are additional checker calculation prices, never program timing charges.
Domain-body and arithmetic bit costs remain explicit parameters.

The new reference and bound proofs compile and have no project assumptions.
Independent kernel checking and extracted successful/failed/empty traversal
regressions pass, including a callback that raises if a rejected suffix is
visited. Dependency auditing passes 62 boundaries over 1001 compiled modules.
The extraction regression is registered in the standard formal build.

This is row/check-level integration, not yet whole-consumer completion: memory
index admission, count preparation and consumer budget composition must still
carry these calculation costs. Other admission accounting and the clean release
gate remain open. Existing exposed consumers retain their previous accounting
until those adapters are connected; no stronger runtime result is claimed here.

### Whole-consumer parameterized operation bound

The remaining count-calculation costs are now connected to the actual retained
consumer counters. `MemoryCalculationChecks` includes index admission;
`CountCalculationCoverage` follows the prepared check's invariant/potential/
progress short-circuit path; `CountValidationCosts` proves that the existing
`validation_count_rows` counter covers its calculation allowance. The priced
calculation functions are specifications used in these proofs. They are not
called a second time by the executable consumer. In particular, obtaining the
allowance neither reruns inference nor repeats a successor calculation.

`AdmissionCalculationCosts` covers the finite shape admission scans and program
support scans. It also states the entry and LR parameter/delay allowances.
Admission prices bound complete callbacks, including nested interval tests or
model conversion; they do not assert constant-time domain implementations.
Preparation units conservatively pay for mapped conversion callbacks. The
shape/preparation/entry counters already record these stages on failed as well
as successful paths. Count-row memory admission is included in the count price.

`ConsumerCompleteBounds` composes all eight byte/source entry points, preserving
local versus LR assumptions and the existing LR diagnostic fallback. Write
`T` for the previous explicit transport/structural budget, `I` for the priced
invariant budget and `H` for the priced timing-check budget. Its bound is

```text
complete_operation_allowance <= (1 + count_price + admission_price) * T + I + H
```

The executable allowance adds `count_price * validation_count_rows` and
`admission_price * (shape + preparation + entry_checks)` to the already retained
structural, invariant and timing costs. The theorem's right side deliberately
overestimates these two additions using `T`; it does not change the actual
counters or the accepted WCET. Prices are analytical parameters, not fields
supplied by a certificate. A count price can be chosen from the proved
`count_calculation_price`, combining interval/effect/progress, initial potential
and memory admission prices. The effect and successor prices include their
program lookups and nested calculations. The admission price must bound the
complete grouped entry operation, including LR parameter checking and delay
construction on the LR route.

This completes the parameterized operation-model composition, conditional on
the stated callback costs. The explicit budgets include reached local work,
lookup inspections and sparse LP entries. In the established local-operation
model this has the planned form
`F(source) + decode + O(S_local + nnz(A) + m + n)`. `S_local` includes the
explicit evidence/domain work and lookup-width costs; this is not a claim of
constant-time arbitrary-key lookup or constant-time domain operations. Source
front-end work `F(source)`, numeric conversion/operand bit costs, extraction
runtime bindings and I/O retain their documented boundaries. The deferred full
arithmetic bit-complexity proof is not being claimed.

The extracted whole-consumer regression now prices the count and admission
allowances independently as well as invariant and timing categories, for all
eight profiles and failure cases. The consumer still computes no fixed point,
loop unfolding or optimization. Clean proof/release validation is recorded
below when its gates finish; the composition theorem alone is not release
validation.

`AdmissionValidationCosts.cfg_entry_calculations_covered` and its memory
counterpart tie the support/initial-admission allowance to the actual prepared
consumer on both accepted and failed initial checks. They use the retained
charged work directly, rather than only bounding an isolated list helper.

### Completion validation, 2026-11-17

The whole-consumer operation-cost milestone is complete under the cost model
and limits above. The [retained validation record](../audit/2026-11-17/consumer-complexity/status.json)
binds the clean proof build, profile tests, acceptance audit and dependency
checks. The clean build kernel-checked 873 modules and audited 8,696 statements;
its manifest includes all eight `ConsumerCompleteBounds` theorems and the actual
logical/runtime assumptions. All proof and tooling hashes match the checkout.

All 41 fresh profile-validation stages passed against an immutable snapshot of
the clean, kernel-checked proof artifacts. These include fresh GLPK production,
independent validation without an optimizer, typed/source and local/LR paths,
version and malformed-evidence checks, CLI integration, and calculation-cost
regressions. The acceptance audit checked 16 statements against 366 matching
sources; all 62 dependency boundaries passed. The Haskell regression suite,
`cabal check`, whitespace checks and source-package verification passed.

The completed result concerns checker-operation complexity. It preserves
certificate acceptance and the supported semantic profiles. Domain-operation
prices, `F(source)`, numerical bit costs and runtime/I/O assumptions remain
explicit; the full arithmetic bit-complexity proof remains deferred.
