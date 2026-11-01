# Mechanized semantics and certificate components

This project implements the mathematical and executable components of the
planned verified WCET consumer. **It does not yet implement the fully
instantiated machine acceptance theorem.** The existing Haskell v21 consumer
remains the development reference. `--formal-components` adds extracted Rocq
checks to that route; it does not label a result as verified WCET.

The proof-carrying target is quantified over **arbitrary supplied certificates**:
`check(P, M, C) = Accepted(B)` implies that all executions admitted by `P, M`
terminate within `B`. There is no premise that `C` is the output of a correct
producer. The Haskell analyzer, fixed-point search and GLPK remain untrusted
evidence generators. The consumer's local operations and the semantic lemmas
connecting its checks to executions are what require proofs.

This follows the untrusted-solver/certified-checker separation in
[Besson, Jensen and Pichardie (2006), sections 2–3.1](https://davidpichardie.github.io/papers/tcs06.pdf).
That paper is a methodological reference, not an imported WCET theorem.
The [LR embedding proof](LR_EMBEDDING.md) is a separate semantic objective.
It proves a representation adjunction, service-derived transformer containment
and fixed-point coverage for the declared local LR fragment, independently of
the checker. Those results can justify timing-validation rules under the model;
they do not require proving the producer's search or optimization algorithms.
The [machine-event extension](LR_MACHINE_EVENTS.md) connects that service
semantics to cache-derived requests and coordinated must-cache updates. Its
ordinary scheduler proofs derive readiness recurrences and ordered fetch
prefixes. Local round emission, live-snapshot support and cache-derived labels
now establish the observation premises independently of producer or checker
execution. The finite observation emitter is a proof construction, with no
claimed linear running time or new consumer traversal.
The control extension proves gate/flush metadata behavior, selected snapshot
ownership, stop-on-completion and history-preserving continuation. Its timing
composition now derives endpoint coverage from entry coverage, LR service and
compatible schedules, allowing different actual/calculated control suffixes.
Reachable task/resource-mask and ISA correspondence, cache-consistent schedule
existence and the first source selection update before flush remain explicit
obligations.

The [pending/prefix extension](../audit/2026-11-01/lr-pending-prefix/status.json)
adds departure events with no preassigned finish,
arrival-only stable ownership, and a service-to-departure theorem under the
explicit pending-service contract. It also constructs a finite cache/scheduler
product whose labels and snapshots are computed causally, without supplying a
complete ordinary extension. Structural frame admission and normalization,
numeric instruction containment and signed backward guard projections are now
separate proved layers. These layers are **not yet a unified machine instance**:
the full transition, its control-selection correspondence and the final
arbitrary-certificate acceptance theorem remain open. The extracted component
checker and default profile are unchanged.

The selected-prefix extension connects the causal scheduler to control
publication and discard. `PipelineSelectedPrefix` derives the pending phase
from past events and proves that updating before isolation has the same
selected scheduling observation as the isolated update. `LRPrefixControl`
proves the corresponding emitted-event, global-cache and snapshot equality,
then derives the complete gated suffix and preserves the entire LR service
block. Its at-most-four rank counts logical remaining stages, not a constant
instruction cost or an independent LR response bound.

`LRPendingStreams` extends pending completion to arbitrarily growing arrival
streams with finite observations. There is no fixed global catalogue or
preassigned finish. `MachineRetirement` composes numeric and B/BL writes with
successor-PC installation, using one immutable instruction/effect image.
These are semantic adapters, not a new admission profile or a fully verified
machine consumer.

The streaming recurrence extension closes the owner-work adapter.
`LRPendingWork` proves exact equality between the owner-filtered prefix block
and the computed partition block under stable request IDs. `LRDepartureIdentity`
derives immutable departure identity from coherent observations with unique IDs.
`LRStreamRecurrence` then derives an actual departure by the max-plus deadline
from explicit pending service, and embeds every matching observed departure in
the existing local service transition and abstract transformer. No finishing time
or producer result is supplied as completion evidence. Its bounded service horizon
is local to that departure, not a final completion of the whole busy period.
See the [streaming-recurrence audit](../audit/2026-11-01/lr-stream-recurrence/status.json)
for the exact premises and remaining machine event, sequential clock, paper
maximal-period, source/CFG, timing and consumer obligations.

The executable-round extension now connects a finite three-slot core to those
request-level results. `MachineRoundCore` computes ordinary numeric instruction
effects, hazards, operand capture, exact-cache access and retirement from its
incoming state and immutable image. `MachineBlocking` suspends a miss at that
incoming core and recomputes the round when an observed departure resumes it;
a waiting annotation cannot supply a prepared successor. `MachineRequestTrace`
and `LRRoundHistory` derive request identity, ownership, FIFO and clock alignment
from the completed blocking prefix. `MachineBlockingSoundness` proves bounded
pending progress and finite-run LR abstract containment without a supplied
compatible schedule. The [round audit](../audit/2026-11-01/machine-blocking/status.json)
records the exact fragment and external service premises.

This is the first executable common-core instance, restricted to ordinary
numeric instructions without PC destinations. It is not the completed supported
machine interface: stronger semantic well-formedness, control, flags, data memory, terminal
states, source decoding/CFG correspondence, timing charges and consumer
instantiation remain open. The finite-prefix theorem does not prove program
termination; even an exhausted instruction image currently admits idle ticks.
`MachineRoundFetch` also projects the computed cache events into the existing
coordinated must-cache and joint clock/envelope proof. Its shadow follows the
actual generated event word; alignment with a separately scheduled abstract
machine remains open. The Haskell analyzer, extracted component checker and
default profile are unchanged.

The representation-preservation extension composes the common core's actual
operations. `MachineRoundValues` proves word-range, captured-operand and result
buffer consistency; `MachineRoundStructure` proves unique fresh identities,
exclusive stages and safe reusable-slot selection. `MachineRoundPreservation`
then proves that every successful preparation preserves the existing admission
predicate for every admitted input, including unreachable alternatives.
`MachineRoundCache` separately preserves the existing cache age/value predicate
for the global cache and every active saved snapshot. The blocking extension
lifts both results through begin, wait/resume and finite executions, alongside
the already established LR history and service projection.

These are representation invariants, not a claim that admission implies
reachability or full machine-semantic consistency. Phase/age ordering, operand
and snapshot provenance, full finite-capacity LRU representation, source exits
and actual/calculated scheduling correspondence remain open. The cache
predicate checks each resident age and value; it does not enforce distinct
ages or total residency. A successful last-address fetch can also leave an
unsupported next-fetch address: preservation alone is not progress. This work
makes no change to Haskell or the extracted consumer. See the
[preservation audit](../audit/2026-11-01/machine-preservation/status.json).

## Build and run

The isolated dependency lock targets Rocq 9.1.1, Stdlib 9.0.0, MathComp 2.6.0,
OCaml 4.14.2 and Zarith 1.14. The bootstrap creates its own opam root, without
changing the user's global switch, shell initialization or proof installation.
It requires opam, Python 3, a C toolchain and the system GMP development library.

```sh
python3 formal/bootstrap.py --root /tmp/wcetac-formal-opam
```

Once dependencies are installed:

```sh
OPAMROOT=/tmp/wcetac-formal-opam opam exec --switch=wcetac -- \
  python3 formal/build.py --build-dir /tmp/wcetac-formal-build
python3 formal/test_runtime.py /tmp/wcetac-formal-build/wcetac-proof-components
OPAMROOT=/tmp/wcetac-formal-opam opam exec --switch=wcetac -- \
  python3 formal/test_helpers.py /tmp/wcetac-formal-build
WCETAC_FORMAL_KERNEL=/tmp/wcetac-formal-build/wcetac-proof-components \
  wcetac --datadir benchmarks/proof-audit/loop-bound --formal-components \
  --check --certificate /tmp/direct5.bin direct5
```

Use `--verify /tmp/direct5.bin` instead of `--check --certificate ...` to check
an existing local certificate without producer convergence or optimization.
The formal flag implies the original, unreduced CFG and the one-pass route.
The TDM comparison profile is outside these formal components.

Run `python3 formal/test_cli.py --wcetac /path/to/wcetac --kernel
/tmp/wcetac-formal-build/wcetac-proof-components` for fresh loop/call evidence,
independent validation with producer budget 1, and missing-kernel failure.
Set `WCETAC_FORMAL_KERNEL` when running the existing cabal regression suite to
enable its component-integration cases too.

Generated files stay in the chosen external build directory. The build compiles
all proofs and regression examples, independently invokes `rocq check`, prints
the assumptions of each project theorem, extracts the component decoder and
checker, and compiles the OCaml I/O wrapper. `validation.json` binds the checked
source snapshot by SHA-256; `assumptions.log` records actual theorem dependencies.
The statement inventory includes `Example` declarations, which Rocq records
as definitions in `.glob`; name byte offsets preserve their module scopes.
`imported-references.json` records reused theorem types, hypotheses, revisions,
licenses and the project adapters that use them. Vendor source hashes are
checked against the retained provenance manifest before compilation.

The [2026-11-01 consumer audit](../audit/2026-11-01/pcc-consumer/status.json)
records this milestone's trust boundary and remaining obligations. Its
validation manifests bind the proof and executable source snapshots. The
mismatched-edge witness demonstrates why independently valid count and LP
certificates also need their projection checked.
The separate [LR embedding audit](../audit/2026-11-01/lr-embedding/status.json)
records the later semantic proof, its complete finite-schedule composition and
its explicit remaining model/pipeline connections. Its manifests bind the
expanded proof snapshot; the extracted checker source is unchanged.
The [machine-event audit](../audit/2026-11-01/lr-machine-events/status.json)
records the subsequent cache/scheduling proofs and their remaining source and
control-flow connections. It does not promote the executable consumer.
The [round-emission audit](../audit/2026-11-01/lr-round-emission/status.json)
records the derivation of global event agreement, cache classifications and
snapshot availability from local rules, with an explicit issued-prefix adapter.
It retains the same extracted checker and records the remaining machine and
control correspondence obligations.
The [control-boundary audit](../audit/2026-11-01/lr-control-boundary/status.json)
records the subsequent metadata, snapshot-retirement and LR continuation
adapters. It adds source regressions without changing runtime behavior or
promoting the verified consumer profile.
The [control-timing audit](../audit/2026-11-01/lr-control-timing/status.json)
records the derived selected phase, common control resource events and
entry-to-endpoint LR composition. Its source witness preserves reversed suffix
ordering despite conservative total timing. The executable consumer is unchanged.

## Implemented proof boundaries

| Component | Established result | Remaining instantiation |
|---|---|---|
| `MachineRoundValues.v`, `MachineRoundStructure.v`, `MachineRoundCache.v`, `MachineRoundPreservation.v`, `MachineBlockingPreservation.v` | Every successful ordinary preparation preserves existing core admission; checked identities, exclusive stages, valid word files, captured operand ranges and exact result buffers are retained. Global/saved cache age/value predicates are preserved separately. Public transitions and finite runs retain these representation properties alongside the LR history. | Stronger phase/age ordering and operand/snapshot provenance; full finite-capacity cache representation; source exits, progress, unsupported semantics and full consumer admission. Representation consistency is not reachability. |
| `MachineRoundCore.v`, `MachineBlocking.v`, `MachineBlockingSoundness.v`, `MachineRoundFetch.v` | Ordinary numeric three-slot rounds derive instruction effects, hazards, requests, cache events and retirement. Generated request histories establish sequential LR alignment and FIFO. Pending service gives bounded resume; finite executable runs inherit LR abstraction and coordinated must-cache bounds over their computed event word. | Stronger semantic well-formedness beyond the representation preservation above; source/cache representation, control/flags/memory, terminal progress, separately scheduled abstract timing, machine/CFG/invariant and consumer integration. The pending-service and departure-observation contract remains explicit. |
| `Invariant.v`, `InvariantArray.v` | Initial inclusion and every program-derived successor obligation establish a prefixed point and coverage of all reachable states. Nonleast invariants are accepted. Immutable primitive-array checking refines the generic checker; list conversion, bounded indices and exact annotation/reference visits are proved. | Supported source, loader, ISA and machine transformers must instantiate the explicit containment and inclusion premises. The extracted generic helper is not yet the CLI's machine invariant checker. |
| `Count.v`, `CountArray.v` | All-prefix counter bounds, decreasing ranks on uncounted transitions, finite path-length bounds, and a checked array refinement. | Actual machine executions must map to this graph; local machine transfers must terminate. |
| `CountFlow.v`, `CountFlowArray.v` | A supplied node projection is checked at every node, entry and transition. Epsilon edges preserve the flow vertex; counted edges match the indexed flow edge's endpoints. Every count prefix yields a flow prefix with the same traversal counts and graph charge. Completed prefixes obey the checked LP bound. | Establish that the count graph and completion locations cover the admitted program and that graph charges dominate its calculated timing. |
| `Flow.v`, `FlowArray.v` | Exact primal feasibility, multiplier signs, dual feasibility, objective equality and an upper bound for every feasible flow. A completed graph path maps to feasible flow under its checked capacities. | Machine-to-graph identity and sound timing charges. |
| `NetworkTU.v`, `NetworkIntegral.v`, `NetworkOptimal.v`, `NetworkFlowIntegral.v`, `FlowIntegral.v`, `FlowArrayIntegral.v` | Incidence-matrix TU, closure under signed copies and bound rows, integral TU basis solutions and existence of an integral optimum attaining the exact objective accepted by the sparse flow checker. The optimal-basis existence theorem is reused from the ported Coq-Polyhedra subset, with proved numerical and graph adapters. | No remaining integrality premise for this checked network formulation. These results do not require each feasible or optimal witness to be integral and do not supply machine-to-flow correspondence. |
| `LRRepresentation.v`, `LRBoundDomain.v` | Representation-induced adjunction and best abstraction for supplied rational bounds. The context calculation factors through that representation, with its own proved adjunction. Principal bounds retain their numerical meaning; finite joins are maxima. | This semantic completion is chosen here, not attributed to the paper. Best abstraction concerns supplied bounds, not equality with actual execution times or interleaving analysis. |
| `LRSemantics.v`, `LRStateDomain.v`, `LRAbstraction.v`, `LRHistoryEmbedding.v`, `LRScheduledEmbedding.v` | Service-derived local clock/envelope transitions; complete lower-set pair domain; state adjunction; `alpha . F . gamma <= F#`; initialization, finite composition and fixed-point coverage of nonleast invariants; rounded diagonal abstraction. The FIFO-history adapter derives ownership and completion premises. Whole finite schedules preserve that history under explicit arrival/idle alignment, with a proved computed clock bound. No checker is a premise. | Consolidate the paper's maximal-period interpretation; connect actual pipeline/cache/control events and potentially pending operational traces. The local service relation overapproximates coherent streams and does not itself prove termination. |
| `LRService.v`, `LRArithmetic.v`, `LRHistory.v` | Finite request histories are partitioned into virtual busy periods. Ownership, the cumulative arrival-demand condition, strict period gaps and prefix completion are derived. With positive sizes, FIFO and the LR service premise on the whole owning period, every existing finish is bounded by the recurrence. Translation and outward rounding are proved. | Connecting implementation events to those histories and completing the equivalence to maximal busy intervals in the paper. Finite histories with supplied finishing times alone do not prove termination. |
| `LRCompletion.v` | A pending-service lower bound guarantees sufficient work by the calculated deadline, without assuming a finishing time exists. A work-to-completion implication then gives completion. | LRPendingStreams discharges the implication for growing event observations; LRPendingWork and LRStreamRecurrence connect it to the recurrence block. Establish their machine interpretation and the pending-service model contract. |
| `LRClock.v` | Joint clock/envelope induction, rounded charges and whole-history timing domination under the stated scheduling recurrence. | Pipeline scheduling, event alignment and history preservation. |
| `LREvidence.v` | Local checking of supplied LR envelopes against independently supplied arrival, previous-envelope and size bounds, with nonleast envelopes allowed. | The machine consumer must derive these local inputs and connect them to its service/history premises. The numerical component CLI's `LR_PARAMETERS` result alone makes no timing-evidence claim. |
| `LRCache.v`, `CacheLRU.v` | Must-hit soundness, the prototype's conservative aging update against exact LRU, join laws, immutable instruction values and coordinated-history miss domination. Finite bucket update correspondence includes first-occurrence removal under unique addresses. | Haskell container/encoding correspondence and reachable slot transitions realizing local cache events. |
| `LRFetchSemantics.v`, `LRFetchLRU.v`, `LRFetchAlignment.v` | Actual cache accesses derive LR requests. Concrete LRU and conservative must operations preserve cache/clock/envelope containment. Per-occurrence delay order, exact round/miss accounting and retimed composition permit distinct actual and calculated request histories. | Connect the admitted machine's task states and completion observations to these events; control execution rounds must remain explicit. |
| `PipelineSchedule.v`, `PipelinePrefix.v` | Occupancy, oldest-ready arbitration, resource reservations and unit tail stages derive the max/add scheduling equations. Timing is monotone in fetch delays and resource conflicts. The ordered access/retirement prefix follows independently of hit bits, including fetch-before-retirement ties. | Ordinary finite segments supply the schedules used by the control projection below. Reachable task/resource-mask invariants and instruction resource extraction remain separate. |
| `PipelineEventOrder.v`, `PipelineEmission.v`, `PipelineEmissionPrefix.v` | Round/phase order, sorted-permutation uniqueness, exact observation membership and no duplicate occurrences. Local issue/retire emission derives the timestamp-sorted word and round coherence. Restricting to `min(count, endpoint+3)` preserves emitted rounds and the operational trace, without classifying future fetches. A finite emitter exists for each operational timing trace. | Connect reachable Haskell task/slot transitions to the local clauses. The emitter is a semantic construction, not a consumer complexity result. |
| `LRFetchSnapshots.v`, `PipelineSnapshotAdmission.v` | Occurrence-indexed post-fetch snapshots compute retirement joins. Exact live support proves successful expansion for emitted ordinary rounds from an empty table; a general sequence theorem preserves correctly supported pending tables. | Establish the admitted machine's occurrence bookkeeping, snapshot initialization and control flush/renaming correspondence. |
| `LRFetchClassification.v`, `LRPipelineObserved.v` | Cache lookups derive fetch labels. Admission preserves existing finite service/cache runs over emitted events, with snapshot success derived. The observed ordinary-segment theorem proves clock/envelope containment from local runs and schedules using those labels on the issued prefix; global coherence, classification equality and endpoint coverage are derived. The LRU corollary discharges cache laws and rounding. | Compatible operational schedules, reachable task/slot and ISA integration, and control boundaries. Finite-run instrumentation does not prove pending-request completion. |
| `LRObservedCoverage.v` | Classified occurrence IDs match emitted IDs, and every selected endpoint lies within the actual/must hit list. These facts discharge the classification interface's indexing premises. | Requires operational scheduling, local emission and snapshot expansion; it makes no separate schedule or service-existence claim. |
| `PipelineControlTasks.v` | Metadata projection of the gate and flush: no fresh issue while selected is pending; only selected ownership survives flush. Flush retains cache values and request-finish projections; gated Ready/old-Done slots instead import the current cache. Live ownership survives these rounds. The driver stops before another round and completes an isolated stage in 4/3/2/1 logical steps, permitting target/finish updates. Redirect comes from selected Done. | Actual stage, resource-mask and ISA correspondence. Draining starts after the first selection round and flush. The rank is not a physical WCET or an instruction cost. Arbitrary three-slot vectors are not admitted as reachable. |
| `LRControlSnapshots.v`, `LRControlBoundary.v` | Phase-aware ownership distinguishes old Done slots from the selected unsynchronized completion. Task flush derives snapshot-table discard without erasing cache effects. Selected synchronization computes its join once, permits fresh issue, retains the entire concrete LR state and composes with a subsequent cache/service run. | Incoming task/snapshot and cache agreement must be established for reachable machine states. These boundary-only theorems require coverage after elapsed control rounds; the following composition instead proves control-completion coverage from the segment entry. |
| `PipelineControlTiming.v`, `LRControlWords.v`, `LRControlTiming.v` | Scheduler-derived control phase and stage rank give the total completion rounds. Local prefix emission admits snapshot expansion; younger ownership is discarded while prior accesses and LR history remain. Common resource words, cache-derived delay order and LR service derive endpoint coverage from entry coverage. The LRU corollary discharges cache laws and rounding. Suffix lengths need not be ordered. | Finite ordinary extensions and cache-compatible classifications are premises. The causal adapters below now prove selected scheduling/cache observations across update-before-discard; connect them to Haskell task/resource states and actual stage/ISA operations. Pending-service completion remains separate. |
| `LRPipelineTiming.v` | Finite ordinary-segment composition derives common cache operands, per-occurrence delay order, retirement-round domination and LR clock/envelope containment. The rounded LRU corollary discharges cache laws; local-emission and classification modules now derive its observation premises. | Connect the local products to admitted task/ISA semantics and control boundaries; the component theorem is not the full machine acceptance theorem. |
| `LRPendingEvents.v`, `LRPendingOwnership.v` | Arrivals and departures are separate. Positive sizes and FIFO derive owner-prefix completion from completed-owner service; the explicit pending-service guarantee supplies an actual departure by the calculated deadline. Arrival-only partitioning computes owner IDs/base and preserves annotations under prefix extension. A bridge to the existing finite partition is valid for every legacy finish-field assignment. | Establish FIFO, causal/coherent event prefixes and catalogue coverage from the unified machine. Prove the exact maximal-period paper correspondence separately; the pending guarantee is an explicit independent model requirement, not inferred from completed periods. |
| `PipelineObserved.v`, `LRPrefixProduct.v` | Executable finite observations contain no future decode/retire times. Preservation, capacity, phase ordering and causal guards are proved. Existing schedule guards have exact past-only adapters. The calculated cache product derives current fetch labels, successful issue-before-retire expansion and live snapshot support. | Full task/slot realization and actual-versus-calculated prefix timing composition remain; the selected local observation adapter is proved below. The history lists are proof constructions, not a claimed linear consumer implementation. |
| `PipelineSelectedPrefix.v`, `LRPrefixControl.v` | Past events determine the selected phase. A gated update commutes observationally with isolation/discard; younger decode cannot affect selected progress or retire ahead. The derived driver emits exactly its remaining idle rounds and one selected cache synchronization, removes ownership once, and preserves the LR block. The initial control publishes its sole fetch first. | Instantiate source slots, stage updates and publication order; relate independently timed actual/calculated prefixes in the total timing argument. Rank alone does not compare their suffix lengths. These finite semantic drivers are not consumer convergence or unfolding. |
| `LRPendingStreams.v` | Arrival observations can grow without a finite global catalogue. Computed owner annotations remain stable; later owner work cannot supply service while the selected request is pending. FIFO, positive sizes and the explicit pending-service contract derive an actual departure witness. | Establish coherent, causal, correctly ordered machine events and the pending-service model; prove the separate maximal-period paper correspondence. |
| `LRPendingWork.v`, `LRDepartureIdentity.v`, `LRStreamRecurrence.v` | Stable request IDs give exact owner-prefix/partition block equality. Coherent departure observations with unique IDs give immutable events. Pending service supplies a causal departure by the existing max-plus recurrence; each matching observed departure satisfies the local service transition and calculated abstract transformer. Nonleast incoming abstractions are allowed. | The executable ordinary core now derives request identities, owner FIFO and clock alignment and composes finite prefixes. Extend this to the full supported machine; departure admission and pending service remain explicit model premises. The zero-origin recurrence adapter requires nonnegative arrivals and latency. Its bounded local service horizon does not establish the paper's whole-period endpoint. |
| `MachineOwnership.v` | Executable structural admission is equivalent to `frame_wf`; arbitrary structurally valid alternatives need no reachability witness. Flush, supported occurrence-rank compression and common-clock translation preserve structure, paired snapshots, derived reservations and elapsed differences. | This is a frame layer, not full `machine_wf`. Connect image/effects to decoded instructions; preserve all machine fields and external selected identities, pending effects, tables and LR histories together. |
| `MachineInstructions.v`, `MachineGuards.v` | Numeric ALU containment reuses the word/bit/shift proofs, adds SMULL, separates buffered reads from current explicit writes, and defines shared read/write/dependency keys. Signed comparison projections are calculated backward; feasible concrete operands survive refinement and complementary cases cover the signed comparison. | Integrate tagged values, complete flag/guard routing, memory, loading and CFG semantics; mandatory successor-PC retirement bookkeeping is outside the explicit-write projection, and numeric PC results alone do not authorize a control-flow edge. These modules do not introduce a new source admission profile. |
| `MachineRetirement.v` | One immutable typed image supplies numeric/B/BL execution and reservation names. Retirement installs the calculated target in both architectural PC and task target; continuation equality only filters that result. Containment and preservation cover explicit writes plus the mandatory PC update. | Prove stored sequential `taskNextPc = occurrence address + 4`, typed-image/source decoding, target alignment/image membership, calling continuations and full tagged state semantics. Range/equality checking alone does not establish a valid CFG edge. |
| `Certificate.v`, `CertificateFlow.v` | Charge telescoping and composition of a covering calculated history with the checked flow bound. | Construct that history from the admitted machine execution; do not assume a bound on every individual actual response. |
| `Wire.v`, `NumericalBridge.v` | Extracted component decoding, positive rational denominators, indexed component checks, mathematical numerical conversions and measured obligation bounds. | Full program/model/certificate decoding and the final format 3 interface. |
| `MathCompBridge.v` | Exact bidirectional integer/rational conversions between Stdlib and MathComp, arithmetic and order preservation, roundtrips and integral-value transport. | These proof-only conversions do not replace the extracted arbitrary-precision runtime representation. |
| `RegisterIdentity.v` | Canonical register identity, aliases, normalized lookup/update and occurrence-relative PC operands. | Translation of source operands and the full state/transformer integration. |
| `Word32.v`, `WordBits.v`, `WordShifts.v` | Signed-word conversion, `machineRange` containment, interval joins/orders, modular arithmetic, actual common-prefix known-bit AND/OR/XOR/BIC calculations, and immediate/register-controlled shifts. | Full value tags, guards/flags, decoder and instruction composition. |
| `WordMemory.v` | Numeric storage projection: uninitialized words remain reachable, definite stores replace a cell, uncertain stores retain both alternatives, and byte-to-word index checks imply alignment and bounds. | Full tagged values, provenance, stack layout, source loading and bounded-array representation. |

The powerset of concrete states supplies the semantic complete lattice.
Finite annotation tables are representations, not asserted to be complete
lattices themselves. Generic semantic premises are theorem arguments; they are
not project axioms and do not constitute a proof of the Haskell implementation.

## Exact arithmetic and sparse work

The executable uses arbitrary-precision integers and exact rational operations.
Haskell serializes finite `Double` witnesses as their exact binary rational
values. This adapter is untrusted: the extracted checker verifies the result.
Rational witnesses need not be integral. The separate TU and optimal-basis
development proves existence of an integral optimum for the accepted network
formulation, including when the submitted optimal witness is fractional.

Dense indices are checked before acceptance. Coverage and projection lookups
are guarded before access; the existing sparse flow scan can perform total
primitive-array reads/updates while accumulating a failed check. Array conversion checks both
mathematical index capacity and actual allocated length. Column permutation
checking uses a seen array; balance accumulation scans each flow edge once.
List versions remain specifications and are not on the extracted checking path.

With V annotations, D counter dimensions and E count transitions, the count
checker records D + VD + ED local inequality visits after shape validation.
The rank checker records E visits. The count-to-flow projection checker records
V + numberOfEntries + E visits and uses checked primitive arrays for node and
flow-edge lookup. The flow checker records one visit per edge and one per
vertex; conversion, graph and dimension validation are additional linear scans.
The generic invariant helper visits each annotation and each supplied coverage
slot once on acceptance; local transformer, inclusion and allocation costs are
separate. The dense count evidence can itself be large: this is linear in the
explicit local obligations, not necessarily in source size.

Component transport version 2 adds the checked count-to-flow projection and
reports `COUNT_FLOW` and `COUNT_FLOW_VISITS`. Version 1 component packets are
not accepted. The Haskell adapter reserializes existing reference certificates
into the new component transport; this does not change the v21 reference
certificate format or introduce the future format 3 verified profile.

These are proved operation counts for those component scans, with array,
arithmetic and operand bit costs separate. The end-to-end bound
`F(source) + decode + O(S_local + nnz(A) + m + n)` still requires the source and
machine instantiation, decoder accounting and the remaining array-interface
refinements. No optimizer, determinant enumeration or fixed-point iteration is
included in component execution.

## Trust and licensing

Project proof statements contain no `Admitted`, project `Axiom` or hidden
machine-semantic assumptions. `rocq check` validates compiled proof terms.
Primitive arrays and Uint63 use the specifications exposed by Rocq's standard
libraries; these appear explicitly in the assumptions report. The build also
produces `logical-assumptions.json` and fails on a dependency outside the exact
allowlist in `assumptions.json`. MathComp and Stdlib supply established
mathematics and their logical dependencies.

Execution additionally trusts Rocq extraction, the documented extraction
bindings, the OCaml compiler/runtime, Zarith/GMP, Rocq's persistent-array and
Uint63 runtime implementations, and file/process I/O. `NumericalBridge.v`
establishes the mathematical conversion laws; it does not verify those C or
OCaml implementations. Naturals use nonnegative Zarith values, semantic
integers remain unbounded, and native indices are used only after range checks.
Resource exhaustion returns an unsuccessful `Unknown` process result.

In the current combined CLI, Haskell still checks source/model identity,
loading, CFG construction, local machine transitions, inclusion and charges.
Those **consumer** operations remain outside the extracted proof boundary.
Numeric component acceptance alone does not remove them from the whole-result
trust boundary. The untrusted Haskell serializer cannot establish a semantic
premise merely by emitting a value or a success flag.

New project code is BSD-3-Clause under `formal/LICENSE`. The ported
Coq-Polyhedra subset retains its CeCILL-B license and source notices under
`vendor/coq-polyhedra/`; its simplex proofs are not extracted into the consumer.
Dependencies retain their own notices and licenses; see `reuse.json` and `notices/`. No Verasco,
VPL or NCCoq implementation has been copied into the checking kernel.
Distributing linked binaries must also satisfy the respective runtime-library
licenses; the BSD declaration does not relicense them.

## Completion gate

Do not introduce a verified-LR certificate profile or `Accepted(B)` WCET result
until program/model identity, initialization, all accepted transformers,
program-derived successor coverage, count interpretation, progress, timing
history domination and execution-to-flow containment are connected in one
theorem. Full format 3 certificates must then be regenerated. The component
transport here is deliberately a different, explicitly component-only schema.

The current counter certificate language uses constant upper-counter rows at
each count-graph node. Such rows cannot satisfy a cycle containing an increment;
the decreasing control ranks exclude wholly uncounted cycles. Consequently,
bounded loops currently need expanded count evidence. This is a limitation of
the certificate language and checker as well as the producer. Compact cyclic
loop arguments require richer relational evidence, separately from invariant
stabilization. A closed invariant alone does not supply a traversal bound.

The component transport links numerical count bounds to LP capacities and now
checks the count-transition projection into the supplied flow graph. The
theorem `Wire.accepted_component_completed_count_bound` composes that checked
projection with count bounds and exact sparse LP checking for arbitrary packets.
Neither graph nor its charges are yet derived from the program inside the
verified kernel. Program-derived obligations, terminal correspondence and
timing domination remain required before any whole-program verified result.
