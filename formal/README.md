# Mechanized semantics and certificate components

This project includes a **fully instantiated byte-level checker theorem
for the minimal collecting numeric model**, exposed as `--profile collecting-numeric`. See
[the collecting profile](COLLECTING_PROFILE.md) for its exact scope and proof
chain. Format-3 decoding, indexed checking and explicit `--verify`
integration are implemented. The existing Haskell v21 consumer remains the
development reference. `--formal-components` adds extracted Rocq numerical
checks to that route; it does not label a result as verified WCET.

The restricted assembly frontend now composes verified lexing, Menhir parsing,
full-input consumption and loading with that same theorem. It is exposed as
`--profile collecting-assembly`, with a distinct format-3 profile and independent
image-base/entry model fields. See [assembly usage](../docs/COLLECTING_ASSEMBLY_USAGE.md).
The extensions described historically below retain their own stated scopes;
the new frontend does not add control flow, memory accesses or LR timing.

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

The finite-program extension defines a separate, explicit ordinary profile.
`MachineProgram` constructs its immutable image from an independent dense list
of admitted numeric instructions, validates the entry and exit addresses, and
stops only at the declared exit with every slot reusable. The final retirement
publishes its architectural and clock effects before that boundary can stop.
The unrestricted round core remains available; image exhaustion in that older
interface still permits idle ticks.

`MachineRoundTotality` derives preparation success from current admission and
fetch support. `MachineRoundProgress` derives strict live-stage progress from
the actual arbitration and dependency rules. `MachineProgramProgress` combines
this with the finite source cursor: the natural rank
`5 * remainingInstructions + remainingStageWork` decreases on every completed
nonterminal round. The coefficients count logical work, not time or instruction
charges. They do not establish loop bounds or change the count-certificate
representation. These statements hold for every admitted core with the checked
cursor, independently of producer origin or reachability.

The completed-round and public-transition termination adapters combine that
rank with LR pending completion. The independent server obligation ranges over
generated prefixes; it is not a reachability requirement for annotations.
Public waiting states also need a proof-derived phase invariant: they retain a
nonterminal incoming core whose recomputed preparation has a request. Returning
`None` for polling is no transition and is not proof of completion. The terminal
predicate applies only to a drained boundary.

At that termination stage, the profile supplied an executable typed program
interface. Those modules alone do not establish source parsing/CFG or sequential
architectural correspondence, independently scheduled abstract timing, charges,
or the certificate acceptance theorem. Its list lookup has no constant-time
array or consumer complexity claim. No default consumer, Haskell admission,
certificate format or extracted component behavior is changed. See the
[finite-program audit](../audit/2026-11-01/machine-program/status.json).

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
The build also follows compiled `.glob` imports transitively against
`proof_layers.json`: generic checking cannot depend on machine/LR semantics,
independent LR mathematics cannot depend on the machine or certificate layers,
and the LP upper-bound theorem cannot depend on TU or integral optimization.
The generated `proof-layers.json` records the checked dependency graph. This is
an architectural audit, separate from logical kernel checking.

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

## Minimal collecting WCET proof — objective and current status

Recorded on 2026-11-02 following the agreed minimal end-to-end plan. The
byte-level acceptance theorem is now implemented in
`CollectingByteConsumer.collecting_bytes_accepted_sound`; its exact model and limits
are in [COLLECTING_PROFILE.md](COLLECTING_PROFILE.md). Format-3 decoding,
array refinement, fresh generation and explicit CLI integration are implemented.
The sequence below
records the objective; it precedes the broader assembly/control/memory and
LR integration milestones.

Prove and extract a complete consumer for independently supplied typed,
straight-line numeric programs. Retain interval registers, a must instruction
cache, the existing five-stage/three-live-slot pipeline rules and collecting
alternatives. When the must cache cannot establish a hit, derive both hit and
miss successors and preserve their complete future-relevant configurations.
Prove direct same-case transformer containment; the first profile does not
depend on substituting a miss execution for a concrete hit execution.

The first service model supplies an independent bounded local-memory contract.
This is not inferred from a uniform per-request LR response bound. LR service
embedding and the existing forced-miss reference remain separately reviewable;
their current proofs and counterexamples are preserved.

Implementation and proof sequence:

1. Freeze independent program/model inputs, initialization, admission and the
   drained terminal state. Use completed logical-round boundaries, absolute
   clocks and source-index occurrence identities initially. Local transfers
   include completion of their blocking service. Intermediate annotations can
   contain nonempty pipelines and unreachable but well-formed alternatives.
2. Implement the collecting cache/pipeline successors, sharing instruction
   effects and resource masks. Prove initialization, sufficient inclusion and
   successor containment for every represented state of every admitted
   annotation. Retain arbitrary nonleast inductive invariants.
3. Instantiate the existing immutable invariant checker and fixed-point
   induction. Derive every successor obligation in the kernel, including both
   cache outcomes where required; evidence cannot omit an alternative.
4. Adapt numeric progress and local service completion to maximal-execution
   termination. Derive charges from completed rounds and service events, with
   overlap accounted for. Connect machine executions to the existing count,
   flow and exact LP checker composition; do not rebuild those generic proofs
   or replace pipeline timing with per-opcode constants.
5. Extract program/model/certificate decoding and all semantic checks into a
   distinct format-3 numeric profile, integrated through `--verify`. The
   producer and optimizer remain untrusted. Promote acceptance only after
   proving that acceptance of arbitrary evidence implies termination within
   the returned bound for every maximal admitted execution.
6. Kernel-check proofs, inspect assumptions, test extraction and fresh
   certificates, and preserve semantic counterexamples. Check one visit per
   explicit obligation; account separately for domain operations, decoding
   and arithmetic bit costs. Explicit alternatives may enlarge evidence;
   exhausted budgets return `Unknown` without dropping obligations.

Assembly, branches, loops, calls, data memory, flags, indirect targets, LR
integration and certificate compression follow this first complete profile.
No Sail migration, controller implementation or physical-hardware
correspondence is part of this objective. Existing implementation-status
entries below describe the preceding LR/forced-miss baseline. Its independent
scheduling obligations do not remain premises of the new collecting theorem.
They also are not discharged by it.

## Implemented proof boundaries

The following historical/component inventory describes the LR route unless
explicitly stated otherwise. The current collecting numeric instance and
its completed acceptance theorem are documented separately above; statements
below about missing machine instantiation continue to apply to the LR route
and to any broader LR-enabled consumer, not the restricted collecting profile.

The reusable-interface iteration preserves the 178-module ordinary-program
baseline and starts milestones A/B of the approved modular proof plan.
`SemanticInterfaces` packages structural semantics separately from environmental
progress; its invariant adapter reuses the existing immutable checker and
fixed-point induction. `ServiceInterfaces` separates an adjunction, transformer
containment and pending completion. `LRServiceInterface` and
`MachineProgramInterface` instantiate these interfaces with existing proofs.
They do not introduce assumptions about producer correctness or leastness of
supplied annotations.

Stronger phase ordering, contiguous live serial ownership, exact-cache capacity,
resource separation and operand lifetime are now proved from ordinary
transitions. Source-aligned retirement executes the corresponding typed
instruction; terminal completed runs agree with sequential numeric execution.
Actual public paths also derive their occurrence-owned cache snapshot tables.
Clock translation preserves the complete LR history invariant
using an explicit translated origin, as well as elapsed differences.
Independent actual/calculated schedule correspondence remains open.
Consequently milestone C's typed numeric WCET
acceptance theorem and format-3 executable route are **not yet implemented**;
the current component consumer remains the reference route. Assembly, control,
memory/calls and general CFG extensions still follow that first complete profile.
The source-prefix relation used to prove sequential execution is proof-only
execution instrumentation. It is not an annotation admission requirement.
`MachineProgramComposition` now supplies the public/completed-run adapter:
beginning a pending request leaves the projected completed prefix unchanged;
tick and resume contribute their actual service events. Every maximal public
numeric execution therefore terminates with the full sequential source result,
under the explicit pending-service contract. The LR embedding also covers
every public prefix, including open requests and nonempty entry histories,
along that prefix's derived event word. It does not yet compare an independently
scheduled calculated execution.
The [modular-interface audit](../audit/2026-11-01/modular-interfaces/status.json)
records the source snapshot, assumption inventory, dependency boundaries and
component-runtime validation for this increment.

`MachineRoundObservations` derives issue capacity, the decoded frontier and
source-resource reservation guards from executable states. `MachineResidualSeed`
records entry phases without inventing past timestamps. A well-formed entry
with a pending MEM task disproves direct reuse of the empty-start canonical
schedule theorem; this is an interface mismatch, not a timing-anomaly witness.
`MachineResidualSchedule` now defines that entry-aware scheduler from live
phases and immutable instruction resources. `MachineResidualProjection`
derives its complete finite run from actual admitted machine prefixes,
including nonempty entries and public prefixes ending in Await. The kernel's
issue, decode and retirement decisions agree up to physical slot permutation;
an open request contributes no completed logical round. This closes actual
prefix realization. A common event word and finishing-time domination for
independently evolving actual and calculated executions remain open.

`NumericInputWire` decodes separately supplied typed numeric program and model
streams. Successful decoding preserves literal instructions, aliases, exact
rationals, initial registers and the program-derived image, with full-input
consumption and admission. Malformed representations are invalid; unsupported
versions/instructions are unsupported. This input transport version 1 is
separate from certificate format 3 and component format 2. Its standalone
extraction test does not expose a verified WCET CLI route. Repeated bounded-size
parsing scans are charged to the separate decoder cost; linear byte decoding
and checking budgets are not yet proved.

The [numeric-prefix/input audit](../audit/2026-11-01/numeric-prefix-input/status.json)
records this subsequent proof snapshot and the separate decoder extraction
tests. The earlier interface snapshot remains independently reviewable.

The [residual-prefix audit](../audit/2026-11-02/residual-prefix/status.json)
records the subsequent actual-prefix realization. Its manifest distinguishes
reused compilation artifacts from the complete repeated kernel and assumption
audits; it does not claim a new clean compilation of unchanged modules.

The [semantic-adapter audit](../audit/2026-11-02/semantic-adapters/status.json)
adds three bounded results. `MachineResidualStartup` calculates the exact
first-retirement observations of an admitted canonical entry seed, independently
of future cache choices. Its source-availability premise and the remaining
canonical-seed adapter are explicit. `MachineResidualSnapshots` derives source
event words and successful must-snapshot instrumentation from actual prefixes;
calculated retirement operands can replace concrete payloads without changing
that actual LR run. `MachineClockOperations` recomputes successful blocking
transitions under coordinated clock/input translation and preserves their
publications and elapsed differences up to rational equality. These results
do not yet prove the complete independently scheduled timing comparison.
The audit repeats the complete kernel check, checks new statement assumptions,
and records reuse of unchanged compiled objects and prior assumption reports.

| Component | Established result | Remaining instantiation |
|---|---|---|
| `SemanticInterfaces.v`, `ServiceInterfaces.v` | Machine-independent structural/progress records; arbitrary admitted-annotation containment obligations; immutable invariant-checker reuse; separate service adjunction, transformer and completion laws. | Supply all concrete machine annotation operations and their containment proofs. These records expose obligations; they do not discharge them by definition. |
| `LRServiceInterface.v`, `MachineProgramInterface.v` | Concrete LR embedding and pending-completion adapters; finite numeric program interface with executable correspondence, scoped progress, maximal drained completion and no infinite successful run. | Independently scheduled timing and invariant/count/charge instantiation. Logical transition count is not elapsed time. |
| `MachineRoundOrdering.v`, `MachineRoundPrefix.v`, `MachineRoundOwnership.v`, `MachineRoundOwnershipTransitions.v`, `CacheRepresentation.v`, `MachineRoundExactCache.v`, `MachineStructuralInvariant.v` | Phase/age order, direct decode/retirement observations, contiguous live serials, exact finite-capacity LRU and their preservation. Structural components compose without a reachability premise. | Scheduler observation realization and executable abstract cache admission. Exact-cache finite-list uniqueness checking is currently quadratic; no linear consumer claim is made for it. |
| `MachineOperandProvenance.v`, `MachineRoundReservations.v`, `MachineOperandInvariant.v`, `MachineNumericInvariant.v`, `MachineProgramOccurrences.v`, `MachineProgramRetirement.v` | Derived EX/MEM resource separation, captured source-read lifetime, current-state numeric evaluation at retirement, source serial/address alignment and full published register-file effect. Local preservation covers arbitrary consistent states without a reachability premise. | Instantiate concrete abstract-annotation operations and independently scheduled timing; extend beyond the ordinary numeric ISA. |
| `MachineProgramSequential.v`, `MachineProgramComposition.v` | An independent sequential source-prefix relation is deterministic; completed rounds preserve architectural correspondence. Public paths project to completed rounds without completing open requests. Maximal public numeric executions terminate with the full typed source result under the service contract. | Connect architectural correspondence to invariant/count/charge checking and independently scheduled timing. The source-prefix witness is not required for annotation admission. |
| `MachineRoundObservations.v`, `MachineResidualSeed.v`, `MachineResidualSchedule.v`, `MachineResidualProjection.v` | Derived local guards and entry phases; every admitted source-aligned finite actual/public prefix realizes the executable residual scheduler, with exact issue/decode and retirement agreement up to slot permutation. No past timestamps, future completion or compatible schedule is supplied. | Entry-aware common event words and independently scheduled actual/calculated timing domination. Logical round counts are not elapsed time; actual cache classifications are derived, not assumed equal to calculated classifications. |
| `MachineResidualStartup.v` | An admitted canonical 1–3-task seed and sufficient remaining source determine its first-retirement round and preceding nonidle fetch word. Future cache bits and resource masks may differ. The computed prefix realizes the executable residual scheduler. | Derive the canonical representation from arbitrary admitted machine seeds; extend to successive retirements, source exhaustion and the actual/calculated entry relation. Shared entry phases here do not establish that relation. |
| `MachineResidualSnapshots.v` | Actual source-tagged event words, successful computed must-snapshot expansion from arbitrary owned live-entry support, and preservation of an actual LR run under calculated retirement payloads. | Common nonidle words and finishing-time domination across independently scheduled executions. Snapshot support is not cache containment; concrete and must values are not equated. |
| `NumericInputWire.v` | Exact typed instruction/program/model decoding, two-way instruction-token correspondence, full consumption and successful admission; separate extracted smoke tests. | Format-3 certificate decoding/binding, budgets, complete verified consumer and CLI integration. This is not an assembly parser or a WCET acceptance result. |
| `MachineSnapshotProvenance.v` | Exact live snapshot support; actual fetch inserts its computed cache, retirement reads/removes its owner's entry, Await retains the incoming table, and every actual successful public path has a corresponding ghost-table path. | Independent actual/calculated scheduler realization and abstract snapshot inclusion. Ghost tables are proof instrumentation, not new runtime fields. |
| `LRNormalization.v`, `LRHistoryNormalization.v`, `LRRoundNormalization.v`, `MachineClockNormalization.v`, `MachineHistoryNormalization.v` | Common-clock translation of LR envelopes, owner partitions, pending traces, FIFO and service; the complete machine LR-history invariant transports with its explicit origin. Elapsed differences, cursor and structural fields are preserved. | Complete operational normalization correspondence and separate abstract occurrence renaming. The current concrete issue number remains the program cursor. |
| `MachineClockOperations.v` | Every successful preparation and blocking begin/resume transition has the corresponding result under a common clock/input translation. Architectural/cache publications are identical and LR coordinates agree under `Qeq`; elapsed differences are preserved. | This is one-step successful-transition correspondence, not a finite-run bisimulation, converse/failure transport or abstract occurrence renaming. The origin must not exceed the incoming clock. |
| `MachineProgram.v`, `MachineRoundTotality.v`, `MachineRoundProgress.v`, `MachineProgramProgress.v`, `MachineRankedRuns.v`, `MachineProgramTermination.v`, `MachineProgramPublicTermination.v` | Independent dense ordinary program image, explicit drained exit, successful preparation and decreasing logical-work rank. LR pending completion supplies local progress; ranked executions exclude infinite successful steps and support maximal-execution completion. Public Await consistency is derived from actual transitions. | Straight-line numeric profile only. Broader assembly/CFG/control/memory semantics, timing charges, machine invariant instantiation, array refinement and extracted acceptance remain open. The server contract and observation assumptions remain explicit. |
| `MachineRoundValues.v`, `MachineRoundStructure.v`, `MachineRoundCache.v`, `MachineRoundPreservation.v`, `MachineBlockingPreservation.v` | Every successful ordinary preparation preserves existing core admission; checked identities, exclusive stages, valid word files, captured operand ranges and exact result buffers are retained. Global/saved cache age/value predicates are preserved separately. Public transitions and finite runs retain these representation properties alongside the LR history. The structural extensions above add phase order and exact-cache capacity. | Operand/snapshot integration for broader instructions and abstract annotations, unsupported semantics and full consumer admission. Representation consistency is not reachability; the separate finite-program profile supplies restricted progress. |
| `MachineRoundCore.v`, `MachineBlocking.v`, `MachineBlockingSoundness.v`, `MachineRoundFetch.v` | Ordinary numeric three-slot rounds derive instruction effects, hazards, requests, cache events and retirement. Generated request histories establish sequential LR alignment and FIFO. Pending service gives bounded resume; finite executable runs inherit LR abstraction and coordinated must-cache bounds over their computed event word. | Independently scheduled abstract timing, broader control/flags/memory and CFG progress, cache-key correspondence with the Haskell reference, concrete invariant operations and consumer integration. The new rows above strengthen the restricted numeric machine universe. The pending-service and departure-observation contract remains explicit. |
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
| `LRFetchSnapshots.v`, `PipelineSnapshotAdmission.v` | Occurrence-indexed post-fetch snapshots compute retirement joins. Exact live support proves successful expansion for emitted ordinary rounds from an empty table; a general sequence theorem preserves correctly supported pending tables. | Connect the ordinary machine snapshot provenance above to abstract snapshot expansion and independently scheduled timing; complete control flush/renaming correspondence. |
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
