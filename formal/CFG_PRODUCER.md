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
