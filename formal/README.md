# Mechanized semantics and certificate components

Current execution uses the standalone [OCaml tools](../ocaml/README.md).
The Haskell prototype, Cabal tests and CLI adapters were retired from Git on
27 November 2026. References to their flags below describe historical milestones,
not current commands. Use `python3 formal/validate_cfg_profiles.py PROOFS OUTPUT`
for standalone profile validation in the pinned toolchain.

For the local register/control source acceptance corollaries, their precise
initial-state and service premises, see [local source soundness](LOCAL_SOURCE_SOUNDNESS.md).

For the resource-departure to CFG refinement and its explicit LR premises, see
[LR resource refinement](LR_RESOURCE_REFINEMENT.md). The frozen local route is unchanged.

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

`CollectingJoint` additionally connects architectural source agreement,
terminal register/cache/pipeline containment and the clock bound for the same
maximal local run, at both numeric and assembly byte boundaries. Empty code
retains its row-free canonical certificate. This completes the straight-line
prerequisite of the backward-loop task; `CMP`/`BNE` pipeline execution and the
cyclic-source certificate remain open, as detailed in the collecting profile.

## Standalone assembly loop bounds

### Independent value-analysis producer

`AssemblyValueSemantics` now holds the sequential ADD/SUB-immediate,
CMP-immediate and direct BNE/BEQ semantics shared by value analysis and count proofs.
`AssemblyValues` reuses the existing canonical register identities and proved
signed Word32 interval operations. Its state consists only of a static PC,
register intervals and an exact stored zero flag. Alternatives with different
flags stay separate; CMP splits the compared interval into equality, below and
above the signed Word32 interpretation of its immediate. Later ordinary ADD/SUB writes preserve the stored flag, including
aliased writes. No cache, pipeline, LR, potential or traversal counter is used.

`AssemblyValueAnalysis.value_analyze` computes invariants by repeated propagation
over static program points, with interval joins or endpoint widening using zero
as an intermediate threshold. Every successful result passes the separate
`value_check`: initial inclusion and closure of every supplied row under every
derived successor. Only the declared exit may have no instruction. The theorem
`value_analyze_sound` covers every finite execution prefix from a represented
initial state; `value_check_progress` excludes unsupported stuck states inside
accepted annotations. Nonleast invariants are accepted. **Neither theorem
establishes a loop count or termination.** An infinite self-branch is a regression
case with a valid inductive invariant.

The source-facing tools now use `AssemblyValueThresholds.value_analyze_thresholds`.
It derives finite thresholds from each CMP immediate's signed Word32 value and
its neighbors, plus zero. Threshold widening is proved to contain both inputs;
its successful result still passes the same immutable `value_check`. The original
zero-threshold API remains available. No change to the value domain or its
concretization is needed. Thresholds are static source constants, not loop-count
assumptions, and are not consumed by the count checker.

The analysis budget is a number of propagation rounds, not an execution bound.
Exhausting it returns `None`/`Unknown`, never an unchecked annotation. The current
implementation uses finite lists and coverage searches; it does not claim the
linear-time array-checking complexity of the main certificate work. Widening
can lose useful value precision, particularly for wrapping accumulators. No
least-invariant or eventual-success theorem is asserted for this producer.

For the countdown, initial r0 in `[1,3]` yields `[1,3]` at the header and `[0,0]`
at exit. Initial `[1,1000000]` uses the same static row count and the same
20-round test budget, without unfolding a million executions. The accumulator
can widen to the full word range. Count/potential inference is a separate stage,
described below. The manually proved count instance is retained as a reference,
including its stronger termination and exact-count results.

The `AssemblyValueSource` adapter is shared with the count checker.
The value tool reports an invariant for its decoded typed image; the general
accepted-source correspondence is proved below. Unsupported memory,
calls, register-to-register comparisons, ordering branches, PC operands and other instruction forms return
`Unknown`. This does not change either WCET consumer profile.

After building the formal project in `BUILD`, run:

```sh
OPAMROOT=/tmp/wcetac-formal-opam opam exec --switch=wcetac -- \
  python3 formal/test_assembly_values.py BUILD
BUILD/assembly-values-runtime/wcetac-assembly-values loop.s 1 3 0 20
```

Arguments after the source are initial r0 lower/upper bounds, initial Z flag
(`0` or `1`), and the analysis-round budget. Other ordinary registers initially
range over all signed words. The typed Rocq API accepts arbitrary per-register
intervals. The executable prints checked invariant rows, **not a count or WCET**.

### Signed affine potential checking and bounded inference

`AssemblyAffinePotential` checks an integer affine form
`sum(c_r * register[r]) + offset(PC)` against independently checked value rows.
It verifies initialization and value closure, potential nonnegativity on every
row, the initial upper bound and the local inequality paying each selected
traversal. Register aliases are normalized and duplicate coefficients combined;
`affine_normalize_eval` proves that this preserves the expression. The checker
accepts arbitrary integer coefficients, with no two-register restriction.

Interval lower/upper bounds account for coefficient signs. On a nonwrapping
write, substitution yields the register difference, combining aliases before
bounding it; thus self-updates retain their exact weighted change. If wrapping
is possible, the checker bounds the weighted modular result minus the old
weighted destination using `value_shift_sound`. It never treats an overflowing
Word32 instruction as mathematical integer arithmetic. These bounds are
sufficient, not necessarily optimal for a relational domain: independent
intervals can lose precision across copies and signed wrap boundaries.

`affine_check_prefix_bound` reuses `PotentialCount.potential_prefix_bound`.
The counted quantity is visits to the supplied instruction PCs on every finite
prefix. Duplicate sites do not double charge. Counting a BNE instruction includes
both taken and untaken executions; it is not a taken-backedge count. No producer
or optimizer correctness premise occurs in the theorem.

`AssemblyAffineInference` proposes coefficient vectors and relaxes PC offsets.
The deterministic order is all 15 coefficient-one registers; then coefficient
-1, 2, -2 singles, each in register order; then distinct register pairs in
ascending register order with coefficients drawn in order `[1,-1,2,-2]`.
The default budget is 256 candidate checks, separately from value, offset and
progress budgets. The entire candidate family has 1740 entries; the default
therefore covers only a prefix and is biased toward earlier register pairs.
Every result is independently checked. Failure or budget exhaustion returns
`None`/`Unknown`; no inference completeness is claimed.

`AssemblyAffineProgress` composes count evidence with the existing independent
progress checker. `AssemblyAffineSource.affine_source_total_sound` connects
arbitrary supplied evidence to source termination, exclusion of infinite
executions and bounds on every maximal finite source execution. Its prefix-only
counterpart does not assert termination: zero-count divergence remains a
regression witness. Value stabilization never provides a traversal bound.

Existing `potential_check`, `potential_witness_check`, and their source and
progress APIs remain available as coefficient-one wrappers. The legacy
`potential_infer` still searches only coefficient-one forms; the command-line
producer now uses `affine_infer`. Exact-update compatibility lemmas live in
`AssemblyPotentialBase`; the active checker uses the proved affine inequalities.
Existing assignment evidence (copying r1 in `[1,3]` into r0, then counting down)
still proves a bound of three.

After building the formal project in `BUILD`:

```sh
OPAMROOT=/tmp/wcetac-formal-opam opam exec --switch=wcetac -- \
  python3 formal/test_assembly_potential.py BUILD
BUILD/assembly-potential-runtime/wcetac-assembly-counts loop.s 0 1 3 0 20 4,12 10 10 --candidate-budget 256
```

Arguments are source, initial register index and bounds, initial Z flag,
value-round budget, comma-separated counted PCs, offset-round budget and an
optional progress-round budget. `--candidate-budget N` controls coefficient
search. Repeated `--initial REGISTER LO HI` options constrain additional distinct
ordinary registers; unspecified registers range over all signed words. Repeated
initial-register declarations and malformed ranges are rejected. The wrapper
passes these independent initial assumptions to the kernel.

Output is `PrefixCountBound` or, with checked progress evidence,
`TerminatingCountBound`, with `SCOPE=sequential-assembly-source`, `COUNT_PCS`,
`BOUND`, coefficient lines, offsets and optional ranks. The legacy
`COUNT_PC` field is retained for one site and `POTENTIAL_REGISTER` for singleton
coefficient-one results.
The final check reloads the original source. The separately extracted checker
contains no value iteration, coefficient search, offset relaxation or optimizer.
No serialized evidence format or linear-time checker theorem is claimed; the
value checker still uses list-based coverage searches.

Regressions include a negative counter incrementing to zero (bound 3), two
counted sites per countdown iteration (bound 6), and two sequential loops
using a pair potential (bound 5). Tests also cover nonleast invariants, arbitrary
supplied coefficient 7, duplicate/aliased terms, invalid coefficients and bounds,
omitted successors, unsigned-sized literals, signed wrap and candidate budgets.
Neither nested-loop reset support nor general affine synthesis follows from
these examples; richer templates and memory remain future work.

### Nonzero equality guards and source-derived widening thresholds

`LoopCompareImmediate` compares the register with `word_wrap(immediate)` and
updates the stored Z flag. `LoopBranchEQ` and `LoopBranchNE` consume that flag;
ordinary ADD/SUB preserves it, even if the compared register is subsequently
written. The compatible `LoopCompareZero` constructor remains the decoding of
`cmp rN,#0`. Register comparisons and ordering branches remain unsupported by this legacy source tool; no
N/C/V flag semantics is claimed by this subset.

Source decoding and its declarative correspondence now cover the new forms.
Immediate admission retains `[-2147483648,4294967295]`; for example comparison
with `4294967295` tests equality with the signed word value `-1`. Mathematical
interval split endpoints may lie just outside the signed range; clipping makes
impossible alternatives empty instead of wrapping those endpoints.

Tests establish source count/termination bounds for incrementing to 5,
decrementing to 2, complementary BEQ/BNE control flow and zero-iteration entry
at a pretested limit. A limit of 1000000 uses the same value-row count, progress
cap and analysis budgets as the corresponding limit-5 example. The value checker
rejects omitted false/equal alternatives, and the count checker rejects stale
evidence after changes to the constant, branch sense or target. Signed boundary
constants, stored flags, modular literals and malformed operands are covered.
These results extend architectural loop bounds, not the WCET pipeline profile.

### Separate progress and terminating-count checking

`AssemblyProgress.progress_check` validates a nonnegative, bounded integer rank
at each represented PC. Every **uncounted** successor must strictly decrease
that rank. Successors are computed by the value transformer; a certificate
cannot omit an inconvenient successor. Counted transitions can reset the rank,
because the separately checked potential decreases by at least one there.
The declared exit must actually have no instruction.

The generic `CountProgress.counted_progress_decreases` lemma establishes strict
decrease of `(cap+1)*potential + rank` on every instruction transition. Together
with invariant closure and the existing progress theorem, the combined checker
`assembly_total_check` proves:

- `assembly_total_terminates`: a finite execution reaches the actual declared
  exit, with the selected-instruction count at most the supplied upper bound.
- `assembly_total_no_infinite`: there is no infinite admitted execution.
- `assembly_total_terminal_iff`: represented dead ends are exactly the declared
  exit, excluding unsupported nonterminal deadlocks and false exit labels.
- `assembly_total_maximal_finite`: every maximal finite execution reaches that
  exit and satisfies the count bound.
- `assembly_total_prefix_length`: every prefix has at most
  `(cap+1)*upper+cap` **architectural instruction steps**. This is a step count,
  not a timing constant, cycle estimate or WCET result.

These theorems quantify over arbitrary supplied invariant, potential and rank
evidence. They reuse the earlier generic well-founded rank and potential
theorems. No invariant-production, count-inference or rank-search correctness
premise is assumed. The pure extracted checking kernel contains none of those
search procedures; its independent tests now include rank/cap corruption,
false exits and zero-count divergence.

`AssemblyProgressInference` proposes ranks by bounded relaxation, checks them,
and composes the three separate stages in `assembly_total_analyze`. Its result
has corresponding termination, no-infinite-execution and maximal-finite-run
theorems. Exhausting the rank-search budget returns `Unknown`, not a partial
termination certificate. The current rank template requires the represented
uncounted-transition graph to be acyclic; some terminating programs need a
richer rank or a different choice of counted sites and remain unsupported.

Append a progress-search budget to request the stronger result:

```sh
BUILD/assembly-potential-runtime/wcetac-assembly-counts loop.s 0 1 3 0 20 12 10 10
```

This reports `TerminatingCountBound` only after the combined check. Omitting the
last argument preserves the existing `PrefixCountBound` route. The countdown
uses six value rows and rank cap 3 for both initial upper bounds 3 and 1000000,
without execution unfolding. Source correspondence for this sequential register
profile is proved below. Memory/calls, broader potential/rank templates and
serialized evidence remain separate work. It does
not extend the WCET consumers or add cache, pipeline or LR state.

### Source correspondence and source-facing checks

`AssemblySourceMeaning` declares source locations, labels, instruction meanings
and sequential execution independently of the loader. Instructions occupy four
bytes; labels occupy none. Entry is address zero (the first instruction), not a
special `main` label. Duplicate label names are rejected; distinct labels may
share an address, including the exit address. Register aliases are canonicalized.
The accepted subset is immediate ADD/SUB on ordinary registers, CMP with a word
literal, and symbolic BNE/BEQ, with the declared literal bounds and exact Word32 semantics.

`AssemblySourceDecode`, `AssemblySourceLayout` and
`AssemblySourceCorrespondence` prove decoding and layout correspondence. They
reuse the checked lexer and Menhir full-input parser. Successful loading yields
a source document meaning, unique label names, exact instruction locations and
an empty image at the source-defined end. `source_layout_step` and
`source_layout_paths` give step and counted-path equivalence; dead ends agree.
This is soundness for accepted documents in the declared grammar and subset,
not parser completeness, external ARM assembler correspondence, full ISA support
or C compiler correctness.

`AssemblySourceCount.assembly_source_count_sound` connects arbitrary supplied
value/potential evidence to bounds on all finite source execution prefixes.
`assembly_source_total_sound` additionally proves termination at the source end,
excludes infinite executions and covers every maximal finite execution. Both
checks require initial PC zero and derive the image and exit from the original
source. Supplied decoded programs are not authoritative. The extracted count
tool now performs these source-facing final checks and reports
`SCOPE=sequential-assembly-source`. The pure kernel contains no producer search.

The new source regression module covers aliases, forward/backward labels, empty
programs, duplicate/undefined labels, malformed operands, trailing garbage,
nonzero entry and evidence invalidated by a changed decrement. These proofs do
not add timing state or extend WCET consumer admission. A serialized external
evidence format and linear-time checker bound remain open.

### Separate reference count proof objects

`PotentialCount`, `AssemblyLoopBounds`, and `AssemblyLoopSource` now provide a
separate loop-bound experiment. This does not involve execution time, caches,
pipelines, LR service, or the count/flow/LP certificate. It does not change the
accepted instructions of either collecting consumer profile.

The method adapts the local CFG annotation argument from Carbonneaux, Hoffmann,
Reps and Shao, *Automated Resource Analysis with Coq Proof Objects* (CAV 2017),
sections 2, 4 and 8. The inspected Pastis `source/coq/CFG.v` artifact revision is
`caf9914e9eee59e8294d6b81c100ac4122e52381` (`PA_VC` and `ia_sound`). This is an
independent generalization of the argument, not a direct import or a verified
port of Pastis's inference engine. The state and step relation are parameters;
machine arithmetic is not replaced with the artifact's mathematical integers.

The two obligations are deliberately separate:

1. `count_invariant_closed`: each instruction preserves its supplied static-PC
   invariant. This obligation has no traversal counters or potential functions.
2. `potential_local`: each instruction's change in potential pays its selected
   traversal increment. Nonnegative potentials bound **every execution prefix**.

These original count obligations remain Rocq proof objects; the executable
instantiation above is separate. This reference example's
invariant and potential are supplied and proved manually. They cover arbitrary
represented states, including nonleast annotations; there is no reachability or
producer-origin condition. The number of proof obligations is independent of
the numerical loop bound. No consumer complexity theorem is claimed here.

The assembly instance has canonical register reads/writes, exact signed Word32
ADD/SUB, CMP-with-zero updating a stored Z flag, and BNE consuming that flag.
The immutable image determines the successor. It implements a sequential
architectural subset with ordinary registers r0..r14, immediate arithmetic,
direct branches, no memory or calls, and a designated exit at address 16 in the
example. Missing/unsupported instructions are not generally considered exits.

The source adapter reuses the existing lexer and Menhir parser, resolves labels,
and checks the exact source `add r1,r1,#1; sub r0,r0,#1; cmp r0,#0; bne loop`
at addresses 0,4,8,12 with the real backward target 0. Its computed example layout
is proved equal to the analyzed image. This example regression is retained
alongside the general accepted-source theorem above. Parser failure, unsupported
operations and unresolved labels return `None` in the source API; the producer
CLI reports `Unknown`.

For every initial `1 <= n <= upper <= 2147483647`:

- `countdown_source_prefix_bound` bounds body iterations by `n` on every prefix.
- `countdown_source_terminates` proves a finite terminal execution with exactly
  `n` body iterations. The accumulator and initial Z flag are arbitrary.
- `countdown_no_infinite` excludes infinite instruction executions separately.
  `countdown_progress` excludes nonterminal deadlocks in the proved invariant.
- `countdown_backedge_prefix_bound` and `countdown_completed_backedges` give the
  distinct bound/exact result `n-1` for taken backedges.

The body potential is r0; the backedge potential has a static-PC-dependent
offset. Here the body counter increments when SUB executes, once per complete
iteration; it is not a counter of header arrivals or partially started bodies.
The backedge counter increments only when BNE takes its backward target.
A separate decreasing rank accounts for the instructions that do not
increment the selected counter. There are five invariant cases (four PCs and
exit), not one case per visit. No source unrolling or loop-count-limited search
is used. Arithmetic preservation proves no wrap for the decrement from the
invariant; the executable instruction still wraps outside that invariant.

`AssemblyLoopBoundsTests` includes parsed source, an actual 12-step trace from
n=3/r1=7 to r1=10, a million-iteration bound proved without unfolding, nonleast
invariants, body/backedge distinction, false potential and insufficient
invariant refutations, stale flags, wraparound, and malformed/unsupported source.
The existing `formal/build.py` discovers these modules, kernel-checks them and
audits their assumptions. Moving these count proofs into the WCET consumer,
broader assembly support, richer inference templates and serialized external
evidence remain separate work.

## WCET proof boundary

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

### Ordering-branch interval and source-count profile

`AssemblyOrderSemantics`, `AssemblyOrderValues`, `AssemblyOrderInvariant` and
`AssemblyOrderPotential` extend the existing sequential core with signed LT/LE/GE/GT
and unsigned LO/LS/HS/HI. CMP stores its signed-less and unsigned-less results;
ordinary non-flag-setting writes preserve them. These are declared comparison
semantics, not a proof of a full hardware NZCV implementation.

`AssemblyBackward` restores the explicit calculational route from thesis
§6.6.4.2 for the supported register/immediate comparisons. The concrete backward
operation is the preimage of an operand evaluation. Its image/preimage adjunction
is proved. Interval restriction is calculated as intersection:

```
gamma(backward_register a r lo hi)
  = {s in gamma(a) | lo <= read(s,r) <= hi}.
```

`backward_register_exact` and `backward_condition_exact` prove this equality;
`backward_condition_best` derives leastness under concretization inclusion.
These are local exactness results, not completeness of the overall analysis.
The equality, less-than and greater-than segments are calculated separately.
`backward_instruction_successors_correct` connects that calculation to the
existing executable CMP segments. Negative/nonnegative backward restrictions
further partition the segments for the unsigned Word32 interpretation, without
losing represented states (`order_compare_segments_exact`). No integer
subtraction is substituted for wrapped machine arithmetic.

Each segment is retained as a collecting environment carrying saved comparison
outcomes. Subsequent writes transform that environment normally. A later branch
selects it using the saved outcome; it does not meet the current register value
with an obsolete pre-write interval. Aliases use canonical register keys.
Unknown outcomes at arbitrary entry annotations still cover both possibilities;
the Boolean fields label control alternatives, not a replacement for backward
operand restriction. This is the immediate-operand specialization, not an
established equivalence with the full thesis `Control` representation or its
register/register comparison calculation.

The immutable checker proves reachability coverage for arbitrary supplied
inductive annotations, and the affine adapter proves all-prefix traversal bounds
without inference or convergence premises. Neither theorem claims termination.

`AssemblyOrderTests` includes an independently supplied invariant and affine
potential for `add r0,r0,#1; cmp r0,#5; blt 0`: starting at zero, visits to ADD
are bounded by five. It also checks stored flags after writes, signed/unsigned
boundary cases, nonleast invariants, omitted successors and incorrect bounds.

Ordering source decoding, source correspondence, value production and affine
count inference are now connected in the separate source-count route below.
Ordering-specific progress ranks and termination composition remain pending.
The previous equality-branch source profile remains available unchanged.

`AssemblyBackwardTests` checks filtered intervals, complementary branches,
unsigned sign crossings, alias operands, overwritten comparison operands and
empty preimages at Word32 boundaries. The experimental typed checker can be
extracted and tested, without inference, using:

```
python3 formal/test_assembly_order.py /path/to/external-formal-build
```

This checks independently supplied invariants and affine evidence; it is not a
new source-facing accepted profile.

### Review checkpoint: saved comparison segments

The calculational comparison phase is complete for the declared register/immediate
subset. `AssemblyControlSegments` supplies a reference record with optional
interval environments for less-than, equality and greater-than. This specializes
the saved segments described in thesis §6.6.4.2, pp. 109–113; it intentionally
omits the thesis control word and fixpoint-stabilization bookkeeping.

- `selected_comparison_exact` and `selected_comparison_complement` prove exact
  preimage selection for LT/EQ/GT/LE/GE/NE, using the existing interval
  concretization and backward restriction proofs.
- `comparison_record_to_executable` connects the reference record's publication
  to the implemented comparison calculation.
- `comparison_record_to_order_successors` connects it to the executable ordering
  CMP transformer, including Word32 literal normalization and sign partitioning.
- `comparison_advance_distribution` proves that flattening the record commutes
  with pointwise advancement of its environments. Existing transformer proofs
  establish containment for the actual instruction operations.

These are representation and local-transformer results. They do not establish
whole-analysis completeness or equivalence of all thesis/Haskell/Rocq semantics.
The operand image/preimage adjunction in `AssemblyBackward` is not the interval
abstraction Galois connection; it justifies backward operand evaluation. Its exact
interval restriction theorems connect that evaluation to the declared interval
concretization. No new proof of the complete interval lattice adjunction is
claimed by this phase.

At this checkpoint, review the retained collecting alternatives and optional
saved outcome labels before further representation changes. Retaining separate
segments can be more precise than merging them into one interval environment;
that difference must not be described as mere storage layout. The numerical
abstraction remains intervals. Value invariants, affine traversal evidence, and
termination evidence remain separate. The subsequent ordering source-count
profile below reuses these results and offers separate termination checking.

### Ordering assembly: traversal bounds and termination

The extracted `wcetac-assembly-order-counts` route accepts the existing ADD/SUB,
register/immediate CMP, BEQ/BNE subset and BLT/BLE/BGE/BGT/BLO/BLS/BHS/BHI.
`AssemblyOrderSourceMeaning` declares meaning independently of the loader;
`AssemblyOrderSourceCorrespondence` proves source/image execution and path
correspondence. The existing full-input lexer/parser, duplicate-label validation,
canonical register aliases and exact Word32 literal rules are reused.

The producer first computes and checks interval invariants, using source-constant
threshold widening and separate stored-outcome alternatives. It then searches
signed affine potentials and PC offsets against those frozen invariants. Value
iteration continues until initial inclusion and closure are checked. The
coefficient candidate budget defaults to 256; exhaustion returns `Unknown`.
No loop count controls value iteration. The pure checker reloads the original source and checks supplied
invariant and count evidence; it contains no search or optimizer.

`AssemblyOrderSourceCount.order_source_count_sound` proves an all-prefix bound
for arbitrary evidence over the accepted original source document. This route
reports `PrefixCountBound` by default. With `--termination`, it
reports `TerminatingCountBound` only after checking termination evidence. Neither
result is a WCET bound. Memory, register/register
comparisons, calls and unsupported mnemonics return `Unknown`. The older
`wcetac-assembly-counts` retains its separately proved termination option.

Build/test with the pinned formal environment:

```
python3 formal/test_assembly_order_source.py /path/to/external-formal-build
```

For `up.s` containing:

```asm
loop:
  add r0,r0,#1
  cmp r0,#5
  blt loop
```

run:

```
/path/to/external-formal-build/assembly-order-source-runtime/wcetac-assembly-order-counts up.s 0 --initial 0 0 0
```

The positional argument after the source lists counted instruction addresses.
All 15 supported registers default to top (every Word32 value), and both zero
flag values are checked. Saved signed/unsigned outcomes remain unknown.
The program counter is fixed at the declared entry, address zero.
Optional `--initial REGISTER LO HI` restricts a register; unspecified registers
remain top. Optional `--zero-flag 0|1` restricts the initial zero flag.
`--candidate-budget N` controls coefficient search only.

The example explicitly restricts r0 to zero and reports `BOUND=5`. With no
restrictions, use `wcetac-assembly-order-counts up.s 0 --termination`.
This covers a larger initial set and may produce a looser bound or `Unknown`.

The driver checks evidence separately for both initial zero-flag alternatives
and publishes success only after both succeed. The reported bound is their
maximum. Failure for either alternative yields `Unknown`; one successful
initial flag cannot stand for all executions. Output records the number of
alternatives and whether register constraints were supplied.

Regression coverage includes all ordering mnemonics, negative and increasing
counters, scaled potentials, zero-trip pretests, aliases, stored comparisons
across writes, wraparound rejection, missing labels/successors, understated
bounds, changed source, invalid literals and search exhaustion. Separate OCaml
checker tests supply evidence without linking the producer.


Termination checking uses the optional `--termination` flag. For the example above:

```
/path/to/external-formal-build/assembly-order-source-runtime/wcetac-assembly-order-counts up.s 0 --initial 0 0 0 --termination
```

The producer proposes a nonnegative bounded rank at each program point. The
checker requires strict rank decrease on every uncounted successor. Counted
steps instead decrease the checked affine potential. Their combined natural
rank proves termination; value invariant stabilization supplies neither bound.
Missing ranks, invalid caps or infeasible progress constraints cannot yield a
termination result. The checker accepts valid nonleast ranks and invariants.

`AssemblyOrderSourceTermination.order_source_total_sound` quantifies over
arbitrary supplied evidence and every represented initial state. It establishes
a finite execution to the declared source exit, excludes infinite executions,
and shows that maximal finite executions cannot stop at a nonterminal dead end.
The typed theorem also bounds architectural instruction steps by
`(cap+1)*upper+cap`; these are not timing charges.

The extracted pure checker exports both source count and source termination
checks and contains no inference. A regression accepts the zero prefix count
for an unreachable counted instruction after an infinite uncounted loop, while
rejecting termination for that same program. Further regressions cover all
eight ordering branches, nonleast evidence, false exits, missing successors,
negative or insufficient rank caps, and coefficient-search exhaustion.


The normal ordering CLI has no round parameters. Its untrusted OCaml producer
uses the extracted threshold expansion until the immutable invariant checker
accepts, or until an unchanged proposal fails checking. Rows are grouped by PC,
zero flag and saved comparison labels; expansion preserves rows and widens
endpoints outward. There are finitely many instruction/fallthrough/target PCs
and label combinations. Once a row exists, each changing endpoint is selected
from the finite source thresholds plus Word32 extrema. Thus expansion has
finitely many changes. Register functions are materialized over the 15 supported
registers when comparing proposals. This convergence argument is documented
here; no new Rocq theorem about producer termination is claimed.

For fixed coefficients, offset requirements have the form
`offset(src) >= offset(dst) + weight`, with nonnegativity supplying lower
bounds. Synchronous Bellman–Ford accounts for all simple paths in at most
`|V|-1` passes; another improvement detects a positive cycle. Progress uses
the same solver with weight one on uncounted edges and zero lower bounds.
These are graph-derived algorithm bounds, not user-selected rounds or loop
unfolding. A detected abstract cycle prevents this progress certificate; it
does not establish concrete nontermination.

The producer lives in `../ocaml/producer/assembly_order_search.ml`. Every returned
proposal passes the existing extracted source checker. The older fuelled Rocq
proposal functions remain as development references; they do not control this
CLI. Coefficient selection is still a restricted search, and there is no
completeness claim for inference. Cancellation remains available at the process
level. No timing, cache, or pipeline component participates.


### Exported standalone ordering certificates

The producer accepts `--export FILE`; `wcetac-assembly-order-verify` checks that
file against independently supplied source and initial assumptions, without
linking the producer. See [ORDER_EVIDENCE.md](ORDER_EVIDENCE.md) for usage,
format version 1, the interval/saved-comparison review, mutation tests and the
explicit unverified transport boundary. The constant potential is now the first
candidate, removing the loose bound in the unconstrained straight-line example.


### Nested loops with constant resets

The standalone ordering producer now tries source-immediate coefficient hints
and proves the nested example in `examples/assembly-counts/nested-reset.s` with
bound 15. The unchanged source checker validates its evidence independently.
`AssemblyOrderNestedTests.v` supplies a kernel-checked witness and instantiates
the existing source termination theorem. See [ORDER_EVIDENCE.md](ORDER_EVIDENCE.md)
for the potential, initial assumptions, search restrictions and deferred general
nested-loop work. No new abstract domain or certificate version is introduced.


### Unknown incoming values at nested resets

Use `--location-potential` to produce version-2 evidence with coefficients that
vary by program point. The nested reset example now proves bound 15 with only
r0=3 and r2=0 specified; r1 is unconstrained. Both source count and termination
checks have corresponding Rocq theorems. The original fixed-coefficient route
and version-1 evidence remain supported. See [ORDER_EVIDENCE.md](ORDER_EVIDENCE.md)
for the proof construction, wire changes and restricted inference heuristic.


### Input-dependent nested bounds and polynomial groundwork

`nested-input.s` resets the inner counter from an unchanged input register.
The producer now derives coefficient hints from checked source-register
intervals as well as instruction constants. Version-2 evidence proves bound 15
for outer [1,3] and inner-limit [1,5], and 10^12 for both upper bounds 10^6.
The numeric assembly certificate remains checked by the existing location
checker. `NestedProduct.v` separately proves symbolic n*m accounting and
termination for a reset-loop counting model. `AssemblyProductBridge` and
`AssemblyProductSource` now connect it to the recognized seven-instruction
assembly program, with a specialized extracted symbolic-product checker.
General polynomial evidence remains open. See
[PRODUCT_BOUNDS.md](PRODUCT_BOUNDS.md) for guarantees, commands and limits.

### General polynomial evidence interface

`AssemblyPolynomialSource` now proves count and termination soundness for
arbitrary supported source programs and supplied location-dependent polynomial
expressions. Its first inequality rule uses conservative interval bounds;
it does not yet discharge general nested-loop product identities. The extracted
library is tested by `test_assembly_polynomial.py`; polynomial inference and a
standalone evidence codec remain open. See [PRODUCT_BOUNDS.md](PRODUCT_BOUNDS.md).

`AssemblyPolynomialRewrite` now adapts Pastis's nonnegative-rewrite method with
kernel-checked polynomial identities and a nonwrapping Word32 ADD/SUB bridge.
It proves relational local obligations that the interval-only checker misses.
It now feeds whole-source proof-object certificates through
`AssemblyPolynomialRelationalSource`. Executable identity acceptance remains open; see
the reuse audit and proof boundary in `PRODUCT_BOUNDS.md`.

`AssemblyPolynomialReflectedSource` now supplies executable relational checks,
using the pinned Stdlib's verified `EnvRing` normalizer. The extracted library
checks general supplied polynomial evidence, including the nested product
example, without per-certificate Rocq tactics. Serialized evidence and automatic
polynomial inference remain pending; existing root executables are unchanged.

The restricted polynomial producer now infers location-dependent affine and
pairwise-product potentials from independently checked value rows. It uses
bounded integer coefficients and optional GLPK search, then requires acceptance
by the unchanged extracted source checker. The extraction tests discover the
nested-loop product certificate without supplied potentials, including renamed
registers. This remains a typed library/test interface; root CLI integration,
polynomial evidence serialization and broader inference are pending. See
[PRODUCT_BOUNDS.md](PRODUCT_BOUNDS.md#restricted-automatic-product-template-inference).

The restricted polynomial producer now has a source CLI,
`wcetac-assembly-polynomial-counts`. It computes value invariants separately,
infers potentials, and checks all initial alternatives before reporting a count
or terminating count bound. The 12 file-based examples require no supplied
invariants or potentials. Usage is documented in
[the example README](../examples/assembly-counts/README.md#automatic-polynomial-potentials).
Polynomial evidence serialization and an independent evidence-file CLI remain
pending; the pure extracted checking API is unchanged.

Polynomial certificates can now be exported with `--export FILE` and replayed
by the separate `wcetac-assembly-polynomial-verify` command. It requires independent
source, count sites and initial assumptions, and links no producer or solver.
The versioned bounded text codec remains explicit runtime glue, outside the
mechanized typed-input theorem. See the
[export example](../examples/assembly-counts/README.md#export-and-independently-check-polynomial-evidence).
The targeted polynomial suite now runs 83 checks, including 24 evidence mutations
and roundtrip/replay tests.

Polynomial evidence version 2 now supplies explicit coverage indices. The new
`AssemblyOrderIndexed` adapter reuses the proved immutable array checker and
its exact N-row/E-reference visit theorem. `AssemblyPolynomialIndexed` proves
refinement to the previous source consumer and restricts the indexed profile
to degree two, covering current producer templates. Version 1 and `--reference`
retain general polynomial checking. Remaining association-list lookups still
prevent an overall linear bound; see the complexity boundary in PRODUCT_BOUNDS.

The polynomial version-2 replay route now uses `AssemblyPolynomialDense`:
checked dense program, potential, site and rank tables and at-most-two-entry
rewrite buckets replace all global semantic association-list searches.
Source acceptance is proved to refine the reference checker; `LOOKUP_MODE=dense`
identifies this route. See `PRODUCT_BOUNDS.md` for its structural complexity,
representation limits and the separate local algebra/bit-cost boundary.

The standalone [assembly domain review](ASSEMBLY_DOMAIN_REVIEW.md) inventories
intervals, saved comparison results and disjunctive environments; records the
exact scope of backward-calculation proofs; and separates value, count and
termination guarantees. Its missing interval-adjunction interface is now supplied by
[the constructive interval development](INTERVAL_ADJUNCTION.md). The conservative
branch-precision limitation remains explicit.

### Cache and pipeline domain interfaces

[Cache and pipeline adjunctions](CACHE_PIPELINE_DOMAINS.md) documents the semantic
completion, finite-representation adapters and their limits. Existing executable
containment is preserved; neither best executable transformers nor completed
assembly-to-timing integration is inferred from these adjunctions.

### Joint assembly value/count and local timing instance

[Assembly timing bridge](ASSEMBLY_TIMING_BRIDGE.md) connects ADD/SUB-immediate
retirements to the existing assembly value/count semantics and composes their
checked evidence with collecting timing acceptance for the same execution.
The separate `assembly_capacity_check` route now derives conservative timing-graph
capacities from checked whole-program traversal bounds and the machine progress
rank. General loop CFGs and per-edge refinement remain outside this profile.

Constructive LR resource termination is documented in [LR_CONSTRUCTIVE_TERMINATION.md](LR_CONSTRUCTIVE_TERMINATION.md). The accepted-certificate theorem constructs its finite maximal execution witness.

[RR_CONSTRUCTIVE_TERMINATION.md](RR_CONSTRUCTIVE_TERMINATION.md) gives constructive operational RR termination without an assumed LR resource contract or supplied execution.
