# Recovery iteration

## Blocking LR soundness milestone, model v21, 2026-10-30

The [LR composition argument](LR_COMPOSITION_ARGUMENT.md) extends the
fixed-service scheduler calculation to absolute LR completion envelopes.
It maintains both the actual clock and preceding envelope below a proof-only
clock, then compares this clock to the coordinated must-cache execution.
Consequently the argument permits individual actual responses longer than
the calculated service increment. It retains service history across control
boundaries and accounts for conservative extra misses. This is a quantified
induction for the declared model, with the tests checking correspondence.

`Analyzer.LRService` validates exact rational latency and rate, fixes request
units to one blocking instruction fetch, and rounds completion bounds outward.
CLI inputs `--lr-latency` and `--lr-rate` accept integers or fractions. The
default remains latency one and rate one-half. Both certificate kinds bind the
canonical contract; independent checking refuses a different contract even
when the rounded service increment is equal. The v21 model identity requires
regenerating earlier evidence.

LR requestors no longer depend on TDM slots. Pure local-state normalization
takes the configured model explicitly: LR discards every common integer clock
shift, while the optional comparator retains its phase. The one-pass consumer
still checks immutable annotations, counts, charges and sparse LP witnesses;
it performs no convergence, loop unfolding or optimization. Replay remains
available as the development default.

`LRServiceTests` checks exact service operations and `LRCompositionTests`
preserves envelope-lag and history-reset counterexamples with an independent
unrolled recurrence. Actual pipeline traces now check service increments one,
two and three, plus control resets under default and fractional contracts.
Certificate/CLI regressions include fresh default and fractional LR production,
independent validation with producer budget one, parameter mismatches,
canonical equivalent fractions, malformed inputs and v20 incompatibility.

The [validation record](../audit/2026-10-30/lr-soundness/validation.json)
and [regression log](../audit/2026-10-30/lr-soundness/regression.log) record the
final checked sources and commands. The previous temporary build environment
had disappeared after reboot; pinned Haskell dependencies and GLPK 5.0 were
restored under `/tmp`, with no system installation or dependency-version change.
The restored local package index is old-format, so Cabal's index-state warning
is recorded separately from the exact frozen dependency versions.

General overlapping requests, initial outstanding requests and changing
contracts remain extensions. Completeness and the paper's stronger equality
claims are not acceptance requirements for this soundness milestone. The
optional TDM comparator's whole-pipeline timing argument remains separate.

## Fixed-service timing calculation, 2026-10-29

The [fetch-timing argument](FETCH_TIMING_ARGUMENT.md) derives issue, decode and
retirement rounds from the current three-slot scheduler. Its fixed access/join
order connects must-cache containment to conservative fetch choices; the
max-plus recurrence and blocking-service clock equation then bound complete
execution time. Control flushes reset the next segment. Exact scheduling
coverage and clock/occurrence normalization transport one coherent history
through immutable annotations, after which the existing charges, count
evidence and dual witness give the final upper bound.

This closes the identified timing link for the stated phase-independent
service subset. The optional phase-dependent TDM mode does not satisfy the
constant-service clock equation and is outside the result. No instruction
latency table, may-cache domain, new exploration or certificate field is
introduced; v20 semantics and certificate identity remain unchanged.

`TimingRecurrenceTests` compares actual stage events with an independent
recurrence for 128 transfers across cache-promise subsets and dependency
patterns. Four branch/reset cases check empty and occupied entry pipelines
and their resumed segments. A separate witness preserves the fact that a
later retirement interval may shrink while total execution time increases.
The [validation record](../audit/2026-10-29/fixed-service-timing/validation.json)
identifies source hashes, full regression results and reproduction commands.
These are implementation correspondence checks; the derivation is the
quantified scheduler/cache induction, not an inference from the fixtures.

## Retirement/import resource audit, 2026-10-29

The [boundary argument](PIPELINE_TRANSFORMER_CONTRACT.md#retirement-and-import-resource-containment-model-v20)
discharges resource containment and transport for the existing v20 operator.
It retains the thesis's join of the current must cache with the retiring
task's saved cache. The latter can be historical: intersecting resident
promises and taking maximum age bounds still contains every realization of
the current cache. Exact instruction-image coverage preserves the fixed-image
premise along the checked reachable computation.

The source-derived regression observes current word addresses/age bounds
`[(2,0),(1,1),(0,2)]`, the retired snapshot `[(0,0)]`, and the exported/imported
cache `[(0,2)]`. It checks lost hit guarantees, pending-continuation transport
and normalization commutation in both existing service modes. Separate
coverage regressions alter each individual instruction-image copy while
keeping it locally well formed; every substitution fails inclusion.

The [audit record](../audit/2026-10-29/resource-boundary/validation.json)
contains source hashes, the full regression result and the independent finite
LRU oracle. Only documentation and tests changed relative to the validated
v20 snapshot. The executable, machine semantics and certificate identity are
unchanged. The proof closes this resource boundary, not the remaining
coordinated timing interpretation of a weakened cache guarantee.

## Coordinated must-cache alignment, 2026-10-29

Model v20 (`must-cache2:coordinated-fetch1`) restores the thesis's deterministic
must-cache fetch calculation for each complete input pipeline state. Cache
classification and its resource update come from `readMemInstrWord`; a guaranteed
hit uses hit timing, otherwise the calculated conservative service branch is
used. This does not assert that an unproved hit is a definite concrete miss.
Distinct incoming pipeline/control-flow alternatives remain in the collecting
domain. The experimental v19 may-residency field and extra hit/miss splitting
are removed. Prior certificates require regeneration.

The [pipeline contract](PIPELINE_TRANSFORMER_CONTRACT.md) records the intended
calculation, timing premise and separation of cache facts from the memory-service
interface. LR supplies service timing; it is not a foundation for the LRU
must-domain calculation. Independent analysis passes are not assumed equivalent
to the coordinated value/cache/pipeline updates described on thesis pp.124,138.

Fresh direct5 local certificates have 39 annotations in both service modes,
compared with 1,007 (LR) and 726 (TDM) in the experimental v19 run. Their bounds
are 257 and 186 respectively, matching v18. These fixture-specific observations
show removal of the introduced state growth, not a general complexity theorem
or a soundness proof. Independent local checking succeeds with producer budget
one, and actual v18/v19 certificate files fail the identity check.

The reference explorer removes only exact duplicate future obligations by
collecting-union idempotence. Identity includes complete CPU/context resources,
absolute clocks, occurrence identities, prefix traversal counts and remaining
CFG syntax. It does not order alternatives by cost or declare a repeated loop
state complete. The bounded local evaluator shares one microstep budget over
the entire grouped instruction sequence.

The [validation record](../audit/2026-10-29/coordinated-must/validation.json)
identifies final sources, regression results and independent CLI runs. The
[withdrawn experiment record](../audit/2026-10-29/collecting-fetch/validation.json)
retains the v19 measurements and failed resource-limit checks. It is not
validation evidence for the current model. In particular, its optional TDM
scheduler observation did not refute the thesis's LR abstraction or establish
an unsafe accepted bound. Older v18 archives retain their own source identity.

## Pipeline correspondence iteration, 2026-10-29

Model v18 (`control-fetch1`) defers fresh continuation fetch until the selected
control instruction writes back its computed PC. The preceding implementation
could use a CFG-supplied target early, warming its cache entry before writeback.
The independent stage witness changes from target `HR1`, `nextpc=32` to target
`MR2`, `nextpc=4` while the selected branch is still in MEM. This demonstrates
the control-boundary discrepancy, not an accepted WCET underestimate.

The [validation record](../audit/2026-10-29/pipeline-correspondence/validation.json)
identifies the source snapshot, commands, regression results and independent
producer/consumer runs. It includes reference and one-pass checking under
both configured arbiters, checking local certificates with producer budget
one, and incompatibility of an actual certificate generated by v17.
The [pipeline contract](PIPELINE_TRANSFORMER_CONTRACT.md) records the component
arguments and the remaining timed hybrid-state interpretation obligation.

With the recorded Cabal environment, replay the stage witness against current
sources using:

```sh
CABAL_DIR=/tmp/wcetac-cabal cabal exec --offline --builddir=/tmp/wcetac-build -- runghc -w -XFlexibleContexts -isrc audit/2026-10-29/pipeline-correspondence/ControlFetchProbe.hs
```

For the preceding rule, copy the archived `PipelineModel-before.hs` to
`/tmp/wcetac-v18-before/src/Analyzer/PipelineModel.hs`, then add
`-i/tmp/wcetac-v18-before/src` before `-isrc` in that command. The recorded
before/after logs retain both outcomes without changing the working sources.
No wire fields changed, but previous certificates require regeneration.

## Historical recovery baseline

This iteration turns the archived prototype into a testable research baseline.
It does not certify the analyzer for deployment or reproduce every published
result. The historical repository revision is
`33c8b24` (2014-06-11), predating the final 2015 publication.

The [recorded recovery run](RECOVERY_RESULTS.md) contains the historical
48-configuration results, comparison with Table 6, resource limits and links to
all logs. Its immutable executable predates the loop-frontier repair below;
its acceptance rate and estimates must not be presented as results of the
current frontier algorithm.
The subsequent [manuscript review](MANUSCRIPT_REVIEW.md) and
[proof-to-code map](PROOF_CODE_MAP.md) audit the mathematical claims and their
correspondence with this executable, including changes made during recovery.

## What changed

| Area | Behavior in this iteration |
| --- | --- |
| LP witness | Exact rational evaluation of finite binary floating-point witnesses; complete dimensions and keys; primal feasibility, correct dual signs, `A^T y = c` for the actual free columns, and exact objective equality. |
| Solver | Supplier requires both successful termination and optimal solution status. A proposed integral reconstruction must pass the exact checker before publication. The consumer does not invoke the optimizer. |
| Abstract arithmetic | Correct subtraction bounds; signed 32-bit range; conservative wrapping for addition, subtraction, multiplication and absolute value. |
| Branch refinement | Constant membership uses signed endpoints instead of enumerating a potentially 2³²-element interval. The result is unchanged; full-range comparisons now finish promptly. |
| Guard projections | Signed comparisons use mathematical interval projections directly. Unsigned comparisons split intervals at zero before projecting and recombining them in signed order. This avoids machine wrap during artificial bound adjustment. Strict self-comparisons, including register aliases, are infeasible. |
| Must instruction cache | Join retains only common residents, takes the older age, and preserves empty age buckets. |
| Internal instruction format | Correct immediate selectors; reject unsupported or lossy representations instead of silently truncating operands. This is an internal Word64 format, not ARM machine code. |
| Certificate transport | Versioned complete certificate, including semantic state, flow counts and LP witnesses; source and model/mode binding; rejection of malformed or incomplete data. Old size-only files are incompatible. |
| Verification | Independent `--verify FILE` command and nonzero exit status on rejection. Reconstructs abstract evidence from source, compares complete state, then checks the witness against regenerated costs and bounds. |
| Flow counts, subsequent repair | Separate active execution frontiers from accumulated invariants; retain active alternatives, count feasible transitions and require completion. Stabilization does not close a loop. An explicit work budget produces an unknown/failure instead of publishing partial finite counts. |
| Conditional moves, subsequent repair | Include the CPSR dependency in hazard scheduling. When abstract comparison flags permit both predicate outcomes, join the old destination with the assigned value instead of overwriting it unconditionally. |
| Word memory, model v3 | Strong replacement for one definite target; weak numeric union for multiple possible targets; checked memory joins and address coverage. Subword and unsupported accesses fail explicitly. |
| Committed memory, model v3 | Memory operations start from current committed data; only the completing writer advances that data. Older task snapshots cannot restore overwritten values. Multiple-register operations use current cells instead of replaying a stack mirror. |
| Word operations, model v4 | Known-bit containment for AND/OR/XOR, signed and logical shift semantics, low-byte register shift counts, and distinct low/high destinations for signed long multiplication. |
| Register state, model v4 | Numeric tags share interval hull/intersection; unknown register alternatives cannot become zero. Retirement replaces sequential state, and writes invalidate stale comparison projections. |
| Pipeline and control flow, model v4 | Full state identity, rejection of distinct live-state merging, cache recency committed at each actual fetch, and computed continuation checks. Data-only LDM continues normally; PC source operands remain separate from successor addresses. |
| Timing and LP boundary, model v4 | Blocking LR/TDM request checks, exact clock conversions, checked cost sums, complete return redirects and explicit LP entry-layout validation. |
| Plural continuations, model v5 | Pointwise transfer and exploration over complete live alternatives; explicit endpoint/history separation; independent resource and call contexts; one shared exploration budget and maximum completed-path counts. |
| Timing composition, model v6 | Per-retirement charges cover simulator clock advances and retain task-cost observations. Dynamic transfer endpoints, including returns, directly index LP costs/counts; actual entry and explicit nonnegative flow constraints replace static PC/return-hook attribution. |
| Source calls, model v7 | Library/helper names retain ordinary call semantics and use supplied bodies. Missing or non-code branch targets produce Unknown; fixed-cost substitutions and the missing-symbol zero-offset fallback are removed. BX is explicitly unsupported. |
| Resource synchronization, model v8 | Initialize global instruction memory and export/import registers, shared data and instruction memory after every instruction through a common boundary. Keep the retirement cache join; grouped execution no longer applies a different resource import from separate transfers. |
| Occurrences and control boundaries, model v9 | Immutable fetch addresses and issue serials identify targets, completions and flush survivors; stage conflicts use issue order. Refresh the selected guard evaluated through pipeline overlap from current comparison information without another EX charge. Preserve pending flags and contract only adjacent straight-line relations, with branches/calls/returns kept separate. |
| Register identity and PC operands, model v10 | One canonical identity for all register aliases across equality, ordering, arrays, maps, encoding, hazards, projections and register lists. Fresh decode and retries read PC from the occurrence address plus four. PC comparisons report a specific Unknown; existing computed-destination checks remain. |
| ALU operand coverage, model v11 | One contract supplies ALU dependencies, operand validation and destination registers. MVN/BIC and supported EQ/NE/LT/GE/LS/HI conditional moves cover register and immediate sources. Complement reverses signed endpoints; BIC composes known-bit AND with complement. Predicated uncertainty joins assigned/old values and invalidates obsolete projections. |
| Backward guard projections, model v12 | Audit initialized CMP operands against the thesis calculation. Compound guards join only feasible saved restrictions using common keys and numeric hull; feasible empty maps remain unrestricted. Missing comparison metadata gives explicit Unknown at branch execution. This fixes a saved-projection correspondence witness, without resuming joined histories or adding initial-flag semantics. |
| CFG continuations, model v13 | Replace numerical suffix trimming with exact structural prefix splitting. Factor a continuation only when every completing path in both forward arms reaches its entry; otherwise retain complete alternatives. Preserve consecutive/nested guards and whole loops. Source and independent relation-graph trace checks distinguish this local repair from complete source/CFG correspondence. |
| Build | Modern library/executable/test split and compatibility repairs for GHC 9.8.4; no hardcoded `/opt/local/lib`. |

The default checker deliberately uses **reference replay**; model v14 also
provides the opt-in local-checking mode documented below. The old traversal
discarded loop subgraphs, used incomplete/coarse state equality and could extend
the supplied invariant while checking it. Merely correcting its self-comparison
would not establish post-fixpoint validity. The local legacy comparison now
rejects uncovered states, but the public verification path reconstructs all
evidence instead. Full evidence is retained even for the reduced dependency graph.

Reference replay trusts the same abstract analyzer as generation. It is useful
for checking transport, witness validity and reproducibility, but is not an
independently proved semantic checker. Its running time and certificate sizes
must not be presented as the published one-pass-checker measurements.

## Finite flow counts and coverage

The subsequent count repair uses `Analyzer.Frontier` for bounded abstract
execution over the existing dependency graph and instruction/pipeline
transformers. `analysisWithLimit` supplies the work limit; the CLI exposes
`--flow-budget N`, with default `10000`. This limits attempted relation
transfers, including infeasible ones, separately for each analysis pass;
reduced mode performs two passes. This is a limit on analysis work,
not an asserted upper bound on a program loop. Increasing it can permit a
longer finite unfolding, but cannot in general remove abstraction imprecision.
Neither the supplier nor replay may accept partial counts after exhaustion.
Unsupported control-flow shapes or unfinished continuations also fail
explicitly. A budget failure is not proof that the concrete program loops
forever. The transfer budget does not bound time spent inside an individual
pipeline transfer; benchmark process timeouts and heap caps remain independent.

The frontier rejects missing comparison flags before splitting a complementary
path. Model v9 supports repeated equal instructions in a `Cons` block by using
source positions and address/serial task identities. Control transfers require
their own boundary; the reducer retains those boundaries. Neither graph mode
removes the other completion and precision limits.

The frontier-only model at commit `7c59b9c` changed acceptance materially.
Unlike the earlier recovery, it returned unknown for `mainwhile` instead of
inferring completion from unchanged abstract values. It also returned unknown
for the concrete five-iteration `memory5` at budget `2000` in both graph modes.
Weak stores and joins with old pipeline memory kept a continuation feasible.
These observations motivated the separate word-memory repair below; they
remain historical results for that preceding model.

The [frontier validation archive](../audit/2026-10-25/frontier-repair) contains
the passing full regression log, concrete-oracle comparisons and CLI logs.
Sixteen configurations generated certificates and passed independent replay:
four supported fixtures, two arbiters and two graph modes. Six LR configurations
returned explicit unknown with no certificate: `memory5` and `mainwhile` at
budget `2000`, and `constantloop` at budget `30`, each in both graph modes.
That model's CLI regression also checked `mainwhile` with the original graph
at budget `50`; this was distinct from its archived `2000`-transfer run.

The [count contract](LOOP_COUNT_CONTRACT.md) states the required relationship
to concrete edge traversals and the conditional simulation argument. It retains
the existing unfolding method, without adding a ranking-function engine.
Successful fixture checks do not establish soundness of every instruction,
memory operation, pipeline-state transformation or graph reduction.

## Word-memory repair

Model v3 adds `word-memory1` to the certificate identifier. Old model packets
are rejected. One definite aligned word target is overwritten; multiple
possible targets retain old and newly written values at each candidate.
Cellwise memory joins use a checked numeric union. Memory-stage operations
start from current committed data, and non-writing tasks cannot restore old
snapshots at writeback. Multiple-register stores update only their addressed
cells; loads consult current cells, and scalar stores invalidate overlapping
load provenance without changing previously loaded register values.

The [memory contract](MEMORY_UPDATE_CONTRACT.md) gives the containment argument,
counterexamples to indiscriminate assignment and pipeline ownership conditions.
`Bottom` remains an uninitialized marker, so the ordinary empty-set lattice
bottom laws cannot simply be assumed for `DataMem`. Supported forms require
aligned bounded word accesses and justified address coverage. Byte/halfword
operations, ambiguous retirement and unsupported forms return explicit unknown.
Multiple-register data restores turn uninitialized markers into the full word
range, and an uninitialized control target is rejected. The loader explicitly
sets an otherwise-unset initial `LR` to the root-return sentinel zero; a supplied
initial `LR` is preserved. This declared initial-state convention remains a
separate assumption from the initialized-word containment argument.

The [memory-repair archive](../audit/2026-10-25/memory-repair) records this model
separately, with a [source/executable manifest](../audit/2026-10-25/memory-repair/manifest.json),
[passing full regression log](../audit/2026-10-25/memory-repair/regression.log) and
[CLI results](../audit/2026-10-25/memory-repair/cli-results.json).
Twenty-four configurations generate certificates and pass independent replay:
`direct5`, `indirect5`, `branching5`, `nested3x2`, `memory5` and `mainwhile`, each
under LR/TDM and original/reduced graphs, at budget `2000`. The constant loop
still returns explicit unknown with no certificate at budget `30` in both
graph modes. A real model-v2 certificate is also rejected by the new consumer.

The [six original-graph count maps](../audit/2026-10-25/memory-repair/count-comparisons.json)
exactly match their expected positive counts. Their
[provenance](../audit/2026-10-25/memory-repair/oracle-results.json) distinguishes
the five standalone fixtures evaluated by `concrete_counts.py` from the
hand-derived `mainwhile` trace, which includes one call. `memory5` has five body
traversals and six checks; `mainwhile` has three body traversals, four checks and
one return from `loop` to `main`. Count regressions cover both graph modes.
These finite results supersede neither the old archive nor the need for a
general correspondence argument against the thesis's derived semantics.

## Plural pipeline continuation iteration

Model v5 separates live endpoints from chronological instruction histories and
exposes pointwise transfer/exploration over complete alternatives. Each input
keeps its architectural resources and return context. The usual CLI still uses
its existing singleton initial state. The
[plural-state contract](PIPELINE_ALTERNATIVES_CONTRACT.md) gives the conditional
lifting argument; the [validation manifest](../audit/2026-10-26/pipeline-alternatives/manifest.json)
and [full regression log](../audit/2026-10-26/pipeline-alternatives/regression.log)
record this revision's checks. Old v4 certificates require regeneration.

The new local timing witness uses synthetic idle entry states: cold cache at
time zero completes at eleven, while warm cache at time one completes at nine.
Both successors survive. This shows why current elapsed time is insufficient
for selection, without establishing a reachable whole-program WCET counterexample.
Register/memory correlation, independent return contexts, maximum alternative
counts, unfinished alternatives and source-map isolation are also checked.

## Whole-analyzer soundness iteration

The active model is v17. It retains the v6 [timing composition argument](TIMING_COMPOSITION_CONTRACT.md), which
documents an internal underbound in the old mapping: a helper returning into
a loop header could make the LP omit the caller's tail. The old certified LR
bound was 135, below terminal simulator clocks 408 and 414 in the two graph
modes. The archived v6 repaired bounds for this fixture are 848 and 850
respectively; these numbers are not current-model estimates.
These are simulator/LP correspondence results, not measured hardware bounds
or precision claims. Both LR/TDM arbiters and both graph modes are covered by
the new regressions, along with helper-before-main layout and altered timing
evidence. Earlier certificates require regeneration.
The [v6 validation manifest](../audit/2026-10-26/timing-composition/manifest.json),
[regression log](../audit/2026-10-26/timing-composition/regression.log) and
[CLI results](../audit/2026-10-26/timing-composition/cli-results.json) record the
tested source, executable and outcomes. Archived v5 packets and failure logs
retain the pre-repair underbound evidence.

Model v4 combines the earlier frontier and word-memory repairs with the local
transformer and pipeline repairs listed above. Older certificates are rejected
because their replay semantics differ. The [soundness contract](ANALYZER_SOUNDNESS.md)
states the target theorem, gives local mathematical containment arguments and
identifies the outstanding premises. Its proof chain does not depend on a
benchmark acceptance rate.

Two new counterexamples matter beyond numeric precision. A cache hit failed to
update committed LRU recency, so a later access could be classified as a must-hit
after its line should have been evicted. The cache now follows actual fetch
transitions. Separately, the LP fixed its first sorted edge count to one even
when that edge belonged to a helper called twice. Model v4 imposed an entry
layout gate. Model v6 replaces that active LP mapping with conservation from
the actual entry point and direct dynamic-edge charges; the helper-before-main
fixture now generates and validates a bound in both graph modes.

Earlier models confused self-targeting branch occurrences and their comparison
metadata. The reproduced stale complementary continuation produced an actual-PC
mismatch and `CONTROL FLOW UNKNOWN`, not an accepted finite bound. Model v9
distinguishes occurrences and refreshes the selected guard. The frontend now
constructs a conditional self-target loop with an empty body. Its terminating
alternative completes while a live infinite alternative prevents a finite
result and eventually exhausts the exploration budget. An unconditional
self-target branch reports `LOOP BOUND UNKNOWN` before graph construction,
because reachability must be resolved before justifying a finite bound. General
CFG cycle reconstruction remains a separate obligation.

The timing scope remains the declared blocking instruction-memory model with
private data memory. Overlapping requests, invalid clocks and arithmetic
overflow fail explicitly. Model v6 provides the composition argument from
represented clock advances to feasible LP execution vectors. Complete concrete
pipeline/cache correspondence with the thesis remains open. Model v7 source calls
use supplied bodies rather than duration-only summaries.
Reference replay shares those obligations with the supplier.

The [model-v4 archive](../audit/2026-10-26/soundness-repair) records a
[passing full regression](../audit/2026-10-26/soundness-repair/regression.log),
[24 successful supplier/replay configurations](../audit/2026-10-26/soundness-repair/cli-results.json),
two explicit budget failures without certificates and rejection of an actual
model-v3 certificate. The same six fixtures, two arbiters, two graph modes and
budgets used for model v3 were retained. All
[six original count maps](../audit/2026-10-26/soundness-repair/count-comparisons.json)
match the expected traces; the count provenance distinguishes the five concrete
oracle runs from the carried, hand-derived `mainwhile` trace. Timing estimates
changed and are recorded separately; smaller estimates alone do not establish
better accuracy. The [manifest](../audit/2026-10-26/soundness-repair/manifest.json)
identifies the final source and executable hashes. Diagnostic cache, self-loop
and entry-layout probes came from intermediate builds; their
[provenance](../audit/2026-10-26/soundness-repair/probe-provenance.json) records
that limitation separately from the final regression evidence.

## Supplied function bodies, model v7

The source parser no longer substitutes fixed-cost pseudo-instructions for
library or compiler-helper names. A call to `__divsi3`, `printf`, or another
name uses the supplied assembly body through the ordinary call/return machinery.
That body must use supported instructions. An unresolved or non-code target
reports `CONTROL FLOW UNKNOWN`, naming the target and instruction address, before
analysis can produce a certificate. A `.global` declaration alone does not
supply a body. `bx` is retained as a control-flow instruction and reports an
unsupported branch exchange; it is no longer classified as an annotation.

The prior substitution could leave `r0 = 8` after a call whose supplied body
returns `4`, excluding a feasible equality branch in the caller. The regressions
exercise that value/branch boundary, ordinary versus library-named helpers,
unavailable targets, and separate-process generation/replay in both graph modes.
The existing task-charge test now constructs its pseudo-instruction internally;
it makes no claim about a real library call. Low-level pseudo-instruction
constructors and serialization remain available for diagnostics.

The bundled `prime.s`, `expint.s`, and `ud.s` reference runtime helpers without
their bodies and therefore no longer receive bounds through those summaries.
Commenting C output calls does not remove helpers generated from division,
remainder or floating-point expressions. The `source-calls1` model marker
requires regeneration of v6 and earlier certificates. Earlier validation
archives describe their own source snapshots and remain unchanged.

## Resource synchronization, model v8

The thesis synchronizes top-level resources and pipeline buffers after every
instruction (pp.77,128,139). Previously a grouped block imported the retiring
task's joined cache while separate transfers skipped the exported global
instruction memory. This was a grouping-dependent resource boundary; cache
information loss alone did not establish an unsafe timing result.

The loader now initializes `Core.instrMem`, and one `importResources` operation
imports registers, shared data and instruction memory for both boundaries.
Grouped execution exports every completed task through `update` before the
next instruction. The retirement cache join remains. Resource import preserves
coordinates, clocks, targets, demand, busy state and pending task flags.
Model v8 retained separate graph-edge infeasibility cleanup; model v9 removes
that blanket cleanup and specializes only the selected guard.

The [composition argument](TIMING_COMPOSITION_CONTRACT.md#resource-synchronization-model-v8)
covers feasible straight-line grouping with unchanged edge-control handling.
Full CFG reduction correspondence remained a separate question at v8; the
occurrence and control-boundary repair is described below. The model-v8 full
regression suite passed, including independent
CLI generation/replay, and `cabal check` reports no errors or warnings.
[`TransferTimingTests`](../tests/TransferTimingTests.hs) compares serialized
states, histories and charges across straight-line grouping partitions with
dependent reads/writes and resumed continuations, under both arbiters. It also
checks resource ownership and pending-flag preservation. The original
two-instruction complete-state check failed before the repair. The
`resource-sync1` model marker requires regeneration of v7 and earlier
certificates. Historical archives retain their original source and executable
bindings.

## Occurrences and control boundaries, model v9

`Task.taskOccurrence` records the immutable instruction address and an issue
serial allocated by `PState.nextIssue`. Fetches advance this counter once;
progress of an existing miss does not. Source position replaces first-equal
syntax lookup. Targets, completion, charge attribution and flush matching use
the full occurrence identity, while stage conflicts use issue order. Identical
instructions at different addresses and successive loop iterations therefore
remain distinct. These fields are included in state identity and serialization.

Entry no longer clears all pending infeasibility flags. A selected conditional
guard receives current imported comparison information and its original PC.
If it already passed EX, its buffered result is reevaluated through the same
instruction transformer without changing the clock or original stage cost.
Reduction requires both graph and physical-address adjacency, checks whole
expressions for control transfers and leaves branch/call/return instructions
separate. The v8 resource joins and common import/export are retained.

Tests cover repeated arithmetic under every partition, exact completion
identities, complete frontend traces in both graph modes, same-address loops,
selection of guards evaluated ahead through pipeline overlap and reduction boundaries. The model-v9 full regression suite passes, including independent CLI generation
and replay; `cabal check` reports no errors or warnings. The detailed [composition argument](TIMING_COMPOSITION_CONTRACT.md#instruction-occurrences-and-control-boundaries-model-v9)
states its premises. No new fixed-point computation, general source-CFG proof
or hardware correspondence theorem is claimed. V9 certificates added
`occurrences1:control-boundary1`; regenerate older packets because evidence,
graph edges and bounds can change. Historical archives remain unchanged.

## Register identity and PC operands, model v10

The prior alias equality/ordering disagreed and `SL == SL` was false.
`canonicalRegister` now maps aliases to physical registers for all semantic
accesses, while preserving constructor enumeration values and binary tags.
Range endpoints are normalized before enumeration; multiple-register ordering,
duplicate rejection and writeback-overlap checks use the same identities.
Projection forgetting and source procedure-entry recognition also respect aliases.

A stage witness for `mov r0, pc` at address zero showed fetch saving four,
decode replacing it with global PC zero, and execution writing zero. V10 derives
this operand from the immutable occurrence address plus four at every decode
attempt, while ordinary operands come from current registers. This follows the
thesis's fetch definition (§6.8, p.133); it is not a new physical ARM convention.
Missing identities and unsupported addresses produce Unknown. PC comparisons
remain explicitly unsupported; computed successors retain existing checks.
The witness establishes an operand mismatch, not an accepted WCET underbound.

The [local argument](ANALYZER_SOUNDNESS.md#register-identity-and-pc-operands-model-v10)
states alias invariance and the operand rule with their quantified premises.
The [composition contract](TIMING_COMPOSITION_CONTRACT.md#register-identity-and-operand-import-model-v10)
connects them to existing instruction and resource transformers. General ISA,
flag, initialization, CFG and hardware correspondence remain open; bounded
exploration and deferred LR work are unchanged.

The v10 full regression suite passes. It covers register equality/order laws,
alias map/array/encoding/hazard identity, projection invalidation, register lists,
PC operands across warm/cold fetches and decode stalls, grouped/separate and
repeated execution, source prologue aliases, and explicit unsupported boundaries.
Certificate generation and replay pass; tests preserve all constructor wire tags
and require v9 model incompatibility. `cabal check` and whitespace checks pass.
The certificate model adds
`register-alias1:pc-operands1` without new state fields or binary tags. Regenerate
v9 and older certificates; historical archives remain unchanged.

## ALU operand coverage, model v11

Register `MVN` previously passed encoding and dependency handling but lacked an
execution case. `BIC` and `MOVLT` also lacked parts of the active instruction
path. These were coverage gaps, without a demonstrated accepted unsafe bound.
The shared `aluOperands` contract now supplies canonical dependencies and
destinations for the supported ALU subset, and validation uses that same
contract. It includes the old destination and CPSR for predicated moves, so
their hazards and post-write projection invalidation agree with execution.

`MVN` and `BIC` accept register and immediate sources. The existing EQ/NE/GE/LS/HI
conditional moves now accept both forms, and LT uses the same guarded union.
For uncertain predicates, both the assigned value and old destination survive.
Unsupported ALU forms produce `SEMANTICS UNKNOWN`; shifted operands remain
limited to the existing MOV subset, PC comparisons remain unsupported, and
there is no expansion of indirect control flow or architectural flag semantics.

The [accepted-form table and local argument](ANALYZER_SOUNDNESS.md#alu-operand-coverage-model-v11)
give the subset and quantified complement/BIC/predication properties. The
[composition contract](TIMING_COMPOSITION_CONTRACT.md#alu-transformer-composition-model-v11)
connects those results to register import, destination forgetting and resource
synchronization. Complete comparison-metadata, initialization, ISA, CFG and
hardware correspondence remain open. Fixed-point restoration and LR work stay
deferred.

The full v11 regression suite passes, including canonical dependency/write-set
contracts, unsupported forms, complement/BIC containment, concrete predicate
outcomes, stale-projection removal, PC sources and repeated instructions across
groupings and fetch conditions, both graph modes, and independent certificate
generation/replay. V10 evidence is incompatible as required; `cabal check` and
whitespace checks pass. These tests do not exhaust all accepted branch and
complementary-path cases; they do not close the comparison/CFG premises.
The model adds `alu-forms1` with no new task/state fields or wire tags; v10 and
older certificates must be regenerated. Historical archives retain their
original source/model context.

## Backward comparison and branch selection, model v12

The [guard projection contract](GUARD_PROJECTION_CONTRACT.md) follows thesis
§§6.6.4.2–3 from initialized comparison operands to saved backward restrictions
and branch selection. For the supported operand forms, the signed/unsigned
pair projections and register/constant backward filters preserve every feasible
operand pair. A manually constructed empty comparison control was not a
counterexample to that calculation.

The audit found a narrower correspondence defect. A feasible saved relation
can have no restriction on a register after a write or control join. Compound
branches previously used map-key union and could import a restriction absent
from another feasible component. `joinFeasibleProjections` now selects enabled
relation components and combines them by common keys and numeric hull. The
contract derives this union and records a counterexample made from valid
comparisons, a control join and `BGE`. Write invalidation is checked separately.

The active collector keeps live alternatives separate, does not resume joined
invariant history, and does not assign `back` to architectural registers. The
witness therefore establishes saved-projection correspondence failure, not an
accepted unsafe WCET bound. The initial comparison calculation and existing
branch-feasibility definitions remain in place. A branch without comparison
metadata now gives `SEMANTICS UNKNOWN: conditional branch requires comparison flags`,
including if pipeline overlap reaches it before the ordinary transfer check. This
replaces a partial exception; it does not introduce arbitrary initial flags.

The full model-v12 regression suite passes. Targeted checks exercise 127
initialized comparisons through production operand import and instruction
stages, their elementary projections and complementary guard selections,
aliased writes and sparse unions of real comparison results. Source tests cover
56 diamonds across seven predicates and both graph modes, plus the missing-CMP
Unknown diagnostic. Fresh certificate generation/replay, v11 incompatibility,
`cabal check` and whitespace checks pass. The before/after BGE witness confirms
that both feasible joined values survive the repaired saved projection. These
are correspondence checks, not a proof by testing. The evidence marker is
`guard-projections1`, prepended to the retained v11 markers; no state fields or
binary tags change. Regenerate v11 and older certificates. Historical archives
remain unchanged.

These v12 checks did not exhaust structured CFG compositions: multiple successive
source diamonds produced an explicit source/destination-mismatch `Unknown`.
The v13 iteration below repairs that witness. General initialization, other flag-setting instructions, complete
`Control` lattice laws, source/CFG correspondence and fixed-point restoration
remain open. LR work is deferred. The separate
[manuscript item M9](MANUSCRIPT_REVIEW.md#m9-correct-two-steps-in-the-guard-presentation)
corrects the p.111 intersection justification and pair-projection wording while
retaining the sound calculational direction.

## Exact CFG continuations, model v13

The preserved [source fixture](../tests/fixtures/control-flow/consecutive-branches.s)
contains three consecutive diamonds; two suffice to reproduce the old failure.
The former numerical cut could retain a later guard while removing its
predecessors. `prefixBefore` now extracts an exact common prefix boundary, and
`MOP.parallel` factors only a continuation shared by every completing path in
both forward arms. Whole recursive components remain intact; loop-exit handling
is unchanged. The [trace argument and scope](ANALYZER_SOUNDNESS.md#exact-cfg-continuations-model-v13)
state the finite-path and continuation-context premises.

The full v13 suite passes. Fifteen independent relation-graph fixtures preserve
instruction, guard and endpoint traces in both graph modes; 38 additional source
runs check consecutive/nested/empty-arm outcomes. The original fixture completes
with `R6=121`, `R8=231`, `R10=77`, and receives fresh certificates successfully
replayed in independent processes in both modes. V12 incompatibility,
`cabal check` and whitespace checks pass. Regenerate v12 and older certificates;
`cfg-continuations1` changes the model identity without transport changes.

Distinct source-level early returns still expose an unfinished-continuation
`Unknown`. The graph-level terminal tests do not establish source-return
correspondence. General calls/returns, cycles and source/ISA coverage remain
open; the backward guard calculation, bounded collector and deferred LR work
retain their existing scope.

## Local invariant certificates, model v14

The opt-in `--one-pass` route separates discovery from checking. It uses full
annotations on the original structured CFG, with calling continuations and
complete pipeline alternatives. The producer joins alternatives by collecting
union. The consumer checks initial inclusion, every reconstructed local
obligation and the supplied successor-coverage references. It accepts sound
nonleast annotations; it neither changes their contents nor runs convergence.

Absolute clock translation preserves relative delays and two-slot timing phase;
occurrence renaming preserves addresses, equality and issue order. Pending
tasks, instructions fetched ahead in sequence, caches and committed resources remain represented.
See the [local certificate contract](ONE_PASS_CERTIFICATE_CONTRACT.md) for the
concretization, fixed-point induction and composition arguments. Architectural
closure has independent producer/checker APIs and does not require count
inference or an optimizer.

The initial count language supplies affine assertions `c_i <= B_i(v)` at each
state partition, checked across every increment and bounded by a global vector.
Its producer currently supports acyclic annotation graphs. Source loops can
therefore require many partitions; this is not a compact ranking-function
inference algorithm. Unsupported count arguments yield Unknown, and invariant
stabilization never supplies a traversal bound.

Validated dense index witnesses let the consumer check the network LP directly
with exact primal feasibility, dual equations, multiplier signs and objective
agreement. No optimizer or generic map-based matrix reconstruction is invoked
by the local consumer. Conditional on local-operation and arithmetic costs,
checking is `O(S_local + nnz(A) + m + n)`; source/CFG reconstruction, transport,
operand bit lengths and state-operation costs are accounted for separately.
The [contract](ONE_PASS_CERTIFICATE_CONTRACT.md#work-performed-by-the-checker)
defines those costs and admission limits.

To exercise independent generation and validation:

```sh
cabal run wcetac -- direct5 --datadir benchmarks/proof-audit/loop-bound \
  --one-pass --tdm --certificate direct5.local
cabal run wcetac -- direct5 --datadir benchmarks/proof-audit/loop-bound \
  --one-pass --tdm --flow-budget 1 --verify direct5.local
```

The second command's budget does not constrain local checking: it is a producer
and reference-replay budget. The consumer reports annotation, obligation,
counter-inequality and LP-entry work. The regression suite checks the separate
process path, modified semantic/count/timing/LP witnesses, nonleast invariants,
repeated calls, branches, version mismatch and incomplete generation. Direct
sparse LP checks are compared against analytic and native-solver witnesses,
including solver column order beyond ten dimensions.

The full v14 regression suite passes; the [validation record](../audit/2026-10-28/one-pass/validation.json)
and [test log](../audit/2026-10-28/one-pass/regression.log) preserve this run.
Independent CLI witnesses for direct recursion, mutual recursion and a
two-node unconditional cycle now return explicit frontend Unknown results
without writing a certificate. The local frontend admits at most 10,000 CFG
construction entries, and each local instruction admits at most 256 pipeline
microsteps; these limits never substitute for traversal-count proofs.

The transport is version 2 with model v14 and distinct local/reference payload
kinds. Earlier certificates require regeneration. Reference replay remains the
default pending the remaining machine/initialization and source/CFG
correspondence audit. This is a deliberate migration gate: passing the new
tests does not close those proof obligations or reproduce published performance
claims. LR-model work remains deferred.

## Invariant-domain admission, model v15

Every local annotation now passes resource-domain admission, including a terminal
alternative with no incoming reference. Checks cover core, pipeline and task
register files; CPU, pipeline and task shared memories; every instruction-cache
copy; and buffered operands. Invalid signed intervals, mismatched CPSR/value
positions, unsupported comparison bits or projection keys, unaligned load
provenance, incorrect memory/cache dimensions and inconsistent cache entries
produce Unknown. Valid nonleast alternatives remain admissible.

The preserved regression appends an unreferenced terminal annotation with
`R0 = RegVal (3,2)`. In v14 it escaped successor inclusion; v15 checks admission
before either terminal handling or transfer. This demonstrates a representation
gap, not an accepted unsafe WCET. The [domain argument](INVARIANT_DOMAIN_CONTRACT.md)
states what inclusion proves and keeps transformer correspondence separate.

The current model is v15 with `domain-admission1`, retaining transport version 2.
Certificates from v14 or earlier require regeneration. The v14 audit above is
historical evidence for its recorded sources. The default consumer remains
reference replay while the wider soundness obligations are audited.

The [v15 validation record](../audit/2026-10-28/domain-admission/validation.json)
and [regression log](../audit/2026-10-28/domain-admission/regression.log) identify
this iteration. The full suite passes, including malformed resource copies,
disconnected terminal admission, valid wider invariants, fresh local/reference
certificates and v14 model incompatibility. Independent `direct5` TDM generation
reports 193 cycles; validation with `--flow-budget 1` checks 39 annotations,
44 local obligations, 32 transfers, 1,534 counter inequalities and 52 LP entries.
These measurements preserve the witness and local work accounting; they are
not a substitute for the remaining mathematical correspondence obligations.

## Initialization and instruction correspondence, model v16

The [entry argument](INITIALIZATION_CONTRACT.md) specifies concrete initial
states at the `Program` boundary, then derives loader coverage. The loader
checks entry addresses and register bindings, computes constant footprints
without machine-word wraparound, handles zero-footprint arrays without
iteration, and clears prior instruction-cache contents. Byte packing uses
the correct 0/8/16/24 offsets and admits byte-valued characters only.

The [instruction argument](INSTRUCTION_TRANSFORMER_CONTRACT.md) maps supported
families to their calculated effects. Real overlapping-source witnesses showed
that STR could invalidate a load link, then a pending ADD, conditional MOV or
CMP could restore old operand metadata. Retirement now applies only actual
instruction writes and forgets provenance in buffered results. Current memory,
numeric values and comparison possibilities remain represented. Fresh scalar
loads establish provenance from current memory. This witness did not establish
an accepted unsafe WCET.

The same audit found source SWI accepted with no exception-handler semantics or
timing contract. It now produces Unknown before certification, including through
stage shortcuts. Internal library-summary instructions remain outside source
analysis as established in v7.

The current model is v16, adding `initialization1:instruction-effects1` while
retaining transport version 2. Certificates from v15 or earlier require
regeneration. These local mathematical arguments do not close source-directive,
CFG, complete scheduling or hardware-timing correspondence. The default remains
reference replay.

The [v16 validation record](../audit/2026-10-28/instruction-correspondence/validation.json)
and [full regression log](../audit/2026-10-28/instruction-correspondence/regression.log)
record the tested sources. Initialization tests check the independent entry
convention, image placement, recursive constant footprints and byte packing.
Instruction tests exercise decode, execute and retirement against concrete word
operations, including numeric tags, wraparound boundaries, aliases, predication,
uninitialized values and register frames. Source overlap witnesses and
CMP→write→branch projection preservation run under both arbiters.

The full suite passes, including reference/local certificate generation and
v15 incompatibility. Independent `direct5` TDM production still reports 193
cycles; the consumer with producer budget 1 checks 39 annotations, 44 obligations,
32 transfers, 1,534 counter inequalities and 52 LP entries. Independent SWI CLI
runs in both modes report Unknown and create no certificate. These are
implementation witnesses; the linked derivations state the mathematical claims.

## LP relaxation is intentional

The publication's flow model uses a network-incidence structure with independent
integer capacities. The mathematically valid total-unimodularity conclusion
concerns integral vertices and the existence of integral basic optima. The
article's Proposition 1 uses broader wording that needs this qualification;
not every feasible point is integral. The argument does not automatically cover
arbitrary coupled loop constraints. Fractional feasible points alone do not
refute the intended relaxation. See the corrected
[LP certificate argument](LP_CERTIFICATE_ARGUMENT.md).

The repaired checker does not assume integrality: it checks a primal/dual proof
for the continuous problem actually generated. The previous rejection failures
were missing dual-sign/domain checks and rounding in the acceptance predicate.
Regression tests include both an integral false optimum and a fractional false
optimum that the previous predicate accepted.

## Build and tests

Validated toolchain target: GHC 9.8.4, Cabal 3.10, GLPK 5.0, Linux x86-64.
`cabal.project` pins the compiler and Hackage index; `cabal.project.freeze` records
the resolved Haskell dependencies. Native GLPK and zlib development headers and
libraries must be installed separately. The default build enables optimization
level 1. On systems with a nonstandard GLPK prefix, pass
`--extra-include-dirs=PREFIX/include --extra-lib-dirs=PREFIX/lib` to Cabal.

```sh
cabal update
cabal build all
cabal test --test-show-details=direct
cabal run wcetac -- direct5 --datadir benchmarks/proof-audit/loop-bound --check
```

Tests import production modules. They cover exact LP acceptance/rejection and
native GLPK statuses, concrete enumeration for interval operations and must-cache
joins, instruction round trips and rejection, complete serialization and changes
to pipeline context that the historical equality ignored. These are component
regressions; they are not a proof of the whole analyzer.

## Benchmark procedure

The supplied `.s` files are the actual analysis inputs. This iteration does not
recompile the C benchmarks with a guessed compiler. For example, `data/fdct.c`
contains an accidental path and cannot currently serve as a reproducible C build.
Input equivalence to the original publication's assembly has not been established.

```sh
python3 scripts/benchmark.py \
  --binary "$(cabal list-bin wcetac)" \
  --output benchmark-results
```

The default matrix contains the 12 Table 6 benchmarks, LR/TDM and reduced/original
graphs. Each case generates its own certificate and launches a separate consumer
process. The runner records input and executable SHA-256 hashes, revision/working
tree status, exact commands, wall times, return codes, timeouts, certificate size,
WCET and complete logs. The destination must be new. Use `--benchmarks bs bsort`,
`--arbiters lr`, `--reductions original`, `--timeout 30` or `--jobs 2` for targeted
runs. The default per-process Haskell heap cap is 1024 MiB; change it with
`--heap-mb`. Complete replay certificates can require substantial decoded memory.
Concurrent timings are throughput diagnostics, not comparable performance
measurements. A failed or timed-out run remains in the results and returns failure.

`benchmarks/published-table6.json` transcribes the WCET columns of Table 6 in
*Certifying execution time in multicores*, Science of Computer Programming 111
(2015), pp. 505–534. Differences are reported as observations, never automatically
classified as a correction or regression: source revision, assembly, model and
measurement setup must first be reconciled. The 78% checking-time improvement and
2.33× size-reduction claims concern the historical checker and are not validated
by reference replay.

## Remaining obligations

1. Map the existing calculational derivations to implemented operations and audit
   their correspondence. This includes recovery changes, interval ordering,
   register joins, branch refinement, memory operations and widening. Reuse valid
   derivations; do not replace them with benchmark agreement.
2. Establish the meaning of instrumented iteration counts as upper bounds on
   concrete edge traversals. The frontier repair supplies an explicit
   [contract and proof outline](LOOP_COUNT_CONTRACT.md); complete the
   correspondence proof for its transformers, graph traversal and entry/return
   handling. Invariant closure alone does not establish this.
3. Complete correspondence of pipeline transitions, resource synchronization
   and graph reduction with the thesis. The active frontier preserves live
   alternatives separately; it does not use maximum-cost selection. Any future
   combination of alternatives must use a justified abstract join or another
   derivation preserving state and timing coverage. Equal elapsed cost alone
   does not supply that justification.
4. Differentially validate supported instruction and timing semantics against a
   concrete reference. Unsupported encodings now fail closed; this may expose
   inputs that previously ran with silently changed semantics.
5. Close the implementation-correspondence premises of the new v14 local checker
   before changing the default consumer. Extend its restricted affine count
   producer to compact cyclic arguments if needed; preserve independent
   architectural closure. Reduction and compression remain deferred for this
   mode. The complete transport repeats memory and pipeline objects; preserving
   their sharing is a separate way to reduce decoding memory without discarding
   semantic evidence.
6. Reconcile the original benchmark artifacts and hardware assumptions before
   reproducing publication tables. The fixed LR rate/latency and two-slot TDM
   model are intentional experimental settings; absence of explicit interleaving
   enumeration is not by itself a multicore-analysis defect.

These are separate from LP optimality. A correct LP certificate proves the optimum
of the generated model; a WCET guarantee additionally requires that the model
soundly bounds every permitted program execution on the specified architecture.

## Source correspondence, model v17

The active source boundary is described in
[SOURCE_CORRESPONDENCE_CONTRACT.md](SOURCE_CORRESPONDENCE_CONTRACT.md). It fixes
byte widths, strings, common allocation, relocation and instruction metadata,
and checks original source successors and structured continuations independently
of invariant evidence. Partial byte images use signed interval hulls. Unsupported
text data/code interleaving produces Unknown; older benchmark assembly may need
a sparse instruction-image extension before it is admitted.

Model v17 adds `source-correspondence1`; v16 and earlier certificates require
regeneration. Both the reference and one-pass routes use the new source checks.
The default consumer remains reference replay. Physical-hardware applicability
is outside this iteration's objectives. Full pipeline and timing correspondence
with the declared thesis model remain the next soundness work.

The [v17 validation manifest](../audit/2026-10-28/source-correspondence/validation.json)
records the full regression pass, model incompatibility checks, package and
whitespace checks, source hashes and independent CLI runs. Fresh direct5 local
evidence still gives 193 cycles and validates with flow budget one: 39
annotations, 44 local obligations, 32 transfers, 1534 counter inequalities and
52 sparse LP entries. A new literal-pool/two-byte-data fixture generates and
validates a 55-cycle certificate. Falling through into a literal pool and an
unresolved data relocation each produce Unknown without a certificate. These
are implementation witnesses for the written source contract, not a replacement
for its preservation argument or the remaining whole-pipeline theorem.
