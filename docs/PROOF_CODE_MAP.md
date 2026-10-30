# Proof-to-code map

This map records the obligations connecting the manuscripts to the current
recovery implementation. It is a traceability document, not a proof of the
analyzer. A successful replay, a matching published estimate, and a sound
abstract transformer establish different things.

**T** denotes V. Rodrigues, *Semantics-based Program Verification: An Abstract
Interpretation Approach* (PhD thesis; supplied copy dated December 2012).
**A** denotes *Certifying execution
time in multicores*, Science of Computer Programming 111 (2015), 505–534. Page
numbers below are printed page numbers. The supplied PDFs are external research
inputs; they are not bundled with this repository. See the
[manuscript review](MANUSCRIPT_REVIEW.md) for mathematical corrections and
[recovery results](RECOVERY_RESULTS.md) for the separately recorded executable
experiments. The [LP certificate argument](LP_CERTIFICATE_ARGUMENT.md) gives the
checker theorem and its exact implementation assumptions in more detail.
The [whole-analyzer argument](ANALYZER_SOUNDNESS.md) states the conditional
end-to-end theorem and separates its remaining premises. Its
[local containment sketches](ANALYZER_SOUNDNESS.md#local-containment-arguments-for-repaired-values)
give general arguments for the repaired numeric transformers, register unions
and conditional writes under explicit initialization and flag assumptions.

The foundation is the thesis's calculational abstract interpretation and
fixed-point argument (T §3.7, p.38; §6.6.4.1, p.102). The review checks that
implemented transformers realize those derivations; an independently designed
simulation relation is not a prerequisite. Model v8 restores their prescribed
per-instruction resource boundary, as detailed in the
[composition contract](TIMING_COMPOSITION_CONTRACT.md#resource-synchronization-model-v8).
Model v9 retains that boundary and adds occurrence identity and selected-guard
specialization; the full v9 regression suite passes, including CLI generation and replay.
Model v10 additionally repairs canonical register identity and the
occurrence-local PC operand, following the fetch rule in T §6.8, p.133.
Its full regression suite passes, including fresh certificate generation and
replay; earlier test records identify their own source versions.
Model v11 adds a shared ALU operand contract, register/immediate
complement and bit clear, and complete source forms for the supported
conditional moves. Its [local argument](ANALYZER_SOUNDNESS.md#alu-operand-coverage-model-v11)
composes the word and guard containment rules. Its full regression suite passes,
including both graph modes, certificate generation/replay and v10 incompatibility.
Model v12 follows the calculated backward comparison through saved
projections and branch selection. Its [guard contract](GUARD_PROJECTION_CONTRACT.md)
states the initialized-operand invariant and sparse-disjunction repair, without
replacing the thesis's method. The full model-v12 suite passes, including
real-comparison guard checks, both source graph modes, generation/replay and
v11 incompatibility; v11 evidence requires regeneration. Complete `Control`
lattice laws and source/CFG correspondence remain open.

Model v13 repairs shared-continuation factoring in `MOP.parallel`
using `IR.prefixBefore`. Its [local trace argument](ANALYZER_SOUNDNESS.md#exact-cfg-continuations-model-v13)
preserves complete prefixes at a boundary reached by every arm, without
numerical-label pruning. The validation record is in that section. V12 evidence
requires regeneration; general source/CFG and call/return correspondence remain
open.

Model v14 adds an opt-in `--one-pass` route with a collecting fixed-point
producer and independent local closure/count checking. The
[contract](ONE_PASS_CERTIFICATE_CONTRACT.md) gives its powerset representation,
phase-preserving clock/occurrence normalization, affine traversal counters and
progress argument. The producer's initial count domain uses a DAG of state
partitions; compact general affine loop summaries are not claimed. The legacy
componentwise lattices are not thereby repaired. Existing frontier/reference
replay remains available. Table rows describing that route retain their
historical and reference-specific scope; the v14 rows identify the new route.
Earlier validation records do not establish v14 validation.

Model v21 implements the agreed LR soundness milestone for the declared
blocking local pipeline. [LRService](../src/Analyzer/LRService.hs) provides
exact parameterized service calculations; `certificateService` binds their
identity, and model-aware normalization removes LR's former TDM phase
restriction. The [joint envelope/clock argument](LR_COMPOSITION_ARGUMENT.md)
connects the supplied absolute LR guarantee to the scheduler/cache calculation
and existing certificate theorem. Historical version-labelled findings below
retain their original scope; they are not new unresolved claims about v21.

The mathematical target is conditional: sound abstract transitions and an
invariant containing the initial states and closed under every transition imply
that the invariant covers every reachable concrete state. A least invariant is
not required for safety. WCET additionally requires conservative timing costs and
flow bounds, a mapping from each permitted execution into the optimization
model, and a valid upper bound for that model's objective. Termination of analysis
is a separate obligation.

Status terms distinguish **derivation** (a mathematical argument with stated
premises), **checked** (specific executable correspondence tested), **mismatch**
(an identified difference or failed law), and **open** (correspondence not
established). None means that all implementation paths have been formally
verified.

| Obligation and manuscript location | Current implementation | Correspondence and remaining assumptions |
| --- | --- | --- |
| **1. Input and instruction semantics.** T §6.6.2, p.97; A §4, pp.516–518. The analyzed transition system must describe the supplied program. | [Analysis.hs](../src/Analyzer/Analysis.hs): `analysis`; [Encoder.hs](../src/Arm/Encoder.hs): `encode`; [Decoder.hs](../src/Arm/Decoder.hs): `decode`; [ARM5StagePipeline.hs](../src/Analyzer/ARM5StagePipeline.hs): `FiveStagePipeline` instance. | **Checked:** `testEncoding` exercises supported internal encodings and rejects specified lossy/unsupported forms. The format is an internal `Word64` representation, not ARM binary encoding. Model v7 removes automatic library/helper summaries: ordinary calls execute supplied supported bodies; missing/non-code targets and unsupported branch exchange yield Unknown. `LibraryCallTests` checks actual helper results and caller branches in both graph modes. **Open:** complete correspondence of parsing, loading, memory, flags and supported instructions with the thesis semantics. Round trips alone do not establish execution semantics. |
| **2. Interval representation and arithmetic.** T §6.6.3, pp.97–101; §6.6.4.1, pp.102–104, especially (6.18). | [ValueAbstraction.hs](../src/Analyzer/ValueAbstraction.hs): `toInt32`, `machineRange`, `Num Interval`, `PartialOrd Interval`, `Lattice Interval`; [Register.hs](../src/Arm/Register.hs): numeric joins and projections. | **Derivation:** each operation must contain all modular 32-bit results under the declared concretization. **Checked:** small-interval/boundary arithmetic and register-domain tests; subtraction and wrap handling were repaired. Interval comparison now distinguishes signed inclusion, equality and incomparability, including shared endpoints. Numeric register tags join by hull and project by intersection; uninitialized register alternatives cannot silently become zero. **Open:** raw interval `meet` can still represent emptiness by reversed endpoints, and raw interval bottom is undefined. These local repairs do not prove the surrounding products, flags or complete instruction semantics. Printed signed/unsigned representation inconsistencies are recorded separately in the manuscript review. |
| **3. Guard projection and backward refinement.** T §6.6.4.2–3, pp.105–113. | [ARM5StagePipeline.hs](../src/Analyzer/ARM5StagePipeline.hs): `pairs`, `unsignedSegments`, `unsignedPairs`, `backwardAnalysis2`, `compareRegs2`, `backwards''`, `branchComparison`, `joinFeasibleProjections`, legacy-named `widening`. | **Derivation:** the [v12 guard contract](GUARD_PROJECTION_CONTRACT.md) establishes feasible-pair containment for initialized comparison operands and distinguishes relation possibility from sparse-map emptiness. Feasible guard disjuncts join by common keys and numeric hull; a valid joined-control witness exposes the old union-of-keys error. A missing comparison gives explicit Unknown, including when pipeline overlap reaches execution before the selected CFG transfer. **Checked previously:** concrete projection tests cover aliases, strict boundaries and signed intervals crossing zero. **Checked:** the full v12 suite passes, including 127 real comparison fixtures, joined-control/complementary-path checks, 56 source diamonds in both graph modes and certificate generation/replay. `cabal check` and whitespace checks pass. **Open:** complete `Control` lattice laws, initialization, other flag-setting instructions, full source/CFG composition and the role of saved projections in fixed-point restoration. The active collector does not resume joined histories; no accepted unsafe bound is established by this witness. The function named `widening` is not a termination theorem. [M9](MANUSCRIPT_REVIEW.md#m9-correct-two-steps-in-the-guard-presentation) records the separate p.111 corrections. |
| **3a. Word data memory and committed state (recovery obligation).** The instruction/state correspondence in T §6.6 and A §4 requires stores and subsequent loads to preserve concrete execution possibilities. | [Memory.hs](../src/Arm/Memory.hs): `writeMemWord`, `writeMemWords`, `memoryJoinEither`; [ARM5StagePipeline.hs](../src/Analyzer/ARM5StagePipeline.hs): `readAddrsFrom`, `storeMultiple`, `loadMultiple`, `invalidateMemoryLink`; [PipelineModel.hs](../src/Analyzer/PipelineModel.hs): `regular`, `fileToContext`, `completedWriteback`, `isDone`. | **Derivation/checked:** the [memory contract](MEMORY_UPDATE_CONTRACT.md) gives a cellwise containment argument for definite singleton stores and weak updates to alternative targets. Model v3 separates committed memory from stale task snapshots, reads current cells on stack restoration, and invalidates stale load provenance. Finite store/join and stage-transition tests check these cases. **Open:** complete machine/pipeline correspondence, initialization/calling conventions and all address expressions. Supported accesses are aligned bounded words; unsupported widths/forms fail explicitly. `DataMem.bottom` denotes uninitialized storage and is not the empty-set identity of its numeric union operation. |
| **3b. Bitwise and shift semantics (recovery obligation).** T §6.6.4.1's instruction transformer must contain every supported concrete word result. | [WordSemantics.hs](../src/Analyzer/WordSemantics.hs): `bitwiseWord`, `complementWord`, `clearBitsWord`, `shiftWord`; [ARM5StagePipeline.hs](../src/Analyzer/ARM5StagePipeline.hs): instruction dispatch. | **Derivation/checked for earlier rules:** known-bit overapproximation replaces invalid bitwise endpoint calculations; modular left shift, signed arithmetic right shift and unsigned logical right shift have separate rules. Register shift counts use their low byte; signed long multiplication retains both result words. **V11 derivation/implemented:** complement reverses signed endpoints exactly; BIC composes complement with the known-bit AND transformer. **Open:** complete dispatch/flag correspondence and surrounding register joins. These changes do not establish the whole instruction semantics. |
| **3c. ALU operand and write-set coverage.** T §6.6.4.1, p.102 and §6.8, pp.133–139: instruction semantics, stage dependencies and resource update must describe the same instruction. | [Instruction.hs](../src/Arm/Instruction.hs): `aluOperands`; [PipelineModel.hs](../src/Analyzer/PipelineModel.hs): `operators`; [ARM5StagePipeline.hs](../src/Analyzer/ARM5StagePipeline.hs): stage validation, dispatch, `writtenRegisters`. | **Mismatch repaired/derivation/checked:** register MVN previously had no execute case; BIC and MOVLT lacked parts of the active path. The shared contract supplies dependencies and all potential destinations, including the old destination/CPSR dependencies for conditional moves. Register/immediate forms use the existing predicated union; retirement forgets obsolete destination projections. Unsupported ALU forms yield Unknown. The [family table and argument](ANALYZER_SOUNDNESS.md#alu-operand-coverage-model-v11) state the exact subset and conditional containment. The full v11 suite passes, including stage predicates, aliased projection forgetting, grouping and both source graph modes. **Open:** complete source/ISA restrictions and non-ALU dispatch correspondence. The subsequent v12 guard audit addresses local comparison and complementary cases separately; it does not establish complete CFG coverage. The coverage witnesses do not establish an accepted unsafe WCET bound. |
| **4. Must-cache abstraction.** T §6.7.3–4, pp.123–125; A §4, p.517. | [LRU.hs](../src/Analyzer/LRU.hs): `mergeMustLRU`, `mergeLRU`, `mergeBoxLRU`, `access`; [Memory.hs](../src/Arm/Memory.hs); [PipelineModel.hs](../src/Analyzer/PipelineModel.hs): `cacheToContext`. | **Checked:** small-family join checks cover common residency, maximum ages and retained empty age slots. A concrete full-cache hit/miss sequence additionally exposed a false must-hit when a hit's recency update was not committed; cache propagation now follows actual fetch transitions, including before a flush, and rejects ambiguous concurrent fetches. **Open:** complete access-sequence transfer and pipeline correspondence. Assumptions include the implemented LRU instruction cache; a must miss is not proof that every concrete execution misses. |
| **5. Hybrid pipeline state preservation.** T §6.8, especially pp.137–139; A §4.1, p.519. Both require preserving relevant alternative states at joins. | [Pipeline.hs](../src/Arm/Pipeline.hs): `Eq PState`, `Eq Coord`, `PartialOrd Pipeline`, `Lattice Pipeline`; [PipelineModel.hs](../src/Analyzer/PipelineModel.hs): `merge`, `livePipelineState`; [Frontier.hs](../src/Analyzer/Frontier.hs): `advance`, `record`. | **Historical mismatch repaired:** cost-only equality and maximum-state selection did not establish state coverage. The active frontier keeps alternatives separate; the pipeline boundary now accepts only one state or identical copies, and state equality preserves fields and slot positions. History joins retain timing snapshots. Scalar `Ord` is an ordering convenience, not an abstract state-coverage order. A justified abstract join remains admissible. **Open:** complete stage/cache/hazard/flush correspondence and timing-charge preservation. The manuscripts explicitly discuss timing anomalies; these are correspondence obligations rather than an allegation that the theory ignores them. |
| **5a. Per-instruction resource synchronization.** T §6.3 p.77; §6.8 pp.128,139: resource joins after each instruction and `dataFlow = updateCPU . FP# . updateHS`. | [Loader.hs](../src/Arm/Loader.hs): `loadProgram`; [PipelineModel.hs](../src/Analyzer/PipelineModel.hs): `isDone`, `importResources`, `merge`; [Interpreter.hs](../src/Analyzer/Interpreter.hs): `collection`, `squash`; [Semantics.hs](../src/Analyzer/Semantics.hs): `update`. | **Derivation/checked:** grouped execution imported the retiring task's joined cache; separate execution skipped exported `Core.instrMem`. The complete-state regression failed before the repair; the v8 full suite passed. Model v8 initializes that field and shares resource import after each instruction, retaining the retirement cache join. The [composition argument](TIMING_COMPOSITION_CONTRACT.md#resource-synchronization-model-v8) covers regrouping of the common transformer for feasible straight-line execution. Resource import preserves pending task flags; v9 removes blanket graph-entry cleanup and handles selected guards as below. **Open:** complete CFG reduction and machine correspondence. The earlier cache difference was not itself a demonstrated unsafe bound; cache-component order does not imply outer powerset inclusion. |
| **5b. Instruction occurrences and selected control.** T §6.8, pp.128,138–139: hybrid tasks, instruction lifting and sequential composition. | [Pipeline.hs](../src/Arm/Pipeline.hs): `InstructionOccurrence`, `Task`, `PState`; [PipelineModel.hs](../src/Analyzer/PipelineModel.hs): `selectOccurrence`, `prepareBranch`, `isDone`, `flush`, `stalled`; [Interpreter.hs](../src/Analyzer/Interpreter.hs): `collection`, `chargeCompletions`. | **Derivation/implemented:** immutable fetch address plus issue serial identifies each dynamic task; full identities index targets, retirement and flush preservation, while stage conflicts use issue order. Repeated instructions are accepted. Only the selected conditional guard is refreshed from current CPSR and original PC; reevaluating an already executed guard buffer preserves its cost and clock. The [composition argument](TIMING_COMPOSITION_CONTRACT.md#instruction-occurrences-and-control-boundaries-model-v9) treats this as auxiliary bookkeeping and existing-transformer specialization, not a new domain order or fixed-point method. Regressions cover repeated instructions, guards evaluated ahead through pipeline overlap and conditional self-loops in both graph modes; the full v9 regression suite passes. **Open:** complete stage/guard and source-trace correspondence. The prior self-loop witness reported Unknown, not an accepted underbound. |
| **5c. Register identity and operand import.** T §6.6.4.1, p.102; §6.8, pp.133–134: instruction transformer and fetch/decode buffer. | [RegisterName.hs](../src/Arm/RegisterName.hs): `canonicalRegister`, `Eq`, `Ord`; [Register.hs](../src/Arm/Register.hs): register/stub access; [PipelineModel.hs](../src/Analyzer/PipelineModel.hs): `occurrencePc`, `decodeOperands`. | **Derivation/checked:** v10 makes register read/write, map identity, projection forgetting, encoding and hazard bits invariant under alias substitution. PC operands follow the thesis's occurrence-address-plus-four fetch rule on fresh decode and retries; ordinary operands read current registers. The [local argument](ANALYZER_SOUNDNESS.md#register-identity-and-pc-operands-model-v10) composes those input rules with existing transformer containment. The old stage witness wrote zero for `mov r0, pc` at address zero, not the specified four; it was not an accepted WCET underbound. PC comparisons now give explicit Unknown. Register laws, alias/projection cases, PC operand stages/groupings, supported source spellings and malformed boundaries pass, as does the full v10 suite with certificate generation/replay. **Open:** full instruction dispatch, flags, initialization and source-CFG correspondence. |
| **6. Fixed-point stabilization and execution counts.** T §§3.7, 6.4, 6.6.5, pp.38, 81–87, 113–119; A §4, p.517. | Reference route: [Frontier.hs](../src/Analyzer/Frontier.hs): `explore`, `walk`, `advance`, `record`; [Interpreter.hs](../src/Analyzer/Interpreter.hs): `transfFrontier`; [Analysis.hs](../src/Analyzer/Analysis.hs): `analysisWithLimit`. Historical path: [Chaotic.hs](../src/Analyzer/Chaotic.hs) and [ProgramFlow.hs](../src/Analyzer/ProgramFlow.hs). | **Derivation:** post-fixed-point closure establishes reachability coverage, not a traversal bound. The [count contract](LOOP_COUNT_CONTRACT.md) gives a conditional prefix-simulation argument for the new traversal: separate active paths from invariant history, count feasible transfers, retain all continuations and maximize completed-path counts only after complete exploration. Budget exhaustion or unsupported/unfinished continuations return unknown before LP construction. **Historical mismatch/checked:** the immutable [loop-bound audit](LOOP_BOUND_AUDIT.md) records body/exit counts `1/0` for `indirect5` and `memory5`, versus concrete `5/1`; the old CLI rejected both as LP-infeasible, so no accepted unsafe-WCET witness was shown. **Open:** general soundness of the reused machine transformers and CFG mapping; fixture agreement does not discharge those premises. |
| **7. Dependency-graph reduction.** T §7.1, pp.142–145; A §5.1, pp.520–521. | [IR.hs](../src/Analyzer/IR.hs): `transform`; [MOP.hs](../src/Analyzer/MOP.hs): conditional-loop construction; [Analysis.hs](../src/Analyzer/Analysis.hs): `accAnalysis`, `transformACC`. | **Derivation/implemented:** v9 requires graph and physical-address adjacency, checks every instruction for control transfer, and retains branch/call/PC-return boundaries in addition to source-edge count checks. The frontend represents conditional self-targeting branches by loops with empty bodies. Straight-line contraction composes the same per-instruction transformers. **Open:** full entry/exit and source-CFG preservation, including general cycle reconstruction. Reduced mode reruns analysis. Different estimates alone prove neither unsoundness nor improvement. `transformACC` removes recursive subgraphs in the legacy consumer; public replay does not use that consumer path. |
| **8. LR abstraction and arbitration.** T §§8.1, 8.4–5, pp.167–168, 175–177; A §§6.1–2, pp.527–529, (19)–(27). | [LRService.hs](../src/Analyzer/LRService.hs): `mkLRContract`, `lrCompletion`, `lrBlockingCompletion`; [PipelineModel.hs](../src/Analyzer/PipelineModel.hs): `sharedAccess`, `timeToContext`; [TimingModel.hs](../src/Analyzer/TimingModel.hs); [Serializer.hs](../src/Analyzer/Serializer.hs): `certificateService`. | **Derivation/implemented, v21:** exact rational parameters and outward rounding give the blocking calculated finish. The [joint envelope/clock induction](LR_COMPOSITION_ARGUMENT.md) composes the supplied absolute LR guarantee with the scheduler and common cache-access prefix, including extra abstract misses and actual responses longer than the calculated increment. Contract identity is checked independently; LR requestors and normalization no longer depend on TDM slots/phase. The [reassessment](LR_ABSTRACTION_REASSESSMENT.md) separates service calculation from supplied-bound representation. Soundness requires containment; completeness and abstract-flow equality remain optional stronger claims. **Scope:** unit blocking requests and the stated pipeline; general overlapping local requests require new waiting semantics. Optional TDM whole-pipeline composition remains separate. No controller or additional hardware objective is required. |
| **9. Flow/timing abstraction into LP and integrality.** T §7.2.2–3, pp.147–151; A §5.2, pp.521–523. | [Interpreter.hs](../src/Analyzer/Interpreter.hs): `chargeCompletions`; [Frontier.hs](../src/Analyzer/Frontier.hs): `exploreAlternativesWithTiming`; [TimingLP.hs](../src/Analyzer/TimingLP.hs): `timingProgram`. Legacy PC/node mapping remains in [ILP.hs](../src/Analyzer/ILP.hs) for diagnostics. | **Derivation/checked:** the [v6 composition contract](TIMING_COMPOSITION_CONTRACT.md) connects completed represented paths to nonnegative dynamic-edge flows and direct transfer costs, using the actual entry and return destinations. Clock differences telescope under retirement charges; edge maxima bound every occurrence. The incidence matrix with unit bound rows supports integral vertices, but upper-bound checking does not require TU or integral witnesses. **Historical mismatch repaired:** the fixed `d0 = 1` excluded helper-before-main traces; missing return flow additionally produced accepted bound 135 below terminal clocks 408/414. Both layouts now have explicit dynamic flow. **Open:** source/CFG and concrete machine-timing correspondence; source calls now require supplied bodies rather than library summaries; arbitrary extra coupled constraints need their own integrality argument. |
| **10. LP certificate checking and solver boundary.** T §7.2.4, pp.151–152; A §5.2. | [TimingLP.hs](../src/Analyzer/TimingLP.hs): `calculationTimed`; [ILP.hs](../src/Analyzer/ILP.hs): `checkerProblem`; [LPChecker.hs](../src/Analyzer/LPChecker.hs): `checkCertificate`, `certifySolverResult`; [GLPK/Solver.hs](../src/Data/LinearProgram/GLPK/Solver.hs): `glpSolveVars`. | **Derivation/checked:** exact rational feasibility, proper dual signs, `A^T y = c` for free columns, and equal primal/dual/claimed objectives certify the generated continuous LP. Nonnegativity is encoded as explicit rows. `LPCheckerTests` and `TimingLPTests` exercise valid/invalid witnesses, dynamic-flow feasibility and native statuses. Supplier reconstruction must pass the same exact checker; consumer acceptance never rounds. Successful solver termination alone is insufficient: optimal status is required. This proves LP optimality, conditional on row/column extraction and upstream model soundness. |
| **11. Published invariant checker versus recovery replay.** T §7.2.5, p.154; A §5, pp.520–525. | [ACC.hs](../src/Analyzer/ACC.hs): `receiver`, `senderTo`; [Analysis.hs](../src/Analyzer/Analysis.hs): `analysisWithTimingLimit`; [Chaotic.hs](../src/Analyzer/Chaotic.hs): `chaotic Consumer`, `cpuCoveredBy`. | **Reference-route mismatch by design/checked:** replay recomputes the source analysis, compares complete invariant/count/timing-ledger evidence, then checks the witness against regenerated costs and bounds without optimization. It does not implement the published one-pass proof-checking algorithm or establish its performance claim. Legacy local checking now rejects uncovered successors instead of repairing the supplied evidence; its complete traversal/closure proof remains **open**. Producer and replay share the analyzer. |
| **12. Transport and source/model binding.** T §7.1 and A §5 describe certificate reduction; complete transport is an additional executable obligation. | [Serializer.hs](../src/Analyzer/Serializer.hs): `CertificateFile`, `readCertificateFile`, `writeCertificateFile`, `sameEvidence`, binary instances; [Main.hs](../app/Main.hs): `validateFile`. | **Checked:** complete-state round trips and corruption rejection in `CertificateTests` and `CLIIntegrationTests`; source, graph mode and arbiter are checked against independent CLI inputs. Binary comparison bypasses coarse semantic equality. The version/model identifier is explicit metadata, not a signature or executable hash. Full evidence replaces lossy historical transport; repeated shared objects cause documented decoding resource failures. |

The component test names above are in [SemanticsTests.hs](../tests/SemanticsTests.hs),
[MemoryTests.hs](../tests/MemoryTests.hs),
[PipelineMemoryTests.hs](../tests/PipelineMemoryTests.hs),
[PipelineStateTests.hs](../tests/PipelineStateTests.hs),
[WordSemanticsTests.hs](../tests/WordSemanticsTests.hs),
[RegisterDomainTests.hs](../tests/RegisterDomainTests.hs),
[ControlFlowTests.hs](../tests/ControlFlowTests.hs),
[GuardProjectionTests.hs](../tests/GuardProjectionTests.hs),
[LibraryCallTests.hs](../tests/LibraryCallTests.hs),
[TimingTests.hs](../tests/TimingTests.hs),
[LPCheckerTests.hs](../tests/LPCheckerTests.hs),
[LPMappingTests.hs](../tests/LPMappingTests.hs),
[TimingLPTests.hs](../tests/TimingLPTests.hs),
[TimingCompositionTests.hs](../tests/TimingCompositionTests.hs),
[TransferTimingTests.hs](../tests/TransferTimingTests.hs),
[CertificateTests.hs](../tests/CertificateTests.hs) and
[CLIIntegrationTests.hs](../tests/CLIIntegrationTests.hs). Finite enumeration
supports the listed cases; it does not quantify over all machine words, programs
or executions. The archived regression log in the recovery results establishes
which source snapshot was executed.

The v14–v16 local-checker correspondence is as follows. These are implementation and
conditional derivation claims; validation results must identify their own
executed source version.

| Local-checker obligation | Implementation | Argument and remaining scope |
| --- | --- | --- |
| Concrete entry coverage (v16) | [Loader.hs](../src/Arm/Loader.hs): `entryRegisters`, `loadProgram`, `constantBytes`, `loadConstant` | The [entry contract](INITIALIZATION_CONTRACT.md) specifies `InitialProgram(P)` independently and derives coverage by ordered register assignments and singleton memory writes. Entry bindings, layouts and byte representations are checked. Source-directive/Program correspondence and general hardware startup states remain separate. |
| Local instruction and frame correspondence (v16) | [ARM5StagePipeline.hs](../src/Analyzer/ARM5StagePipeline.hs): `executeInstr_`, `writtenRegisters`, `commitBufferedWrites`, `memoryInstr_` | The [instruction contract](INSTRUCTION_TRANSFORMER_CONTRACT.md) connects scalar containment, dispatch, backward guards and memory effects. Retirement commits only writes and forgets stale buffered provenance. Source-only operands cannot restore old metadata. Selected branches require the established guard/occurrence protocol; SWI has no supplied handler contract and yields Unknown. Complete scheduling, source/CFG and physical ISA correspondence remain open. |
| Collecting reachability and product inclusion | [InvariantDomain.hs](../src/Analyzer/InvariantDomain.hs), [InvariantState.hs](../src/Analyzer/InvariantState.hs), [OnePass.hs](../src/Analyzer/OnePass.hs): `produceLocalCertificate`, `checkLocalCertificate` | The underlying powerset is complete; finite representations use empty set and union. Producer closure is separate from read-only local initial/successor coverage. Canonical states retain full resources, contexts and pipeline configurations. The consumer accepts sound nonleast annotations. Legacy componentwise `Control.join` is not the invariant union operation; complete legacy product-lattice laws remain open. |
| Relative state representation | [InvariantState.hs](../src/Analyzer/InvariantState.hs): `normalizeStateFor`, `materializeStateFor`, `stateIncludedFor`; [TimingModel.hs](../src/Analyzer/TimingModel.hs): `clockPeriod` | Model v21 admits every common integer clock shift for LR and preserves the two-cycle phase only for the optional TDM comparator. The recurrence and outward rounding commute with those shifts. Order-rank renaming preserves issue identity/order and immutable addresses; at most three target entries bound renaming work. Statistical `busyPeriods` are projected away. Exact numeric conversions and bounded local evaluation report unsupported representatives as Unknown. `OnePass` passes the independently selected model explicitly throughout checking. |
| Admitted value and resource carrier (v15) | [Register.hs](../src/Arm/Register.hs): `canonicalRegisters`, `canonicalControl`, `canonicalStubs`; [InvariantState.hs](../src/Analyzer/InvariantState.hs): `normalizeState` | Every annotation, including an unreferenced terminal, validates register positions, projections, intervals, load provenance and memory/cache shape across all saved resources. The [domain contract](INVARIANT_DOMAIN_CONTRACT.md) derives sufficient same-tag and product inclusion, distinguishes positional Bottom meanings, and composes coverage with fixed-point induction. This closes a malformed-evidence admission gap without asserting a previously unsafe WCET or complete transformer correspondence. |
| Traversal counts independent of invariant stabilization | [CountCertificate.hs](../src/Analyzer/CountCertificate.hs): `produceCountCertificate`, `checkCountCertificate` | The affine assertion `c_i <= B_i(v)` is initialized at zero, preserved by every checked increment, and bounded at every node by `U_i`. All-prefix induction supplies capacities. The producer supports DAGs, potentially obtained through loop state partitions; cycles yield Unknown. Count bounds alone do not exclude epsilon divergence; the admitted compiled control grammar supplies progress. |
| Bounded local closure obligations | [OnePass.hs](../src/Analyzer/OnePass.hs): local successor checking; [Interpreter.hs](../src/Analyzer/Interpreter.hs): `transfFrontierBounded` | The source graph determines every required successor and actual counter identity. At most two obligations occur per annotation. Each instruction has a 256-microstep evaluation limit; exhaustion is Unknown and cannot justify infeasibility. The consumer never invokes discovery or count production. Cost remains proportional to explicit annotation/obligation size plus semantic evaluation and arithmetic costs. |
| Direct network LP checking | [FlowCertificate.hs](../src/Analyzer/FlowCertificate.hs): `makeFlowLayout`, `checkFlowCertificate` | A supplied dense layout is checked against actual dynamic edge identities and a bijection of solver columns. Exact primal balances/capacities and signed dual equalities certify the objective directly, without reconstructing or optimizing a generic LP in the consumer. Arithmetic work is linear in the explicit network and witness entries; rational bit costs are additional. Checked upstream costs, capacities, trace feasibility and machine semantics remain premises. |
| Certification scope | [LocalCertificate.hs](../src/Analyzer/LocalCertificate.hs), [Serializer.hs](../src/Analyzer/Serializer.hs), [OnePass.hs](../src/Analyzer/OnePass.hs) | The new payload carries full contextual annotations, successor references, affine counts and local charges. Shared machine transformers remain in the trusted semantic boundary. Full local evidence does not reproduce the manuscript's compressed certificate or its measured checking-time claim. |

## LR correspondence and revised scope

The [2026-10-29 reassessment](LR_ABSTRACTION_REASSESSMENT.md) confirms the
published architecture: each core is analyzed locally under an LR service
contract. Its guarantee abstracts permitted competing traffic; no other-core
instruction interleavings or specialized TDM controller are required. The
optional TDM comparator's separate timing obligations do not block this route.

The displayed recurrence is

\[
\widehat f_k=\max(a_k+\Theta,\widehat f_{k-1})+s_k/\rho.
\]

In the historical `sharedAccess`, `tf` already contained the final addition.
The busy branch then stored `finish = d + tf`, where `d = 1/rate`.
With `ta = 0`, prior `f = 10`,
`latency = 1`, `rate = 0.5`, and unit request size, the displayed formula yields
12 while the code stores 14. This is an exact formula-correspondence discrepancy.
That field is larger, so this calculation alone is not an unsafe-WCET witness;
the relationship between stored finish, pipeline progress and `taskcycles` still
needs checking. The publication's blocking experimental configuration starts a
new busy period for every request (A p.531; T pp.178–179), which can make this
branch irrelevant to those measurements. The current repair explicitly requires
`f <= ta` and rejects overlapping requests. It implements the blocking delay
`latency + 1/rate`, not a general asynchronous LR recurrence. The
[whole-analyzer argument](ANALYZER_SOUNDNESS.md#blocking-bus-delay-argument-and-executable-gates)
states that restriction and its scheduler premise.

**Scoped calculational clarification:** the LR calculation uses arrival, prior
finish envelope, request size and parameters. Its already supplied bound is
the input to the representation function `beta:B->A`; representation does
not need those inputs again. The standard construction in thesis §3.4,
`alpha(X)=join beta[X]`, `gamma(a)={b | beta(b)<=a}`, gives the exact
adjunction. Singleton embedding with union is a legitimate powerset instance.
The [reassessment](LR_ABSTRACTION_REASSESSMENT.md) corrects the earlier
conflation of service calculation and representation.

The [milestone agreed on 2026-10-30](LR_ABSTRACTION_REASSESSMENT.md#agreed-milestone-soundness)
requires soundness: `alpha . F . gamma <= F#`, with each approximation justified
under the declared concretization. Equality gives the best local transformer
but is not an acceptance requirement. The manuscript's equality of maximum
LR-abstract timing between architectural and local flow analysis is a separate,
stronger claim; it has not been completed or refuted by the current review.
Model v21 implements this milestone for blocking unit requests. The
[LR composition argument](LR_COMPOSITION_ARGUMENT.md) extends the scheduler
calculation by a joint induction over actual clocks and absolute LR envelopes.
It needs no fixed actual-response bound and accounts for extra abstract misses.
`LRService` uses exact rational parameters, `Serializer` binds them to evidence,
and the local invariant quotient permits arbitrary common integer LR shifts.
General overlapping local requests and exact architectural/local abstract-flow
equality remain outside this soundness result.

## Prioritized proof obligations

1. Specify signed-word concretization, initialization and the order used by
   active projections/comparisons. Prove arithmetic/refinement coverage and join/order laws
   together; include register and memory products. The memory contract separates
   current values, initialization and alternative-state union; its local
   containment argument is not a complete generic lattice proof. Preserve the
   finite oracle tests as regression checks on those definitions.
2. Establish the reference frontier and v14 local-closure premises for the reused machine
   transformers and CFG construction, preserving the concrete count oracle and
   direct-loop control case. The count contract replaces stability-based
   completion with complete active-path exploration. Counting fixed-point
   iterations alone is not the required argument; finite fixture agreement
   does not by itself establish a sound replacement for arbitrary programs.
   For v14, discharge normalized-state coverage and the affine-counter
   preservation/progress premises independently of producer stabilization.
3. Complete correspondence with the thesis's pipeline transformers, including
   the common resource boundary and clock-charge argument, and establish the
   graph-reduction/count mapping. Future merging may use a justified abstract
   join or another derived approximation preserving state and timing coverage;
   cost ordering alone is insufficient. Reconcile reduced/unreduced differences
   against that argument, rather than selecting whichever estimate is smaller.
4. **LR soundness milestone, implemented in v21:** the scoped
   [argument](LR_COMPOSITION_ARGUMENT.md) composes the parameterized absolute
   finish guarantee through the blocking pipeline and binds the contract to
   certificate identity. LR has no TDM slot/phase dependency. General
   asynchronous requests remain an extension requiring finish-envelope and
   waiting semantics; the supplied service guarantee remains an explicit
   premise. Initial TDM phase belongs only to the optional comparator.
5. Complete correspondence of the v14 local checker with its explicit initial,
   successor, counter, progress and flow obligations. Keep replay as a reference.
   Extending the count domain beyond DAG state partitions and compressing local
   evidence require their own preservation arguments. Improving transport
   sharing must retain complete evidence and does not discharge the semantic
   obligations.

The current assembled chain runs from the admitted concrete entry and machine
subset through invariant coverage, independent flow/count bounds, local timing
and exact LP checking. The v21 LR induction supplies its service-composition
link under the input guarantee. This conditional derivation does not imply
support for arbitrary programs, a completed TDM argument, or machine-checked
verification of the Haskell implementation. Historical priorities above refer
to their identified revisions; [ANALYZER_SOUNDNESS.md](ANALYZER_SOUNDNESS.md)
records the current admitted scope.

## Source boundary, model v17

[Source correspondence](SOURCE_CORRESPONDENCE_CONTRACT.md) connects the declared
symbolic source to the v16 entry contract: `Parser` preserves statements,
`SourceLayout` calculates checked offsets and byte constraints, and `Loader`
installs their interval hull. `RelationalAbs.validateProgramRelations` checks
source occurrence successors independently; `MOP.validateCFGRelations` checks
structured continuations and caller contexts. Both certificate routes use these
checks. Unsupported interleaved text data/code is explicit Unknown. This is an
extension of the implementation correspondence argument, with no change to
calculational abstract interpretation, fixed-point induction or LP duality.
Physical-hardware applicability is outside the current project objectives.

## Pipeline correspondence, model v18

The [pipeline transformer contract](PIPELINE_TRANSFORMER_CONTRACT.md) makes the
timing premise precise: the article's timing-compositional architecture still
requires collecting every incoming hybrid state (A pp.519–520; T pp.138–139).
The numerical LP coefficients are derived local bounds, not fixed opcode
latencies. The contract gives the operand-reservation argument, must-cache
resource containment, TDM completion monotonicity and phase equivariance,
collecting lifting, resource-boundary composition and the charge/count/dual
chain, with unresolved premises distinguished from those component results.

The audit found premature control-target fetch. Before writeback, `flush`
installed a CFG-supplied target and the following step could cache that target
before discarding its task. This contradicts the next-PC availability boundary
in T pp.131,135 and A p.520. Model v18 defers new fetches while the selected
control occurrence is in flight and redirects only from its completed PC.
Already issued cache effects are retained. Branches, calls and explicit PC
writes share the rule; the enclosing transfer still checks the computed PC
against the CFG. This witness establishes a correspondence defect, not an
accepted WCET underestimate.

`PipelineStateTests` preserves the stage witness and the computed-PC/continuation
boundary. `PipelineCorrespondenceTests` uses an independent concrete word and
memory evaluator at every retirement across dependency chains, memory aliases,
register aliases, signed boundaries and warm/cold caches. `TimingTests` checks
monotone completion and phase-preserving translation. The model marker is
`v18:control-fetch1`; v17 certificates require regeneration. These tests check
implementation correspondence and do not replace the quantified arguments.


## Coordinated must-cache correspondence, model v20

The thesis specifies must-only LRU instruction-cache analysis (pp.122–124),
coordinated with value/pipeline updates. Its fetch rule (p.133) chooses the
calculated hit or conservative miss/service branch for each complete input.
The collecting lift retains incoming hybrid-state alternatives at control-flow
joins (p.138). The article connects this arrangement to LR service abstraction.

`Arm.Memory.readMemInstrWord` supplies the must classification and cache update;
`fetchInstrAlternatives` now returns its single abstract successor. The plural
stage/completion APIs preserve all incoming alternatives without constructing
extra hit/miss combinations. The v19 may-residency field is removed. The model
identifier is `v20:must-cache2:coordinated-fetch1`; prior certificates require
regeneration before their payload can be decoded.

The v19 matching-concrete-clock interpretation was an additional requirement,
not established as necessary by the thesis. Its TDM witness neither refuted the
LR argument nor proved an unsafe certificate. The [pipeline contract](PIPELINE_TRANSFORMER_CONTRACT.md)
now states the intended timing-abstraction/composition obligation without
claiming that must information establishes definite concrete misses. Module
separation and separate evidence checks do not imply that independent analysis
passes preserve the same cache/pipeline correlations.

Exact duplicate continuation elimination in the reference explorer uses full
serialized state, context, absolute clocks, prefix counts and pending CFG
syntax. It is collecting-union idempotence, not selection by elapsed cost.
Differing count vectors prevent loop stabilization from becoming termination.

## Retirement/import resource audit, model v20 unchanged

The [boundary calculation](PIPELINE_TRANSFORMER_CONTRACT.md#retirement-and-import-resource-containment-model-v20)
maps T pp.77,128,133–136,139 to `cacheToContext`, `fileToContext`, `isDone`,
`Semantics.update` and `importResources`. If `C` is the current cache and `S`
the retiring task's fetch snapshot, the exported cache is `C join S`.
Intersection of guaranteed residents and maximum age bounds gives
`gamma(C) subset gamma(C join S)`; the snapshot need not describe the current
instant. A source witness loses two guaranteed hits, demonstrating precision
loss rather than a false must fact.

`Memory.join` selects the right main image. Loading establishes equal images;
admitted effects and normalization preserve them, and `stateIncluded` checks
every image exactly. Initial and edge coverage therefore preserve this
premise along the represented reachable computation. Arbitrary image-changing
coverage is not admitted, without requiring complete cache equality between
the exported core and its stored endpoint.

`TransferTimingTests` checks the actual retirement/import witness and
normalization transport; `InvariantStateTests` checks image preservation by
coverage. The resource argument is discharged without changing the machine
or certificate identity. Conservative timing after resource weakening remains
part of the coordinated timing-transformer correspondence obligation.

## Fixed-service timing composition, model v20 unchanged

The [fetch-timing argument](FETCH_TIMING_ARGUMENT.md) derives the logical
issue/decode/WB recurrence from `priority`, `stalled`, `regular`,
`cacheToContext` and `timeToContext`. Every ordinary retirement has issued
exactly two younger instructions when their opcodes exist; control selection
then gives a fixed truncated prefix and resets the remaining slots. Thus
cache accesses and retirement joins have the same order for arbitrary fetch
hit/miss choices. Cache containment supplies conservative choices, after
which maxima and nonnegative addition prove completion-time domination for
the phase-independent blocking service.

Clock translation, occurrence renaming and exact scheduling coverage transport
one coherent calculated history through local invariant annotations. Its
total elapsed time is bounded by the existing retirement charges, checked
counts and LP dual witness. Per-edge concrete elapsed-time domination is not
required and would be too strong; a four-MOV witness preserves its failure.

`TimingRecurrenceTests` uses independently declared dependency sets and a
separate recurrence evaluator against actual issue/decode/WB events, comparing
the complete result with the ordinary interpreter. This supports the written
induction; it is not its foundation. The proof applies to the stated
three-slot, unit-stage, in-order model and configured phase-independent
service, allowing reference responses to finish earlier than their per-event
bound. At v20 the configured blocking LR calculation used such a fixed delay,
while composition of general LR finish guarantees still required an envelope
induction. Model v21 now provides that induction in
[LR_COMPOSITION_ARGUMENT.md](LR_COMPOSITION_ARGUMENT.md), parameterizes the
contract and removes LR's TDM coupling. Its certificate identity changes and
v20 evidence requires regeneration. Optional TDM composition and general
overlapping-request construction remain outside this proof; a TDM controller
is not required for the LR certificate route.
