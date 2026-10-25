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
| **1. Input and instruction semantics.** T §6.6.2, p.97; A §4, pp.516–518. The analyzed transition system must describe the supplied program. | [Analysis.hs](../src/Analyzer/Analysis.hs): `analysis`; [Encoder.hs](../src/Arm/Encoder.hs): `encode`; [Decoder.hs](../src/Arm/Decoder.hs): `decode`; [ARM5StagePipeline.hs](../src/Analyzer/ARM5StagePipeline.hs): `FiveStagePipeline` instance. | **Checked:** `testEncoding` exercises supported internal encodings and rejects specified lossy/unsupported forms. The format is an internal `Word64` representation, not ARM binary encoding. **Open:** correctness of parsing, loading, memory, flags and every supported instruction against a concrete machine semantics. Round trips alone do not establish execution semantics. |
| **2. Interval representation and arithmetic.** T §6.6.3, pp.97–101; §6.6.4.1, pp.102–104, especially (6.18). | [ValueAbstraction.hs](../src/Analyzer/ValueAbstraction.hs): `toInt32`, `machineRange`, `Num Interval`, `PartialOrd Interval`, `Lattice Interval`. | **Derivation:** each operation must contain all modular 32-bit results under the declared concretization. **Checked:** `testArithmetic` enumerates small intervals and selected boundary ranges; subtraction and wrap handling were repaired. **Mismatch/open:** `cmp` still uses strict containment and assigns `GT` to other unequal cases, including incomparable intervals; raw `meet` can produce reversed endpoints and raw interval bottom is undefined. Arithmetic repairs do not prove the surrounding lattice or stabilization rules. Printed signed/unsigned representation inconsistencies are recorded separately in the manuscript review. |
| **3. Guard projection and backward refinement.** T §6.6.4.2–3, pp.105–113. | [ARM5StagePipeline.hs](../src/Analyzer/ARM5StagePipeline.hs): `pairs`, `unsignedSegments`, `unsignedPairs`, `backwardAnalysis2`, `compareRegs2`, legacy-named `widening`. | **Checked:** `testSignedGuards`, `testUnsignedGuards` and `testBackwardMembership` compare projections with concrete enumeration, including aliases, strict boundaries and signed intervals crossing zero. Constant membership now checks endpoints; the active refinement keeps projected bounds instead of wrapping artificial bound adjustments. **Open:** full condition-code/branch semantics and the role of these projections in loop termination and counting. The function named `widening` is not evidence of a widening termination theorem. |
| **4. Must-cache abstraction.** T §6.7.3–4, pp.123–125; A §4, p.517. | [LRU.hs](../src/Analyzer/LRU.hs): `mergeMustLRU`, `mergeLRU`, `mergeBoxLRU`, `access`; memory update paths in [Memory.hs](../src/Arm/Memory.hs). | **Checked:** `testCaches` checks common residency, maximum ages, retained empty age slots and join laws over small concrete/abstract cache families. Recovery repairs the join. **Open:** transfer/update correctness for complete access sequences and its interaction with pipeline abstraction. Assumptions include the implemented LRU instruction cache; a must miss is not proof that every concrete execution misses. |
| **5. Hybrid pipeline state preservation.** T §6.8, especially pp.137–139; A §4.1, p.519. Both require preserving relevant alternative states at joins. | [Pipeline.hs](../src/Arm/Pipeline.hs): `Eq PState`, `Eq Coord`, `PartialOrd Pipeline`, `Lattice Pipeline`; [PipelineModel.hs](../src/Analyzer/PipelineModel.hs): `merge`. | **Mismatch/open:** state equality reduces to maximum coordinate cost; list prefix/infix checks stand in for inclusion; `merge` selects `maximum` after filtering/deduplication. These operations are not the complete-state set semantics described in the manuscripts without an additional equivalence/dominance proof. Certificate tests expose information hidden by legacy equality; they do not prove pipeline pruning safe. The manuscripts explicitly discuss timing anomalies, so this is a correspondence obligation rather than an allegation that the theory ignores them. |
| **6. Fixed-point stabilization and execution counts.** T §§3.7, 6.4, 6.6.5, pp.38, 81–87, 113–119; A §4, p.517. | Active repair: [Frontier.hs](../src/Analyzer/Frontier.hs): `explore`, `walk`, `advance`, `record`; [Interpreter.hs](../src/Analyzer/Interpreter.hs): `transfFrontier`; [Analysis.hs](../src/Analyzer/Analysis.hs): `analysisWithLimit`. Historical path: [Chaotic.hs](../src/Analyzer/Chaotic.hs) and [ProgramFlow.hs](../src/Analyzer/ProgramFlow.hs). | **Derivation:** post-fixed-point closure establishes reachability coverage, not a traversal bound. The [count contract](LOOP_COUNT_CONTRACT.md) gives a conditional prefix-simulation argument for the new traversal: separate active paths from invariant history, count feasible transfers, retain all continuations and maximize completed-path counts only after complete exploration. Budget exhaustion or unsupported/unfinished continuations return unknown before LP construction. **Historical mismatch/checked:** the immutable [loop-bound audit](LOOP_BOUND_AUDIT.md) records body/exit counts `1/0` for `indirect5` and `memory5`, versus concrete `5/1`; the old CLI rejected both as LP-infeasible, so no accepted unsafe-WCET witness was shown. **Open:** general soundness of the reused machine transformers and CFG mapping; fixture agreement does not discharge those premises. |
| **7. Dependency-graph reduction.** T §7.1, pp.142–145; A §5.1, pp.520–521. | [IR.hs](../src/Analyzer/IR.hs): `transform`; [Analysis.hs](../src/Analyzer/Analysis.hs): `accAnalysis`, `transformACC`. | **Derivation:** sequential composition is valid when its flow/timing obligations are preserved. **Open:** implementation checks source-edge count summaries and excludes selected branch/call forms; this must imply the manuscript's entry/exit preservation condition. Reduced mode reruns analysis. Recorded reduced/unreduced estimates differ, which alone proves neither unsoundness nor improvement. `transformACC` removes recursive subgraphs in the legacy consumer; public replay does not use that consumer path. |
| **8. LR abstraction and arbitration.** T §§8.1, 8.4–5, pp.167–168, 175–177; A §§6.1–2, pp.527–529, (19)–(27). | [PipelineModel.hs](../src/Analyzer/PipelineModel.hs): `WCET`, `sharedAccess`, `tdma`, `slots`, `rate`, `latency`; [Analysis.hs](../src/Analyzer/Analysis.hs): `defaultCFG` sets `noConc = True`. | **Derivation:** the cited LR service guarantee provides per-request bounds. Independent control-flow analysis is intentional; explicit interleaving enumeration is not required under the model. Assumptions include independent application data, bounded accesses, a valid configured service guarantee, and the stated pipeline restrictions. **Mismatch/open:** the busy-case finish update differs from the displayed recurrence; see below. The manuscripts' Galois-connection types/order and state context need clarification. |
| **9. Flow/timing abstraction into LP and integrality.** T §7.2.2–3, pp.147–151; A §5.2, pp.521–523. | [ILP.hs](../src/Analyzer/ILP.hs): `equations`, `convert`, `maxCountAt`, `maxAlgebra`, `plusAlgebra`, `lp`, `processCallingContexts`. | **Derivation:** the intended split-node network-incidence structure with independent integer capacity/start rows supports integral vertices/basic optima, not integrality of every optimum or feasible point. The adapter does not verify that structure. **Open:** every permitted concrete trace must satisfy the generated constraints and its time must be bounded by the extracted objective, including reduced blocks and calls. The implementation uses free continuous columns; fractional witnesses are not intrinsically invalid. Arbitrary coupled loop constraints need a new integrality argument. |
| **10. LP certificate checking and solver boundary.** T §7.2.4, pp.151–152; A §5.2. | [ILP.hs](../src/Analyzer/ILP.hs): `checkerProblem`, `verify`, `calculation`; [LPChecker.hs](../src/Analyzer/LPChecker.hs): `checkCertificate`, `certifySolverResult`; [GLPK/Solver.hs](../src/Data/LinearProgram/GLPK/Solver.hs): `glpSolveVars`. | **Derivation/checked:** exact rational feasibility, proper dual signs, `A^T y = c` for free columns, and equal primal/dual/claimed objectives certify the generated continuous LP. `LPCheckerTests` exercises valid/invalid witnesses and native statuses. Supplier reconstruction must pass the same exact checker; consumer acceptance never rounds. Successful solver termination alone is insufficient: optimal status is required. This proves LP optimality, conditional on row/column extraction and upstream model soundness. |
| **11. Published invariant checker versus recovery replay.** T §7.2.5, p.154; A §5, pp.520–525. | [ACC.hs](../src/Analyzer/ACC.hs): `receiver`, `senderTo`; [Chaotic.hs](../src/Analyzer/Chaotic.hs): `chaotic Consumer`, `cpuCoveredBy`. | **Mismatch by design/checked:** public `receiver` calls `analysis source Nothing mode`, compares complete invariant/count evidence, then checks the witness using regenerated costs and bounds without optimization. It does not implement the published one-pass proof-checking algorithm or establish its performance claim. Legacy local checking now rejects uncovered successors instead of repairing the supplied evidence; its complete traversal/closure proof remains **open**. Producer and replay share the analyzer. |
| **12. Transport and source/model binding.** T §7.1 and A §5 describe certificate reduction; complete transport is an additional executable obligation. | [Serializer.hs](../src/Analyzer/Serializer.hs): `CertificateFile`, `readCertificateFile`, `writeCertificateFile`, `sameEvidence`, binary instances; [Main.hs](../app/Main.hs): `validateFile`. | **Checked:** complete-state round trips and corruption rejection in `CertificateTests` and `CLIIntegrationTests`; source, graph mode and arbiter are checked against independent CLI inputs. Binary comparison bypasses coarse semantic equality. The version/model identifier is explicit metadata, not a signature or executable hash. Full evidence replaces lossy historical transport; repeated shared objects cause documented decoding resource failures. |

The component test names above are in [SemanticsTests.hs](../tests/SemanticsTests.hs),
[LPCheckerTests.hs](../tests/LPCheckerTests.hs),
[CertificateTests.hs](../tests/CertificateTests.hs) and
[CLIIntegrationTests.hs](../tests/CLIIntegrationTests.hs). Finite enumeration
supports the listed cases; it does not quantify over all machine words, programs
or executions. The archived regression log in the recovery results establishes
which source snapshot was executed.

## LR correspondence and proposed clarification

The displayed recurrence is

\[
\widehat f_k=\max(a_k+\Theta,\widehat f_{k-1})+s_k/\rho.
\]

In `sharedAccess`, `tf` already contains the final addition. The busy branch then
stores `finish = d + tf`, where `d = 1/rate`. With `ta = 0`, prior `f = 10`,
`latency = 1`, `rate = 0.5`, and unit request size, the displayed formula yields
12 while the code stores 14. This is an exact formula-correspondence discrepancy.
That field is larger, so this calculation alone is not an unsafe-WCET witness;
the relationship between stored finish, pipeline progress and `taskcycles` still
needs checking. The publication's blocking experimental configuration starts a
new busy period for every request (A p.531; T pp.178–179), which can make this
branch irrelevant to those measurements. No production change is made here.

**Proposed formulation, not an implemented or completed proof:** use a concrete
state containing request identity, arrival time, prior service history and the
relevant pipeline/cache state. For each scalar timing projection, use an
upper-bound domain with numerical order, bottom and infinity, with
`alpha(X) = sup X` and `gamma(u) = {t | t <= u}`. Treat the LR recurrence as an
abstract transformer on arrival/previous-finish bounds and explicit server
parameters (`rho > 0`, `Theta >= 0`, nonnegative request sizes). It is monotone
in those two bounds. Then prove that the concrete
resource satisfies the service premise and that the pipeline-state transformer
preserves the chosen simulation relation.

This separates a numerical upper bound from singleton-set inclusion and gives
the recurrence the history it needs. The manuscripts' alternative construction
`alpha(X) = union {beta(x) | x in X}` with
`gamma(A) = {x | beta(x) subset A}` is a legitimate Galois connection after
repairing its types, but its closure laws alone do not establish that `beta`
numerically upper-bounds execution time. The LR service theorem and the
pipeline correspondence supply that additional meaning.

## Prioritized proof obligations

1. Specify signed-word concretization, explicit bottom and the order used by
   stabilization. Prove arithmetic/refinement coverage and join/order laws
   together; include register and memory products. Preserve the finite oracle
   tests as regression checks on those definitions.
2. Repair the demonstrated indirect-loop stopping/counting failure, preserving
   the concrete count oracle and direct-loop control case. Establish the relation
   between loop unfolding, projected guard stabilization and concrete edge
   traversals. Counting fixed-point iterations alone is not the required
   argument, and removing one stopping test does not by itself establish a sound
   replacement or analysis termination.
3. Give a complete-state simulation or dominance criterion for pipeline
   equality/pruning, and a trace-preserving argument for graph reduction and
   timing-cost extraction. Reconcile the observed reduced/unreduced differences
   against that argument, rather than selecting whichever estimate is smaller.
4. Specify LR state/context and numeric ordering, resolve the busy-case formula
   discrepancy, and connect resource bounds to the existing all-alternatives
   pipeline argument. Retain the explicit service/architecture assumptions.
5. Recover one-pass validation only after its initialization, per-edge closure,
   loop-head and reduction obligations are explicit. Keep replay as a reference
   during that work. Improving transport sharing is useful independently; it
   must preserve complete evidence and does not discharge semantic obligations.

The completed endpoint is a chain from the declared concrete machine and initial
states to invariant coverage, flow/time bounds and the checked optimization
upper bound. The current recovery establishes specific links and exposes others;
it does not yet establish that chain for arbitrary supported programs.
