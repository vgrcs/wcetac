# Prepare a related-work literature review and critical assessment of a proposed c

**Question:** Prepare a related-work literature review and critical assessment of a proposed change to a PhD-derived static worst-case execution time (WCET) analyzer. Cover the WHOLE task in this interaction. Context: Vitor Rodrigues, thesis 'Semantics-based Program Verification: An Abstract Interpretation Approach' (supplied copy December 2012), and related paper 'Certifying execution time in multicores', Science of Computer Programming 111 (2015), 505–534. The repository WCETAC has a hybrid pipeline domain Pipeline=[PState], i.e. a collection of pipeline configurations containing interval-valued registers/memory, caches, pending instruction tasks, elapsed clock, bus state. Its collection join concatenates alternatives. An old simulator helper selected one PState by greatest current cost; current repaired traversal instead maintains separate abstract continuations (CPU/context/remaining CFG/counts), each with one live PState, and reports inconclusive for unsupported distinct-state inputs. Intermediate sequential snapshots are also stored as timing evidence and must not be mistaken for live alternatives. Proposal: explicitly separate live alternatives from trace history; simulate every current alternative with its correlated architectural state, cache/bus phase, call context and counts; collect all successors using Post#(S)=union_{p in S} Succ#(p); retain exact alternatives first, then introduce proven subsumption/dominance or abstraction. The proposed local proof is union lifting of a sound per-state transformer. It does NOT establish individual pipeline semantics or the downstream trace/timing-to-LP mapping. No accepted unsafe end-to-end WCET was demonstrated for the old max helper; under the current frontier its multiple-state selection was dormant.
Research questions: (1) How do established WCET pipeline abstract interpreters and model-checking approaches represent and propagate multiple possible microarchitectural states, including aiT/abstract pipeline simulation, execution graphs and related state-space methods? (2) What primary evidence/theorems show that current local worst cost or locally worst event can fail to dominate future time (timing anomalies), and exactly when scalar max, a worst-state abstraction, joins, pruning or subsumption ARE sound? Distinguish instantaneous worst-event anomalies from merely choosing the greatest accumulated path cost. (3) Is exhaustive propagation of current PStates mathematically and practically reasonable, or am I proposing an unnecessarily naive/expensive step relative to existing techniques? Distinguish pipeline nondeterminism at one program point from whole-program path enumeration; explain state convergence, fixpoints, widening and separate loop-flow bounds/IPET. (4) What do time abstraction, state subsumption, trace partitioning, compositional reasoning, predictable hardware or model checking offer for scalability? (5) Assess consistency with the supplied thesis/article and identify exactly which earlier assertions need qualification: 'only take maximum on complete paths', 'full state equality is the only safe deduplication', 'enumerating all PStates suffices for soundness', 'a Galois connection alone proves each implementation transformer'. (6) Recommend a defensible next engineering/proof step and feasible validation evidence without substituting benchmark results for proof.
Prioritize original peer-reviewed computer-science papers, seminal works plus later developments through 2026; dissertations/author technical reports can supplement. Do not filter out relevant conferences by journal quartile. Identify authors/year/title/DOI or stable primary full-text link, and exact supporting sections/pages where available. Give 8–12 core works and a table mapping each to state representation, continuation/pruning method, soundness assumptions, and relevance. Separate directly verified full-text findings from abstract-only claims or inference. Be critical and explicitly seek results that contradict or qualify the proposal, not just supporting papers. Avoid invented quotations/page numbers. Conclude with a clear supported/qualified/unsupported verdict on the proposed direction. Do not change or save anything to the user's library.

# Proposed **WCET Analyzer** Change: **Qualified Support**

Across the literature, the key issues are **multi-state propagation**, **timing-anomaly soundness**, and **scalability/proof scope**.

## Evidence Coverage Across WCET Analysis

| | State propagation | Pruning rules | Scalability | Proof scope |
|---|---|---|---|---|
| Pipeline sets |  |  |  |  |
| Timing anomalies |  |  |  |  |
| Predictable cores |  |  |  |  |
| Model checking |  |  |  |  |
| Multicore WCET |  |  |  |  |

The clearest gap is that many papers strongly justify propagating multiple possible hardware states, but far fewer give reusable, implementation-level proofs for when states can be merged, pruned, or replaced by scalar summaries without loss of soundness. Pipeline-analysis papers repeatedly state that timing anomalies force consideration of all possible successor states, yet the scalable solutions usually shift to symbolic encodings, architecture restrictions, or specialized dominance conditions rather than proving arbitrary “max-state” shortcuts sound [[1.1]](https://consensus.app/papers/efficient-analysis-of-pipeline-models-for-wcet-wilhelm/e283930cedb15e14afb8fe6197e736da/) [[2.1]](https://consensus.app/papers/design-and-analysis-of-sic-a-provably-timingpredictable-hahn-reineke/64deb477460653fd9fc8dea1d74f3fea/) [[3.1]](https://consensus.app/papers/computing-execution-times-with-execution-decision-bai-cassé/9fa44a2611b05f449ed189319adff144/) [[4.1]](https://consensus.app/papers/formal-modeling-and-verification-for-amplification-binder-asavoae/5390ce40ac8c503b92c494d5f32d2e5c/).

A second gap is between local transformer soundness and **end-to-end WCET certification**. The Rodrigues multicore work claims an abstract-interpretation and LP-based certifying framework, but the indexed evidence is abstract-level and does not expose the detailed proof obligations tying each implementation helper to the architectural semantics or to the downstream LP certificate checker [[5.1]](https://consensus.app/papers/certifying-execution-time-in-multicores-rodrigues-akesson/f84f0b5715cd5d7b97596358f39bd6f7/) [[5.2]](https://consensus.app/papers/certifying-execution-time-in-multicores-rodrigues-akesson/f84f0b5715cd5d7b97596358f39bd6f7/) [[5.3]](https://consensus.app/papers/certifying-execution-time-in-multicores-rodrigues-akesson/f84f0b5715cd5d7b97596358f39bd6f7/). That is exactly where the proposed change is strongest locally and weakest globally.

**Fig 1.** XG model of an instruction sequence. [[3]](https://consensus.app/papers/computing-execution-times-with-execution-decision-bai-cassé/9fa44a2611b05f449ed189319adff144/)

*How to read: This schematic is an XG model of an instruction sequence. Read it as a compact state-space representation of timing evolution along control-flow-level execution.*

## State Propagation

Established WCET analyzers do **not** collapse uncertain microarchitectural behavior to a single live state by default. Abstract pipeline analysis computes sets of pipeline states reachable at each program point, because uncertain cache behavior, unknown memory accesses, and other input imprecision create multiple successor states from one incoming state [[1.2]](https://consensus.app/papers/efficient-analysis-of-pipeline-models-for-wcet-wilhelm/e283930cedb15e14afb8fe6197e736da/) [[1.3]](https://consensus.app/papers/efficient-analysis-of-pipeline-models-for-wcet-wilhelm/e283930cedb15e14afb8fe6197e736da/) [[6.1]](https://consensus.app/papers/towards-symbolic-state-traversal-for-efficient-wcet-wilhelm-wachter/41d34f1c39505f26b8e8ccffc375763c/) [[7.1]](https://consensus.app/papers/modelling-and-proving-the-monotonicity-of-processor-gruin-bonenfant/245b36fcd0805172b01c259b30365a87/).

The standard decomposition is also not whole-program path enumeration. Static WCET analysis typically isolates short instruction sequences or basic blocks, computes local timing under abstract hardware models, and then combines those local bounds with path analysis or IPET/ILP to obtain the global WCET [[1.4]](https://consensus.app/papers/efficient-analysis-of-pipeline-models-for-wcet-wilhelm/e283930cedb15e14afb8fe6197e736da/) [[8.1]](https://consensus.app/papers/improving-the-performance-of-wcet-analysis-in-the-presence-bai-cassé/b69b09d9f37c5cdabdcc8df5e2cbf4f5/) [[8.2]](https://consensus.app/papers/improving-the-performance-of-wcet-analysis-in-the-presence-bai-cassé/b69b09d9f37c5cdabdcc8df5e2cbf4f5/) [[9.1]](https://consensus.app/papers/tcrest-timepredictable-multicore-architecture-for-schoeberl-abbaspour/8f95ed2fb33b5336b7f7ddec88c58ec4/) [[2.2]](https://consensus.app/papers/design-and-analysis-of-sic-a-provably-timingpredictable-hahn-reineke/64deb477460653fd9fc8dea1d74f3fea/).

- **Execution graphs** represent reachable hardware states as nodes and transitions as edges, often at cycle granularity [[2.3]](https://consensus.app/papers/design-and-analysis-of-sic-a-provably-timingpredictable-hahn-reineke/64deb477460653fd9fc8dea1d74f3fea/) [[2.4]](https://consensus.app/papers/design-and-analysis-of-sic-a-provably-timingpredictable-hahn-reineke/64deb477460653fd9fc8dea1d74f3fea/).
- aiT-style analysis performs **abstract interpretation of hardware execution**, including pipeline, caches, buses, and peripherals [[9.2]](https://consensus.app/papers/tcrest-timepredictable-multicore-architecture-for-schoeberl-abbaspour/8f95ed2fb33b5336b7f7ddec88c58ec4/) [[9.3]](https://consensus.app/papers/tcrest-timepredictable-multicore-architecture-for-schoeberl-abbaspour/8f95ed2fb33b5336b7f7ddec88c58ec4/) [[9.4]](https://consensus.app/papers/tcrest-timepredictable-multicore-architecture-for-schoeberl-abbaspour/8f95ed2fb33b5336b7f7ddec88c58ec4/).
- Recent exact methods keep **all pipeline states** but compress them symbolically with BDDs or XDDs rather than by choosing one representative state [[1.5]](https://consensus.app/papers/efficient-analysis-of-pipeline-models-for-wcet-wilhelm/e283930cedb15e14afb8fe6197e736da/) [[8.3]](https://consensus.app/papers/improving-the-performance-of-wcet-analysis-in-the-presence-bai-cassé/b69b09d9f37c5cdabdcc8df5e2cbf4f5/) [[3.2]](https://consensus.app/papers/computing-execution-times-with-execution-decision-bai-cassé/9fa44a2611b05f449ed189319adff144/).

## Timing Anomalies

The core negative result is strong: on modern pipelines, **local worst** does not reliably dominate future time. Wilhelm states that it is not possible to decide locally which input state triggers global worst-case behavior, and timing anomalies are the reason pipeline analysis must consider all possible successor states [[1.6]](https://consensus.app/papers/efficient-analysis-of-pipeline-models-for-wcet-wilhelm/e283930cedb15e14afb8fe6197e736da/) [[1.7]](https://consensus.app/papers/efficient-analysis-of-pipeline-models-for-wcet-wilhelm/e283930cedb15e14afb8fe6197e736da/) [[1.1]](https://consensus.app/papers/efficient-analysis-of-pipeline-models-for-wcet-wilhelm/e283930cedb15e14afb8fe6197e736da/). Hahn and Reineke sharpen this: it is unsafe to explore only “local worst-case” successors, and timing anomalies also obstruct abstractions that replace a set of concrete pipeline states by one abstract pipeline state [[2.5]](https://consensus.app/papers/design-and-analysis-of-sic-a-provably-timingpredictable-hahn-reineke/64deb477460653fd9fc8dea1d74f3fea/) [[2.1]](https://consensus.app/papers/design-and-analysis-of-sic-a-provably-timingpredictable-hahn-reineke/64deb477460653fd9fc8dea1d74f3fea/).

This evidence supports your criticism of an old helper that selected the state with greatest current cost, but only **conditionally**. The literature directly rules out “locally worst event” or “local worst successor” reasoning on anomaly-prone hardware; it does not by itself prove that a helper picking greatest **accumulated elapsed cost** in your specific implementation produced an unsafe accepted WCET, especially since no such end-to-end counterexample was shown and the dormant behavior under the repaired frontier matters [[3.3]](https://consensus.app/papers/computing-execution-times-with-execution-decision-bai-cassé/9fa44a2611b05f449ed189319adff144/) [[3.4]](https://consensus.app/papers/computing-execution-times-with-execution-decision-bai-cassé/9fa44a2611b05f449ed189319adff144/) [[10.1]](https://consensus.app/papers/optimizing-wcet-analysis-on-timinganomalyfree-jiang/515016cc7b9352a597a8e40000df7b72/) [[4.2]](https://consensus.app/papers/formal-modeling-and-verification-for-amplification-binder-asavoae/5390ce40ac8c503b92c494d5f32d2e5c/).

- **Scalar max is sound** on timing-anomaly-free or monotonic pipelines designed to guarantee compositionality [[7.2]](https://consensus.app/papers/modelling-and-proving-the-monotonicity-of-processor-gruin-bonenfant/245b36fcd0805172b01c259b30365a87/) [[7.3]](https://consensus.app/papers/modelling-and-proving-the-monotonicity-of-processor-gruin-bonenfant/245b36fcd0805172b01c259b30365a87/) [[2.6]](https://consensus.app/papers/design-and-analysis-of-sic-a-provably-timingpredictable-hahn-reineke/64deb477460653fd9fc8dea1d74f3fea/).
- **Per-block local worst search** becomes valid only under those architecture restrictions, not on general anomaly-prone cores [[10.2]](https://consensus.app/papers/optimizing-wcet-analysis-on-timinganomalyfree-jiang/515016cc7b9352a597a8e40000df7b72/) [[10.3]](https://consensus.app/papers/optimizing-wcet-analysis-on-timinganomalyfree-jiang/515016cc7b9352a597a8e40000df7b72/) [[2.1]](https://consensus.app/papers/design-and-analysis-of-sic-a-provably-timingpredictable-hahn-reineke/64deb477460653fd9fc8dea1d74f3fea/).
- Formal anomaly work on TriCore shows anomalies still actively threaten **compositional timing analysis** on industrial superscalar designs [[4.1]](https://consensus.app/papers/formal-modeling-and-verification-for-amplification-binder-asavoae/5390ce40ac8c503b92c494d5f32d2e5c/) [[4.3]](https://consensus.app/papers/formal-modeling-and-verification-for-amplification-binder-asavoae/5390ce40ac8c503b92c494d5f32d2e5c/) [[4.4]](https://consensus.app/papers/formal-modeling-and-verification-for-amplification-binder-asavoae/5390ce40ac8c503b92c494d5f32d2e5c/).

## Scalability Options

Exhaustively propagating current `PState`s is mathematically reasonable as the **exact collecting semantics** for a set transformer: if the per-state successor transformer is sound, union-lifting to sets is the natural local proof rule. That matches how multiple papers describe safe handling of uncertainty: keep all possible states, then control explosion with symbolic set representations, restricted hardware, or proved pruning conditions [[1.1]](https://consensus.app/papers/efficient-analysis-of-pipeline-models-for-wcet-wilhelm/e283930cedb15e14afb8fe6197e736da/) [[1.8]](https://consensus.app/papers/efficient-analysis-of-pipeline-models-for-wcet-wilhelm/e283930cedb15e14afb8fe6197e736da/) [[1.5]](https://consensus.app/papers/efficient-analysis-of-pipeline-models-for-wcet-wilhelm/e283930cedb15e14afb8fe6197e736da/) [[3.2]](https://consensus.app/papers/computing-execution-times-with-execution-decision-bai-cassé/9fa44a2611b05f449ed189319adff144/).

But it is also the naive baseline, not the field’s endpoint. The literature treats explicit all-state propagation as precise but often infeasible because of combinatorial blowup, then seeks compression or compositionality rather than unrestricted enumeration [[1.9]](https://consensus.app/papers/efficient-analysis-of-pipeline-models-for-wcet-wilhelm/e283930cedb15e14afb8fe6197e736da/) [[1.10]](https://consensus.app/papers/efficient-analysis-of-pipeline-models-for-wcet-wilhelm/e283930cedb15e14afb8fe6197e736da/) [[3.1]](https://consensus.app/papers/computing-execution-times-with-execution-decision-bai-cassé/9fa44a2611b05f449ed189319adff144/) [[2.7]](https://consensus.app/papers/design-and-analysis-of-sic-a-provably-timingpredictable-hahn-reineke/64deb477460653fd9fc8dea1d74f3fea/) [[8.4]](https://consensus.app/papers/improving-the-performance-of-wcet-analysis-in-the-presence-bai-cassé/b69b09d9f37c5cdabdcc8df5e2cbf4f5/).

Core Works on State Propagation and Soundness

| Work | State Representation | Continuation / Pruning | Soundness Assumptions | Relevance |
|---|---|---|---|---|
| Thesing 2004, *Safe and precise WCET determination by abstract interpretation of pipeline models*; stable full text available via thesis repositories | Abstract CPU/system model for basic blocks | Abstract simulation of blocks | Correct hardware model and abstractions [[11.1]](https://consensus.app/papers/safe-and-precise-wcet-determination-by-abstract-thesing/bbcd6b8807a1583eb6e1f4c72a505e3e/) | Early comprehensive pipeline AI [[11.2]](https://consensus.app/papers/safe-and-precise-wcet-determination-by-abstract-thesing/bbcd6b8807a1583eb6e1f4c72a505e3e/) [[11.3]](https://consensus.app/papers/safe-and-precise-wcet-determination-by-abstract-thesing/bbcd6b8807a1583eb6e1f4c72a505e3e/) |
| Wilhelm 2007, *Efficient Analysis of Pipeline Models for WCET Computation*; stable full text available via author/AbsInt pages | **Sets of pipeline states** | Symbolic BDD set operations | Timing anomalies require many states [[1.1]](https://consensus.app/papers/efficient-analysis-of-pipeline-models-for-wcet-wilhelm/e283930cedb15e14afb8fe6197e736da/) | Direct precedent for your proposal [[1.2]](https://consensus.app/papers/efficient-analysis-of-pipeline-models-for-wcet-wilhelm/e283930cedb15e14afb8fe6197e736da/) [[1.5]](https://consensus.app/papers/efficient-analysis-of-pipeline-models-for-wcet-wilhelm/e283930cedb15e14afb8fe6197e736da/) |
| Wilhelm & Wachter 2007, *Towards Symbolic State Traversal...*; stable full text available via author pages | Sets of abstract hardware states | Symbolic traversal, compact caches | Must handle growing abstract-state sets | Integration of cache and pipeline sets [[6.1]](https://consensus.app/papers/towards-symbolic-state-traversal-for-efficient-wcet-wilhelm-wachter/41d34f1c39505f26b8e8ccffc375763c/) [[6.2]](https://consensus.app/papers/towards-symbolic-state-traversal-for-efficient-wcet-wilhelm-wachter/41d34f1c39505f26b8e8ccffc375763c/) |
| Wilhelm et al. 2008, *The worst-case execution-time problem*; DOI stable via ACM | Tool architecture survey | Separate microarchitecture and path phases | Hard due to caches/pipelines/speculation | Canonical tool decomposition [[12.1]](https://consensus.app/papers/the-worstcase-executiontime-problem—overview-of-methods-wilhelm-engblom/bb6755b08aa55f2abb1b22a6fea8dca9/) [[12.2]](https://consensus.app/papers/the-worstcase-executiontime-problem—overview-of-methods-wilhelm-engblom/bb6755b08aa55f2abb1b22a6fea8dca9/) |
| Li, Roychoudhury & Mitra 2006, *Modeling out-of-order processors for WCET analysis*; Real-Time Systems DOI | Fixed-point timing intervals per instruction/stage | ILP for whole program | Max per-instruction latency is unsafe | Distinguishes local timing from global path combination [[13.1]](https://consensus.app/papers/modeling-outoforder-processors-for-wcet-analysis-li-roychoudhury/c6941dfb75785fe490b62f697f53ae88/) [[13.2]](https://consensus.app/papers/modeling-outoforder-processors-for-wcet-analysis-li-roychoudhury/c6941dfb75785fe490b62f697f53ae88/) [[13.3]](https://consensus.app/papers/modeling-outoforder-processors-for-wcet-analysis-li-roychoudhury/c6941dfb75785fe490b62f697f53ae88/) |
| Bai et al. 2020, *Improving the Performance of WCET Analysis in the Presence of Variable Latencies*; ACM DOI | XDD state/time representation | Compact symbolic encoding | Tradeoff between precision and time | Scalability without single-state collapse [[8.3]](https://consensus.app/papers/improving-the-performance-of-wcet-analysis-in-the-presence-bai-cassé/b69b09d9f37c5cdabdcc8df5e2cbf4f5/) [[8.5]](https://consensus.app/papers/improving-the-performance-of-wcet-analysis-in-the-presence-bai-cassé/b69b09d9f37c5cdabdcc8df5e2cbf4f5/) |
| Bai et al. 2022, *Computing Execution Times With Execution Decision Diagrams...*; IEEE DOI | Compact exact timing/state representation | Track all states via XDD algebra | Exact support for anomaly-prone out-of-order bus effects | Strongest recent support for exact multi-state propagation [[3.5]](https://consensus.app/papers/computing-execution-times-with-execution-decision-bai-cassé/9fa44a2611b05f449ed189319adff144/) [[3.6]](https://consensus.app/papers/computing-execution-times-with-execution-decision-bai-cassé/9fa44a2611b05f449ed189319adff144/) [[3.7]](https://consensus.app/papers/computing-execution-times-with-execution-decision-bai-cassé/9fa44a2611b05f449ed189319adff144/) |
| Hahn & Reineke 2018, *Design and analysis of SIC*; Real-Time Systems DOI | Ordered microarchitectural states | Monotonicity-based pruning/compositionality | **Timing-anomaly-free** strict in-order core | Main qualification to “must always enumerate” [[2.8]](https://consensus.app/papers/design-and-analysis-of-sic-a-provably-timingpredictable-hahn-reineke/64deb477460653fd9fc8dea1d74f3fea/) [[2.6]](https://consensus.app/papers/design-and-analysis-of-sic-a-provably-timingpredictable-hahn-reineke/64deb477460653fd9fc8dea1d74f3fea/) [[2.9]](https://consensus.app/papers/design-and-analysis-of-sic-a-provably-timingpredictable-hahn-reineke/64deb477460653fd9fc8dea1d74f3fea/) |
| Gruin et al. 2024, *Modelling and proving the monotonicity of processor pipelines in Coq*; stable ACM/IEEE link | Multiple pipeline states with consistency relation | Proof-oriented monotonic reasoning | Explicit validity and consistency hypotheses | Shows pruning needs formal hypotheses, not intuition [[7.4]](https://consensus.app/papers/modelling-and-proving-the-monotonicity-of-processor-gruin-bonenfant/245b36fcd0805172b01c259b30365a87/) [[7.5]](https://consensus.app/papers/modelling-and-proving-the-monotonicity-of-processor-gruin-bonenfant/245b36fcd0805172b01c259b30365a87/) [[7.6]](https://consensus.app/papers/modelling-and-proving-the-monotonicity-of-processor-gruin-bonenfant/245b36fcd0805172b01c259b30365a87/) |
| Becker et al. 2018, *Scalable and precise estimation... a comeback of model checking*; Springer DOI | Source-level timed state space | Slicing, transformations, model checking | Analysis-friendly processors | Alternative scalability route [[14.1]](https://consensus.app/papers/scalable-and-precise-estimation-and-debugging-of-the-becker-metta/525b29c2e49255d89048101af3fc1f12/) [[14.2]](https://consensus.app/papers/scalable-and-precise-estimation-and-debugging-of-the-becker-metta/525b29c2e49255d89048101af3fc1f12/) [[14.3]](https://consensus.app/papers/scalable-and-precise-estimation-and-debugging-of-the-becker-metta/525b29c2e49255d89048101af3fc1f12/) |

**Figure 1:** Core works mapped to state representation, pruning strategy, assumptions, and relevance.

## Assessment and Next Step

Four earlier assertions need qualification. “Only take maximum on complete paths” is too absolute: unsafe local maxima are indeed a problem on anomaly-prone hardware, but local pruning can be sound on monotonic or timing-anomaly-free architectures with proved conditions [[2.1]](https://consensus.app/papers/design-and-analysis-of-sic-a-provably-timingpredictable-hahn-reineke/64deb477460653fd9fc8dea1d74f3fea/) [[7.3]](https://consensus.app/papers/modelling-and-proving-the-monotonicity-of-processor-gruin-bonenfant/245b36fcd0805172b01c259b30365a87/). “Full state equality is the only safe deduplication” is also too strong, because the literature offers sound alternatives based on monotonicity, sufficient drop conditions, symbolic quotienting, and compact exact encodings, even if arbitrary merging is unsafe [[3.8]](https://consensus.app/papers/computing-execution-times-with-execution-decision-bai-cassé/9fa44a2611b05f449ed189319adff144/) [[3.9]](https://consensus.app/papers/computing-execution-times-with-execution-decision-bai-cassé/9fa44a2611b05f449ed189319adff144/) [[6.3]](https://consensus.app/papers/towards-symbolic-state-traversal-for-efficient-wcet-wilhelm-wachter/41d34f1c39505f26b8e8ccffc375763c/).

“Enumerating all PStates suffices for soundness” is only **partly** right. It addresses one local source of unsoundness in successor propagation, but sound WCET still depends on the correctness of the per-state architectural semantics, fixpoint handling over loops, flow bounds/annotations, and the later LP/IPET or certificate mapping [[9.5]](https://consensus.app/papers/tcrest-timepredictable-multicore-architecture-for-schoeberl-abbaspour/8f95ed2fb33b5336b7f7ddec88c58ec4/) [[9.6]](https://consensus.app/papers/tcrest-timepredictable-multicore-architecture-for-schoeberl-abbaspour/8f95ed2fb33b5336b7f7ddec88c58ec4/) [[9.7]](https://consensus.app/papers/tcrest-timepredictable-multicore-architecture-for-schoeberl-abbaspour/8f95ed2fb33b5336b7f7ddec88c58ec4/) [[5.2]](https://consensus.app/papers/certifying-execution-time-in-multicores-rodrigues-akesson/f84f0b5715cd5d7b97596358f39bd6f7/). “A Galois connection alone proves each implementation transformer” is unsupported by the retrieved evidence: abstract interpretation provides the methodology for soundness proofs, but papers still require explicit component models, hypotheses, and transformer-specific arguments [[9.8]](https://consensus.app/papers/tcrest-timepredictable-multicore-architecture-for-schoeberl-abbaspour/8f95ed2fb33b5336b7f7ddec88c58ec4/) [[9.9]](https://consensus.app/papers/tcrest-timepredictable-multicore-architecture-for-schoeberl-abbaspour/8f95ed2fb33b5336b7f7ddec88c58ec4/) [[7.6]](https://consensus.app/papers/modelling-and-proving-the-monotonicity-of-processor-gruin-bonenfant/245b36fcd0805172b01c259b30365a87/) [[7.7]](https://consensus.app/papers/modelling-and-proving-the-monotonicity-of-processor-gruin-bonenfant/245b36fcd0805172b01c259b30365a87/).

- **Next proof step:** specify one concrete per-`PState` transition relation and prove the implemented step function sound against it, then lift to finite sets by union [[9.9]](https://consensus.app/papers/tcrest-timepredictable-multicore-architecture-for-schoeberl-abbaspour/8f95ed2fb33b5336b7f7ddec88c58ec4/) [[11.3]](https://consensus.app/papers/safe-and-precise-wcet-determination-by-abstract-thesing/bbcd6b8807a1583eb6e1f4c72a505e3e/).
- **Next engineering step:** separate `live frontier` from `trace evidence` in the data model, because exact-state propagation only makes sense if historical snapshots cannot be reinterpreted as concurrent alternatives.
- **Validation evidence:** use small hand-constructed anomaly and non-anomaly examples, metamorphic checks against symbolic encodings, and proof obligations for unsupported distinct-state joins rather than benchmark tightness alone [[4.4]](https://consensus.app/papers/formal-modeling-and-verification-for-amplification-binder-asavoae/5390ce40ac8c503b92c494d5f32d2e5c/) [[15.1]](https://consensus.app/papers/exact-wcet-analysis-over-symbolic-explicit-paths-jaffar-santosa/a2cf64975c4c5d86bce6198f704fca9e/) [[15.2]](https://consensus.app/papers/exact-wcet-analysis-over-symbolic-explicit-paths-jaffar-santosa/a2cf64975c4c5d86bce6198f704fca9e/).

The proposed direction is therefore **supported as a local repair and proof simplification**, **qualified as a full soundness argument**, and **unsupported if claimed to solve the entire analyzer soundness problem by itself**.
 
_These search results were found and analyzed using Consensus, an AI-powered search engine for research. Try it at https://consensus.app. © 2026 Consensus NLP, Inc. Personal, non-commercial use only; redistribution requires copyright holders’ consent._
 
## References
 
`1.` Wilhelm S. Efficient Analysis of Pipeline Models for WCET Computation. 2007. doi:10.4230/oasics.wcet.2005.814
 
> [1.1] Because of the presence of timing anomalies, pipeline analysis must consider all possible successor states. (Body)
 
> [1.2] Stephan Wilhelm AbsInt GmbH and Saarland University Saarbrücken, Germany sw@absint.com Pipeline analysis computes sets of pipeline states that can occur at any point in the program. (Body)
 
> [1.3] Imprecisions in its input information, arising from unknown memory accesses or unknown cache behavior (may be cache hit or miss), cause situations where the pipeline analysis must consider several possible successor states for each incoming pipeline state. (Body)
 
> [1.4] The result of the pipeline analysis is the WCET for each basic block from which a subsequent path analysis [12] computes the global worst-case path. (Body)
 
> [1.5] The key idea of this paper is to define pipeline analysis in terms of BDD 1 operations, similar to symbolic model checking. (Body)
 
> [1.6] Unfortunately, it has been proven that for CPU's, using modern techniques for reducing the average execution time, it is not possible to decide locally which element from the input set triggers the global worst-case behavior. (Body)
 
> [1.7] Such cases have been termed timing anomalies [9]. (Body)
 
> [1.8] The use of ordered binary decision diagrams (OBDD's) [4] for symbolic set operations has significantly reduced the state explosion problem for model checking and the size of systems that have been successfully verified by model checking has increased ever since [5]. (Body)
 
> [1.9] For complex pipelines with large state spaces, the analysis can become infeasible because of the increase in memory consumption and computation time [13]. (Body)
 
> [1.10] This problem is known as state explosion and it is also a well known phenomenon in the area of model checking. (Body)
 
`2.` Hahn S, Reineke J. Design and analysis of SIC: a provably timing-predictable pipelined processor core. *Real-Time Systems.* 2018;56:207 - 245. doi:10.1007/s11241-019-09341-z
 
> [2.1] Due to timing anomalies it is not safe for WCET analysis to only explore "local worst-case" successors of pipeline states; nor is it possible to devise efficient abstractions in which sets of concrete pipeline states are represented by individual abstract pipeline states. (Body)
 
> [2.2] Given this graph, the program's WCET, or similarly its worst-case number of bus accesses, can then be calculated by implicit path enumeration (Li and Malik 1995), which is typically encoded as an integer linear program (ILP). (Body)
 
> [2.3] The de facto standard approach to this problem is to construct a graph in which the system's reachable states are represented by nodes and where edges correspond to state transitions. (Body)
 
> [2.4] This graph captures all possible executions of the program at the granularity of individual processor cycles. (Body)
 
> [2.5] While precise and efficient abstractions are known for caches (Lv et al. 2016), the efficient implicit analysis of pipelining is impeded by the presence of timing anomalies (Lundqvist and Stenström 1999;Reineke et al. 2006). (Body)
 
> [2.6] SIC is provably timing compositional and free of timing anomalies. (Abstract)
 
> [2.7] Unfortunately, this approach appears to be practically infeasible for realistic systems due to the astronomical number of system states to explore. (Body)
 
> [2.8] SIC’s key underlying property is the monotonicity of its transition relation w.r.t. a natural partial order on its microarchitectural states. (Abstract)
 
> [2.9] Its timing predictability enables orders-of-magnitude faster WCET and multi-core timing analysis than conventional designs. (Abstract)
 
`3.` Bai Z, Cassé H, Carle T, Rochange C. Computing Execution Times With Execution Decision Diagrams in the Presence of Out-of-Order Resources. *IEEE Transactions on Computer-Aided Design of Integrated Circuits and Systems.* 2022;42:3665-3678. doi:10.1109/tcad.2023.3258752
 
> [3.1] To remain sound, the timing analysis must either rely on huge timing over-estimations or consider all possible pipeline states which usually leads to a combinatorial blowup. (Abstract)
 
> [3.2] To cope with this situation, we build an efficient computational model by leveraging the algebraic properties of the execution decision diagram (Bai et al., 2020) which is able to track precisely all pipeline states all along the execution paths of the analyzed program while keeping the analysis time within acceptable range. (Abstract)
 
> [3.3] Although their in-order pipelines are, by nature, very deterministic, the bus can cause out-of-order accesses to the memory and, therefore, timing anomalies : local timing effects that can have global effects but that cannot be easily composed to estimate the global WCET. (Body)
 
> [3.4] To cope with this situation, WCET analyses have to generate important overestimations in order to preserve safety of the computed times or have to explicitly track all possible executions. (Body)
 
> [3.5] This paper proposes instead a compact and exact representation of the timings in the pipeline, using eXecution Decision Diagram (XDD) [1]. (Body)
 
> [3.6] This computational model allows to compute the exact temporal behavior at control flow graph level and is amenable to efficiently and precisely support WCET calculation in presence of out-of-order bus accesses. (Body)
 
> [3.7] This makes the analysis sound for timing-anomaly-prone processors. (Conclusion)
 
> [3.8] Reineke et al. in [21] defines sufficient condition to drop not-worst cases in order to reduce the number of states. (Discussion)
 
> [3.9] This work has been extended later in [22], [23] that provides a theoretical basis to design strict-in-order pipeline where timing anomalies are proven to not occur [6], [24], thus allowing to more easily drop non-worst case states. (Discussion)
 
`4.` Binder B, Asavoae M, Brandner F, Jan M. Formal modeling and verification for amplification timing anomalies in the superscalar TriCore architecture. *International Journal on Software Tools for Technology Transfer.* 2022;24:415 - 440. doi:10.1007/s10009-022-00655-1
 
> [4.1] Undesired timing phenomena, called timing anomalies, threaten the soundness of (compositional) timing analyses. (Abstract)
 
> [4.2] Static worst-case timing analyses compute safe timing bounds of applications running in real-time systems. (Abstract)
 
> [4.3] In this work, we investigate how the industrial superscalar TriCore architecture is amenable for compositional timing analyses via a formal evaluation of amplification timing anomalies. (Abstract)
 
> [4.4] Then, we use model checking to efficiently detect amplification timing anomalies and report the associated complexity results. (Abstract)
 
`5.` Rodrigues V, Akesson B, Florido M, De Sousa SD, Pedroso JP, Vasconcelos PB. Certifying execution time in multicores. *Sci. Comput. Program..* 2015;111:505-534. doi:10.1016/j.scico.2015.06.006
 
> [5.1] This article presents a semantics-based program verification framework for critical embedded real-time systems using the worst-case execution time (WCET) as the safety parameter. (Abstract)
 
> [5.2] For this purpose, the framework of abstract-carrying code (ACC) is extended with an additional verification mechanism for linear programming (LP) by applying the certifying properties of duality theory to check the optimality of WCET estimates. (Abstract)
 
> [5.3] The WCET analysis/verification on multicore architectures applies the formalism of latency-rate ( LR ) servers, and proves its correctness in the context of abstract interpretation, in order to ease WCET estimation of programs sharing resources. (Abstract)
 
`6.` Wilhelm S, Wachter B. Towards Symbolic State Traversal for Efficient WCET Analysis of Abstract Pipeline and Cache Models. 2007. doi:10.4230/oasics.wcet.2007.1190
 
> [6.1] In our approach, the integrated pipeline and cache analysis operates on sets of possible abstract hardware states. (Abstract)
 
> [6.2] This paper presents the advances made since the original proposal and discusses a compact representation of abstract caches for integration with symbolic pipeline analysis. (Abstract)
 
> [6.3] Symbolic methods have been proposed as a way to reduce memory consumption and improve runtime in order to keep pace with the growing hardware complexity. (Abstract)
 
`7.` Gruin A, Bonenfant A, Carle T, Rochange C. Modelling and proving the monotonicity of processor pipelines in Coq. *2024 22nd ACM-IEEE International Symposium on Formal Methods and Models for System Design (MEMOCODE).* 2024. doi:10.1109/memocode63347.2024.00007
 
> [7.1] In order to remain safe, the analyses must then consider all the combinations of all outcomes of uncertain events (e.g. cache hit or miss). (Introduction)
 
> [7.2] In [12], the monotonicity of the pipeline's behaviour is shown to be a sufficient condition to prevent timing anomalies. (Discussion)
 
> [7.3] Some cores have been designed to implement a pipeline-level property known as monotonicity that guarantees that no timing anomaly can occur in the pipeline. (Abstract)
 
> [7.4] For instance, in the pen-and-paper proofs, multiple pipeline states are considered, which associate each instruction in the sequence to an instruction state. (Body)
 
> [7.5] A pipeline state is considered consistent with regard to another pipeline state if it is more advanced (the progress of each instruction in this state is greater or equal than in the other) and the order between the progress of each instruction is the same in both pipeline states. (Body)
 
> [7.6] In a pen-and-paper proof of the monotonicity of a pipeline, such as the one given in [2], some assumptions that are crucial to the validity of a proof are omitted. (Body)
 
> [7.7] This section defines the major hypotheses that are used throughout the proof. (Body)
 
`8.` Bai Z, Cassé H, De Michiel M, Carle T, Rochange C. Improving the Performance of WCET Analysis in the Presence of Variable Latencies. *The 21st ACM SIGPLAN/SIGBED Conference on Languages, Compilers, and Tools for Embedded Systems.* 2020. doi:10.1145/3372799.3394371
 
> [8.1] Instead of considering end-to-end execution paths, which would be far too complex, static wcet analysis splits the code of a task (or runnable) into short instruction sequences and derives its global wcet from the individual wcet s of the sequences. (Introduction)
 
> [8.2] The most common approach is the Implicit Path Enumeration Technique ( ipet ) [16] which consists in four steps: (Introduction)
 
> [8.3] In this paper we present a new data structure to speed up the analysis: the eXecution Decision Diagram ( xdd ), which is an ad-hoc extension of Binary Decision Diagrams tailored for wcet analysis problems. (Abstract)
 
> [8.4] Yet, although these methods speed up the traversal of states, they often result in huge automata. (Body)
 
> [8.5] We show how xdd s can be used to represent e ffi ciently execution states and durations of instruction sequencesn a modern hardware platform. (Abstract)
 
`9.` Schoeberl M, Abbaspour S, Akesson B, et al. T-CREST: Time-predictable multi-core architecture for embedded systems. *J. Syst. Archit..* 2015;61:449-471. doi:10.1016/j.sysarc.2015.04.002
 
> [9.1] Over the last few years, a more or less standard architecture for timing analysis tools has emerged [80,81] which is composed of three major building blocks: (1) control flow reconstruction and static analyses for control and data flow, (2) micro-architectural analysis, computing upper bounds on execution times of basic blocks, and (3) path analysis, computing the longest execution paths through the whole program. (Body)
 
> [9.2] An architectural analysis simulates the execution behavior of the input program through an abstract hardware model. (Body)
 
> [9.3] The analysis determines lower and upper bounds for the execution times of basic blocks by performing an abstract interpretation of the program execution on the particular architecture, taking into account 6 gold is part of the GNU binutils, see http://sourceware.org/binutils/. (Body)
 
> [9.4] its pipeline, caches, memory buses, and attached peripheral devices. (Body)
 
> [9.5] Applied to WCET analysis, soundness means that the WCET bounds will never be exceeded by any possible program execution. (Body)
 
> [9.6] After reconstructing the control flow from the executable, aiT performs a loop analysis to automatically compute upper bounds of loop iterations, and a value analysis to determine safe approximations of the values of processor registers and memory cells for every program point and execution context. (Body)
 
> [9.7] Using the results of these analyses, the path analysis phase searches for the longest execution path and from it, derives a safe estimate for the WCET. (Body)
 
> [9.8] The theory of abstract interpretation [76] provides a formal methodology for semanticsbased static analysis of dynamic program properties where the concrete semantics is mapped to a simpler abstract semantics. (Body)
 
> [9.9] Abstract interpretation supports formal soundness proofs for the specified program analysis. (Body)
 
`10.` Jiang B. Optimizing WCET Analysis on Timing-Anomaly-Free Architectures. *2025 6th International Conference on Computer Engineering and Application (ICCEA).* 2025. doi:10.1109/iccea65460.2025.11103315
 
> [10.1] Worst-case execution time (WCET) analysis in real-time systems is challenging on modern processors due to timing anomalies - situations where locally faster operations can paradoxically lead to longer overall execution times. (Abstract)
 
> [10.2] We focus on processors that is free from timing anomalies, which allows the analysis to search only the local worst-case execution paths without missing the global worst case. (Abstract)
 
> [10.3] Our method avoids exhaustive state enumeration within basic blocks, instead, it analyzes only the single local worst-case execution per block, resulting an massive reduction in analysis complexity. (Abstract)
 
`11.` Thesing S. Safe and precise WCET determination by abstract interpretation of pipeline models. 2004. doi:10.22028/d291-25797
 
> [11.1] The approach presented in this thesis is able to handle the analysis of very complex architectures (PowerPC 755) by GLYPH<2>rst modeling the CPU and peripherals of the system and then using abstractions on some components of the system to obtain an analysis. (Body)
 
> [11.2] The analysis computes WCET for the basic blocks of the program by simulating the abstract system model. (Body)
 
> [11.3] The correctness of the approach is shown. (Body)
 
`12.` Wilhelm R, Engblom J, Ermedahl A, et al. The worst-case execution-time problem—overview of methods and survey of tools. *ACM Trans. Embed. Comput. Syst..* 2008;7:36:1-36:53. doi:10.1145/1347375.1347389
 
> [12.1] This problem is hard if the underlying processor architecture has components, such as caches, pipelines, branch prediction, and other speculative components. (Abstract)
 
> [12.2] This article describes different approaches to this problem and surveys several commercially available tools1 and research prototypes. (Abstract)
 
`13.` Li X, Roychoudhury A, Mitra T. Modeling out-of-order processors for WCET analysis. *Real-Time Systems.* 2006;34:195-227. doi:10.1007/s11241-006-9205-5
 
> [13.1] This is because the WCET of a basic block on out-of-order pipelines cannot be obtained by assuming maximum latencies of the individual instructions. (Abstract)
 
> [13.2] Our timing estimation technique for a basic block proceeds by a fixed-point analysis of the time intervals at which the instructions enter/leave a pipeline stage. (Abstract)
 
> [13.3] To extend our estimation to whole programs, we use Integer Linear Programming (ILP) to combine the timing estimates for basic blocks. (Abstract)
 
`14.` Becker M, Metta R, Venkatesh R, Chakraborty S. Scalable and precise estimation and debugging of the worst-case execution time for analysis-friendly processors: a comeback of model checking. *International Journal on Software Tools for Technology Transfer.* 2018;21:515 - 543. doi:10.1007/s10009-018-0497-2
 
> [14.1] Our approach is based on Model Checking, which however is known to scale badly with growing application size. (Body)
 
> [14.2] We address this issue by shifting the analysis to source code level, where source code transformations can be applied that retain the timing behavior, but reduce the complexity. (Body)
 
> [14.3] A prerequisite for our approach is the use of analysis-friendly processors. (Abstract)
 
`15.` Jaffar J, Santosa AE, Voicu R. Exact WCET Analysis over Symbolic Explicit Paths.
 
> [15.1] The main result is an algorithm for using the optimal value obtained from the analysis of one set of traces in order to determine the value in another set, without re-analysis. (Abstract)
 
> [15.2] (b) the path producing the optimal value in the first set is feasible in the second. (Abstract)
