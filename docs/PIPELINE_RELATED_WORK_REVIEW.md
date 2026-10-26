# Pipeline-state propagation: related work and reassessment

Review date: 2026-10-26. Repository snapshot: `bf3f60db8036b86ee7b2a8cdb80f2bc4f5d3eff7`.

Subsequent implementation work is documented in the
[v5 continuation contract](PIPELINE_ALTERNATIVES_CONTRACT.md) and
[v6 timing composition contract](TIMING_COMPOSITION_CONTRACT.md). The latter
records a newly reproduced internal timing underbound in the old LP mapping;
that finding is separate from the literature assessment below.

## Assessment

Propagating the futures of all incoming pipeline states is a reasonable reference
semantics. It is also **already the design described in this project's thesis
and article**. Presenting it as a new remedy for a missing conceptual idea was
misleading. The substantive task is to establish faithful implementation of that
design, including its resource updates, control flow and timing summaries.

My earlier recommendation also overemphasized explicit enumeration of complete
program paths. Related work supports representing sets of possible pipeline
configurations, computing their successors, and using conservative timing
summaries in a separate path analysis. It also supports compact symbolic
representations and proved abstractions that replace many configurations.
Neither complete path enumeration nor preservation of every correlation is a
universal soundness requirement.

This review supports the published plural-state approach. It does not establish
whole-analyzer soundness, a new counterexample to an accepted WCET result, or the
correctness of every claim in the manuscripts.

## Method and evidence

The user requested Consensus. Its completed research thread is available at
[View this in Consensus](https://consensus.app/search/prepare-a-related-work-literature-review-and-criti/TvNdO5WHTP2dg6jcZhItsw/).
The [unaltered generated report](../audit/2026-10-26/pipeline-related-work/Prepare%20a%20related-work%20literature%20review%20and%20critical%20assessment%20of%20a%20proposed%20c.md)
and [tool provenance](../audit/2026-10-26/pipeline-related-work/consensus-provenance.json)
are preserved separately.

The assessment here is an independent comparison of primary publications,
the supplied manuscript PDFs and the repository. The generated report is a
discovery aid, not authority for the conclusion. This is a focused related-work
review, not a systematic or exhaustive survey. In particular, its automated
retrieval statistics do not measure how many papers were independently read.

Evidence levels below distinguish full relevant sections from abstracts,
publication metadata and indexed excerpts. The search found relevant work through
2026; it does not establish exhaustive coverage of recent publications.

## What the supplied manuscripts actually prescribe

The thesis, §6.8.1, printed p.128, defines a powerset pipeline domain with union
as join. Equations 6.35–6.40, pp.130–131, lift the instruction transformer to
incoming states and distinguish instruction completion from unrestricted
transitive closure. Most decisively, pp.138–139 explain why the locally largest
timing property need not yield the global worst case, then give:

```haskell
FP# i = map (\s -> squash i s)
```

This advances **each incoming hybrid state** until the relevant instruction
completes. Discarding intermediate snapshots within one such evolution is
different from discarding competing incoming states.
Source: supplied [thesis](/home/victorr/Downloads/24557.pdf), printed pp.128–139.

The article §4.1, pp.518–519, likewise applies its completion transformer to every
incoming hybrid state at a join. Example 4, pp.519–520, then obtains a local CPI
bound as the maximum of `{11,9,9,9}`, under its compositionality assumption.
Thus the publication explicitly combines plural states with scalar local cost
summaries. A blanket prohibition on taking maxima before program termination
would contradict this design.
Source: Rodrigues et al., [Certifying execution time in multicores](https://doi.org/10.1016/j.scico.2015.06.006),
2015; relevant full text checked in the supplied PDF.

These passages settle the intended treatment of plural pipeline states. They
do not, on their own, settle whether every implemented stage transition or
timing charge meets the manuscript's assumptions.

## Related work

| Publication | Relevant result and implication | Evidence inspected |
|---|---|---|
| Schneider & Ferdinand, **Pipeline Behavior Prediction for Superscalar Processors by Abstract Interpretation**, LCTES 1999, pp.35–44. [Paper](https://www.scarpaz.com/2100-papers/p35-schneider.pdf), [DOI](https://doi.org/10.1145/314403.314432). | §4.3 defines abstract pipeline states as sets, update as pointwise lifting, and join as union. §4.4 uses CFG equations. This is a direct predecessor for advancing plural configurations without separately enumerating every complete execution. | Primary paper, §§4.3–4.4, especially p.38. |
| Stephan Thesing, **Safe and Precise WCET Determination by Abstract Interpretation of Pipeline Models**, dissertation, 2004. [Full text](https://d-nb.info/97544638X/34). | Chapter 5 derives a sound pipeline analysis using abstract state sets and a separate time upper bound. Chapter 6 combines local timings with loop analysis and ILP path analysis. The set union and maximum time bound coexist; scalar timing information does not require deleting the other configurations. | Primary thesis, Chapters 5–6 and validation discussion. |
| Stephan Wilhelm, **Efficient Analysis of Pipeline Models for WCET Computation**, WCET 2005, pp.37–40; proceedings deposited in 2007. [Paper and metadata](https://drops.dagstuhl.de/entities/document/10.4230/OASIcs.WCET.2005.814). | Pipeline analysis computes sets of possible configurations and successors. BDD operations offer a compact representation of those sets. Supports the semantic approach while warning against assuming explicit lists will scale. | Full primary paper. Conference year and repository publication year distinguished. |
| Reineke et al., **A Definition and Classification of Timing Anomalies**, WCET 2006. [Paper](https://drops.dagstuhl.de/opus/volltexte/2006/671/pdf/WCET_Reineke.671.pdf). | Formalizes why a locally slower event need not produce the globally slowest execution. This defeats a general local-worst-event assumption. It does not by itself exhibit a counterexample to this repository's former max-elapsed-state helper. | Full primary paper, definitions and examples. |
| Stephan Wilhelm & Björn Wachter, **Towards Symbolic State Traversal for Efficient WCET Analysis of Abstract Pipeline and Cache Models**, WCET 2007. [Paper](https://drops.dagstuhl.de/entities/document/10.4230/OASIcs.WCET.2007.1190). | Advances BDD-based traversal and discusses joining cache abstractions for equal pipeline configurations. State coverage can survive both symbolic compression and deliberate loss of correlations. Its integrated symbolic cache treatment is a proposal; the reported implementation covers pipeline analysis. | Primary paper, §§7–9. |
| Rodrigues et al., **Certifying execution time in multicores**, Science of Computer Programming 111, pp.505–534, 2015. [DOI](https://doi.org/10.1016/j.scico.2015.06.006). | Explicitly propagates each incoming hybrid state and extracts local maximum timing properties afterward. This is the closest specification for the repository, rather than merely an external analogy. | Supplied full text, §4.1 and Example 4. |
| Hahn, Reineke & Wilhelm, **Toward Compact Abstractions for Processor Pipelines**, 2015, pp.205–220. [Publisher](https://link.springer.com/chapter/10.1007/978-3-319-23506-6_14). | Proposes a compact abstraction based on minimum instruction progress rather than an unrestricted powerset representation. Supports investigating a proved progress abstraction, not treating explicit enumeration as the only legitimate solution. | Publisher abstract and metadata; full text inaccessible in this review. No specific theorem is attributed here. |
| Hahn & Reineke, **Design and analysis of SIC: a provably timing-predictable pipelined processor core**, Real-Time Systems 56, pp.207–245, 2020; online 2019. [Journal](https://link.springer.com/article/10.1007/s11241-019-09341-z), [2018 conference predecessor](https://embedded.cs.uni-saarland.de/publications/SIC-RTSS2018.pdf). | The conference version proves cycle monotonicity and finishing-time dominance using an instruction-progress order, with architecture and instruction-sequence assumptions. Such results can justify reductions between comparable configurations. They do not authorize selecting an arbitrary configuration by accumulated elapsed time. | Journal metadata/abstract; full conference paper, Theorems IV.3–IV.4. |
| Bai, Cassé, De Michiel, Carle & Rochange, **Improving the Performance of WCET Analysis in the Presence of Variable Latencies**, LCTES 2020, pp.119–130. [Conference record](https://conf.researchr.org/details/LCTES-2020/LCTES-2020-papers/14/Improving-the-performance-of-WCET-analysis-in-the-presence-of-variable-latencies), [DOI](https://doi.org/10.1145/3372799.3394371). | Relevant precursor to the execution-decision-diagram approach below. Its relevance concerns compact treatment of variable timing; detailed algorithmic claims here rely on the accessible later paper. | Primary conference metadata; Consensus reports full-text access, but this review did not independently retrieve the full paper. |
| Bai, Cassé, Carle & Rochange, **Computing Execution Times With Execution Decision Diagrams in the Presence of Out-of-Order Resources**, IEEE TCAD 42(11), pp.3665–3678, 2023. [Author preprint](https://arxiv.org/abs/2207.07481), [journal DOI](https://doi.org/10.1109/TCAD.2023.3258752). | XDDs compactly represent event-dependent timings. The CFG algorithm still unions predecessor output vectors and processes incoming alternatives to a fixed point. Its execution graphs are instruction/stage dependency DAGs, not graphs whose vertices are full machine states. Rebasing and loop event identities require care. | Full 2022 author preprint, §§II–V; journal date checked against the author's bibliography. |
| Gruin, Bonenfant, Carle & Rochange, **Modelling and proving the monotonicity of processor pipelines in Coq**, MEMOCODE 2024, pp.12–21. [Proceedings paper](https://web.eng.fiu.edu/gaquan/Papers/ESWEEK24Papers/CPS-Proceedings/pdfs/MEMOCODE/780200a012/780200a012.pdf), [DOI](https://doi.org/10.1109/MEMOCODE63347.2024.00007). | Mechanizes monotonicity for a pipeline model, with state validity and consistent instruction progress as hypotheses. A useful template for defining and proving a reduction order. The hypotheses involve more information than elapsed cost. | Primary proceedings passages available through indexed excerpts; direct full-PDF retrieval failed. |
| Feuilletin, Leothaud, Rokicki, Derrien & Puaut, **WCET Analysis of HLS-Generated Processors Using Abstract Interpretation**, ECRTS 2026. [Primary paper](https://drops.dagstuhl.de/storage/00lipics/lipics-vol375-ecrts2026/html/LIPIcs.ECRTS.2026.14/LIPIcs.ECRTS.2026.14.html). | Processes incoming abstract states and possible penalties in a weighted graph for each basic block, then uses IPET at task level. This recent example reinforces the separation between local alternative exploration and global path optimization. Its evaluation uses a simple core without caches or dynamic branch prediction; it supplies no transferable hardware-soundness theorem for this prototype. | Full primary text, §§3–6. |

The shared principle is **coverage of relevant futures**, with a choice of
representation. Literal enumeration, BDDs, XDDs and progress abstractions are not
interchangeable implementations without additional correspondence arguments.

## Corrections to my earlier advice

1. **Novelty and manuscript alignment.** Advancing all incoming states restores
   the thesis's stated design. It should not be presented as a newly discovered
   theoretical repair.

2. **Where maxima are allowed.** My suggestion to defer every maximum until
   complete executions was too strong. A local cost can be the maximum over all
   covered entry states while the analysis separately propagates their possible
   exits. Global composition still needs a proof that those costs cover every
   execution, including overlap and boundary effects. The article's Example 4
   and Thesing's state-set/time-bound domain demonstrate this distinction.

3. **What must be enumerated.** Every relevant behavior must be represented,
   but every complete path need not be explicitly listed. A fixed-point
   computation can summarize arbitrarily many paths. Obtaining a finite WCET
   additionally requires sound execution bounds and cost composition; a
   reachability fixed point alone does not establish a finite loop bound.

4. **Which reductions are permissible.** Exact duplicate removal is a simple
   reference optimization, not the only sound reduction. A sound join can
   introduce infeasible combinations and still overapproximate behavior.
   Subsumption, symbolic representation and weighted simulation are legitimate
   when their coverage and timing properties are established.

5. **What timing-anomaly evidence establishes.** It refutes an unrestricted
   local-worst-case principle. Conversely, absence of anomalies does not
   automatically justify choosing the maximum-elapsed member of an arbitrary
   set. The SIC results use a specific order, matching instruction sequences and
   architectural assumptions. Those hypotheses must be checked for this model.

6. **What has actually been found in this repository.** The current frontier
   already retains separate continuations and supplies a singleton live state
   to the simulator. This review supplies no demonstrated accepted WCET
   underestimate caused by the old maximum-state selection. The current
   singleton restriction limits supported inputs; it is not evidence that
   discarded alternative behaviors are infeasible.

## The proof obligation for plural-state propagation

Let `gamma(a)` denote the concrete states represented by one abstract state, and
define the disjunctive concretization and lifted transfer by:

```text
gamma_or(S) = union { gamma(a) | a in S }
F_or_i(S)   = union { F_i(a)   | a in S }
```

Suppose the instruction-completion transformer already satisfies:

```text
Post_i(gamma(a)) subseteq gamma_or(F_i(a))
```

Then:

```text
Post_i(gamma_or(S))
  = union { Post_i(gamma(a)) | a in S }
  subseteq union { gamma_or(F_i(a)) | a in S }
  = gamma_or(F_or_i(S))
```

This is a mathematical soundness argument, independent of benchmarking.
Deterministic per-input completion gives the thesis's `map squash`; a
nondeterministic abstract transition requires collecting every successor.
Timing must be included in the relation or covered by a corresponding cost
inequality. Initial-state coverage, control flow, completion/termination and
the final LP bound remain composition obligations.

A sound transformer derived through the manuscript's abstraction construction
can supply the premise. The implementation task is to show that the executed
functions realize that transformer. Benchmarks can expose a mismatch; they
cannot replace the derivation.

## Consequences for the current implementation

These are observations about the inspected commit, rather than results inferred
from the external literature:

- [Arm.Pipeline](../src/Arm/Pipeline.hs) defines `Pipeline a = [PState a]`.
  Its join concatenates and sorts alternatives. Lists can contain duplicates,
  so their semantic interpretation is a set rather than literal list equality.
- [Frontier](../src/Analyzer/Frontier.hs) keeps each continuation's CPU, call
  context and counts separate. It currently requires one live pipeline state.
  It preserves chronological snapshots as evidence, while only the final
  snapshot becomes the next live state.
- [Interpreter.collection](../src/Analyzer/Interpreter.hs) traverses successive
  instructions from one input state. Its returned list is a history of that
  traversal. Feeding every historical snapshot back as a live alternative would
  not implement the manuscript's pointwise incoming-state transformer.
- [PipelineModel.merge](../src/Analyzer/PipelineModel.hs) currently accepts a
  singleton or exact duplicate copies. It also imports outer registers and
  memory into the selected pipeline state. Supporting plural inputs requires
  defining how these outer abstractions relate to each input's buffers. A
  Cartesian abstraction might be sound, but must be made explicit.
- [PState equality and ordering](../src/Arm/Pipeline.hs) differ: equality checks
  the full state, while ordering uses a timing key. The current `Ord` therefore
  cannot be used as state identity in an ordered set for sound deduplication.
  Equal pipeline states also do not identify full continuations when call
  contexts, remaining CFG or count summaries differ.

Full structural equality is a useful baseline but a poor general convergence
criterion: absolute clocks and accumulated counts keep changing around loops.
A compact state representation may separate accumulated cost from state that
affects the future. That transformation must preserve relevant timing phase:
[sharedAccess](../src/Analyzer/PipelineModel.hs) uses arrival modulo the TDM
period. Simply dropping absolute time would be unjustified. Relative deadlines,
pending tasks and resource state also need consideration.

## Revised next step

The justified next implementation increment is to make the manuscript's
instruction-boundary transformer explicit and reviewable:

1. Give live alternatives and chronological evidence distinct representations.
   Preserve the necessary control and resource context for each live input.
2. Advance every live input to instruction completion, collecting all possible
   endpoints and their timing evidence. State and prove the connection to the
   manuscript transformer, including buffer synchronization.
3. Keep a small explicit implementation as a reference. Exercise cases where
   equal present costs have different resource states and where different
   initial states produce different future timings. Tests check implementation
   correspondence; the proof supplies the general claim.
4. Separately establish conservative local cost extraction and its mapping to
   the existing LP objective and execution-count constraints.
5. Profile the reference implementation before choosing a compact
   representation. Introduce only reductions with a stated abstraction or
   simulation argument, including time-phase and context assumptions.

The current bounded frontier remains useful for reference execution and
regression evidence. Making full program enumeration the permanent scalable
architecture is not required by the published semantics or this literature.

## Corrections and limits of the Consensus output

The preserved report contains bibliographic dates that need qualification:
SIC's cited journal article is 2020, online 2019, whereas its conference
predecessor is 2018; the cited TCAD article is 2023, with a 2022 preprint.
Wilhelm's WCET 2005 paper was deposited in the proceedings repository in 2007.

Its broad language about scalar maxima on monotonic architectures needs the
state-order qualifications above. Its execution-graph discussion should not
conflate event/dependency DAGs with graphs of reachable machine configurations.
Consensus did not have the supplied Rodrigues article's full text; the direct
manuscript comparison here fills that gap.

No analyzer code or historical validation archive was changed for this review.
The unresolved issues are implementation correspondence, model assumptions,
scalability and end-to-end timing composition. The evidence reviewed here does
not discredit the central published use of collecting pipeline semantics.
