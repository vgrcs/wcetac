# Published domain-source locators

Verified 19 November 2026 against the original articles, not a secondary literature summary. This file records provenance and the limits of the proposed adaptation. The mathematical definitions in the note still require their own proofs where they differ from these articles.

## Cache source

Christian Ferdinand, Florian Martin, Reinhard Wilhelm and Martin Alt, **“Cache behavior prediction by abstract interpretation,”** *Science of Computer Programming* **35** (1999), 163–189. DOI: `10.1016/S0167-6423(99)00010-6`.

Primary article text inspected at <https://www.academia.edu/19175664/Cache_behavior_prediction_by_abstract_interpretation>. This page reproduces the original article, with printed page boundaries. Publisher record: <https://www.sciencedirect.com/science/article/pii/S0167642399000106> (publisher retrieval returned HTTP 403). The source below is the original article text, not the Academia summary material.

| Printed location | Exact locator and content |
| --- | --- |
| pp.164–165 | §3: dataflow domains and recursive equation systems. Its finite-iteration discussion uses a finite-chain condition and monotone functions. |
| pp.165–166 | §4: cache capacity, line size, associativity and selected LRU replacement. |
| p.166 | §5, Definitions 1 and 2: concrete set state and concrete cache state. |
| p.167 | Definitions 3 and 4: concrete set/cache update. §5.1 is control-flow representation. |
| p.168 | **§5.2, Definitions 5 and 6:** abstract set state and abstract cache state. The abstract set maps each cache position to a set of memory blocks. |
| p.169 | Definition 7 gives the join-function signature. **§5.3** gives must semantics by residency and upper relative-age bounds, its concretization, and its abstract set update. |
| p.170 | §5.3: must join retains blocks common to both operands and assigns the larger incoming age. It then lifts the set operation to the full cache. |
| p.172 | §5.5: termination uses finitely many sets, lines and program memory blocks; this is a profile-dependent finiteness argument. |

**Source-box wording:** “The must-cache terminology and interpretation by residency and upper-age information follow Ferdinand et al. [§5.2, Definitions 5–6, p.168; §5.3, pp.169–170]. We use zero-based ages and the explicit semantic completion defined here. The conservative access operation has its own containment proof; the sharper published update is not being imported.”

The paper has **four authors**. In prose use “Ferdinand et al.” for this reference; “Ferdinand and Wilhelm” denotes a different author list and should not be used as the name of this paper.

### Adaptation boundaries

The published must update uses the known age of an accessed resident to avoid aging some older blocks. A rule which increments every other retained promise is conservative but different. The note correctly needs a standalone containment proof for that rule; the source citation only establishes the provenance of must residency/age terminology and the common-block maximum-age join.

The source uses one-based positions and a set-indexed cache. The note uses zero-based ages and one explicitly specified concrete universe of finite distinct-address sequences. The indexing change and admitted cache profile must be stated rather than hidden behind the citation.

The article's must interpretation does **not** justify ordering age-slot sets by pointwise subset: moving a common block to an older upper bound changes its slot. The current note instead gives an explicit promise-information order and separately defines semantic inclusion. This is the appropriate correction of the historical thesis's ambiguous order.

No theorem number is needed: the imported material is in definitions and the unnumbered §5.3 construction, so the framed citation should name those exact locators rather than inventing a theorem.

## Pipeline source

Jörn Schneider and Christian Ferdinand, **“Pipeline Behavior Prediction for Superscalar Processors by Abstract Interpretation,”** *Proceedings of LCTES '99*, pp.35–44, 1999.

Original PDF: <https://www.scarpaz.com/2100-papers/p35-schneider.pdf>.

Local copy: `fixpoint-note/research/schneider-ferdinand-1999.pdf`.

Visually inspected printed p.38 (fourth PDF page), rendered as `fixpoint-note/research/schneider-ferdinand-1999-p38.png`. This scan is image-based, so ordinary `pdftotext` does not provide usable text. The web PDF extraction and visual rendering agree on the following definitions.

| Printed location | Exact locator and content |
| --- | --- |
| p.37 | §4.1, Definitions 4.1–4.3: resource association, association sequence, and resource demand/allocation sequence. |
| p.38, left column | Definition 4.4: concrete pipeline state, combining resource-allocation sequences and special-resource state. |
| p.38, left column | Definitions 4.5–4.7: update, cycles, and pipeline-emptying functions. These are not imported by a citation to the powerset construction. |
| p.38, right column | **§4.3, Definition 4.8:** an abstract pipeline state is a subset of the concrete state universe; the abstract domain is its powerset. The following paragraph lifts the concrete update by direct image. |
| p.38, right column | **Definition 4.9:** pipeline join is union. |
| pp.38–39 | §4.4: recursive equations over control-flow locations and their solution. |
| p.38, footnote 1 | Finiteness of the concrete pipeline-state universe assumes bounded allocation-sequence length, bounded repetitions of pipeline stages, and finite sets of resource states. |
| p.38, footnote 2 | The abstract and collecting domains coincide, but the analysis may still include states from infeasible paths. |

**Source-box wording:** “The collecting treatment follows Schneider and Ferdinand [§4.3, Definitions 4.8–4.9, p.38]: an abstract pipeline state contains alternatives, and the collecting join retains their union. Here each row has its own joint value/cache/pipeline meaning, so this note defines and proves the additional row abstraction and completion. No finiteness or bounded-response premise follows from the citation.”

### Adaptation boundaries

The cited paper supports the powerset-and-union design, not an unproved ordering of hybrid records by elapsed cost. Its concrete states already include resource information; the current note must explain which of its own row components are exact, which contain abstract values, and how they jointly describe concrete snapshots.

The note's universe may contain unbounded clocks or service states. The published paper's footnote cannot be used to infer a finite state universe in that setting. The semantic powerset construction remains available for infinite universes; finite representation, algorithm termination and preservation of unbounded alternatives require their own hypotheses.

The paper's update and cycle functions describe advancing until another instruction can enter. Merely citing their signatures does not establish termination of an analogous repeated-step operation in the current model. Likewise, the emptying function does not supply an unconditional bound on a current service response. The note should import the collecting construction only, and keep operational progress/completion assumptions explicit elsewhere.

## Relation to the historical thesis

The thesis historical domain report is `fixpoint-note/research/thesis-domains.md`. Its central locators are §6.3 p.77 for the outer value/cache/pipeline product, §6.8.1 p.128 Eq.(6.29) for joint hybrid pipeline rows with buffered resources, and Fig.6.1 p.74 for the certifying-analysis architecture. These motivate the project-facing organization; the published cache/pipeline sources provide the formal lineage of the specific constructions cited above.

Neither this bibliography check nor the historical diagrams prove current abstract-transformer soundness, domain completeness, frontend correctness, coverage of admitted machine transitions, or any traversal/time bound. Those obligations belong to the note's own definitions and proofs and to the explicitly identified imported project premises.

## Completion source and independent mathematical audit

Patrick Cousot and Radhia Cousot, **“Abstract Interpretation Frameworks,”** *Journal of Logic and Computation* **2**(4):511–547, August 1992. DOI: `10.1093/logcom/2.4.511`. Metadata confirmed against the publisher record <https://academic.oup.com/logcom/article-abstract/2/4/511/927832> and the author's bibliography <https://cs.nyu.edu/~pcousot/COUSOTpapers/JLC92.shtml>.

The existing local author PDF `research/cousot-cousot-jlc-1992.pdf` was inspected. The Introduction, printed p.512 (PDF page2), explicitly relates Galois connections to closure operators and Moore families. **Example6.6**, conjunctive completion, is on printed **p.524** (PDF14); **Example6.7**, disjunctive completion, is on printed **p.525** (PDF15). Both pages were visually checked; renders are `research/jlc-domain-14.png` and `research/jlc-domain-15.png`. The manuscript's framed paragraph accurately cites these as conceptual precedents and proves its own semantic closure instead of identifying finite row lists with the source's abstract antichain constructions.

Independent audit of `source/domain-foundations.tex`, `source/domains.tex`, and `source/domains-pipeline.tex` found the following arguments mathematically sound as stated:

- The intersection-of-containing-basis-meanings closure is extensive, monotone and idempotent, including the empty-intersection convention. Its fixed sets form a complete lattice and a Galois insertion.
- A basis of finite unions makes concatenation the exact semantic join of encoded families; this does not assert that all completed-domain elements have finite encodings.
- Sufficient componentwise comparisons imply joint row inclusion. The distinction between raw-cache containment and the exact well-formed cache universe is explicit.
- Conjoining shared-register coherence preserves inclusion; applying the same freshness predicate and concrete normalization on both sides also preserves inclusion.
- The cache hit/miss example retains both possible phases. It supplies an invariant example independent of traversal counting, and does not prune by local elapsed cost.

One bridge clarification was recommended: a sound partial successor generator on finite rows does not alone provide the total monotone domain endomap required by the generic calculation theorems. The semantic best transformer supplies a monotone specification when the concrete collecting transformer is monotone, but it need not be executable. The chosen calculation operator must separately meet the later theorem's hypotheses; validation needs its stated row-coverage contracts. This is a manuscript precision improvement, not a demonstrated implementation defect.

## Retrieval identifiers for root verification

The original cache article text and exact page boundaries were inspected in search-service results `turn370460732view0`, `turn745835752view0`, `turn745835752view1`, and `turn213051683view0`. The original pipeline PDF was inspected in `turn370460732view1`, `turn745835752view2`, and `turn745835752view3`, then checked visually in the downloaded scan. Root should independently open the original URLs before using web citation tokens in a final response.
