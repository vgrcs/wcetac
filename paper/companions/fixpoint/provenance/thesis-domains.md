# Thesis abstract domains: background for the corrected fixpoint note

Checked 19 November 2026 against the supplied original PDF. This is a historical-source report, not a claim that the current implementation uses the thesis's exact domains or satisfies its historical proof claims.

## Authority and scope

Vítor Rodrigues, *Semantics-based Program Verification: an Abstract Interpretation Approach*, doctoral thesis, University of Porto, December 2012.

Authoritative PDF:

`revision-2026-11-19/wcetac-review/paper/thesis-tex-project/source/original.pdf`

The printed body page numbers cited below equal the one-based physical PDF pages. The restored Chapter 6 TeX is useful for searching, but many original formulas are reconstructed vector fragments; the original PDF governs formula interpretation.

The user's concern is justified. The current note contains a generic complete lattice `A` and an integer-interval example, but it does not make the project's actual value, cache and pipeline representations visible. The thesis is explicit that fixpoint analysis has broader scope than loop-bound inference. Chapter 6, p. 72 describes one data-flow analysis that simultaneously computes value, cache and pipeline analysis. Section 6.3.5, p. 80 separately identifies the corresponding domain/transformer pairs. Program-flow/count extraction is an additional component, with historical claims that should not be imported into the corrected note.

## 1. Composite state and analysis architecture

### Exact historical locators

- **Chapter 6 introduction, p. 72:** combined value, cache and pipeline analysis; values and caches are presented through calculational abstraction, while pipeline semantics is described more cautiously as semi-formal.
- **Figure 6.1, p. 74:** overview of the certifying platform; value and cache analyses feed pipeline analysis, followed by static analysis and LP. This is useful architectural provenance, but its program-flow path is not a current proof of count inference.
- **Section 6.3, p. 77:** composite CPU domain
  \[
  \mathbb C=R^\sharp\times D^\sharp\times M^\sharp\times C^\sharp\times P^\sharp.
  \]
  The factors are registers, data memory, instruction memory, instruction cache, and pipeline. The historical implementation combines the two instruction-memory factors into `I#`.
- **Section 6.3.4, pp. 79–80:** `P#` is a collection of hybrid pipeline states. Each hybrid state retains local/buffered versions of the resource abstractions, permitting resource states to evolve with pipeline stages.
- **Section 6.3.5, p. 80:** value analysis uses `(R# × D#, F_V#)`, cache analysis uses `(C#, F_C#)`, and pipeline analysis uses `(P#, F_P#)`. The pipeline transformer invokes the resource transformers and later reconciles local buffered resource state with the outer CPU state.
- **Section 6.8.2, p. 139:** `dataFlow` first places outer abstract resources into hybrid-state buffers, applies pipeline transformation, then updates the outer CPU representation.

### Presentation implication

The note should visibly define the selected value, cache and pipeline state abstractions before applying the generic fixpoint theorem. The useful continuity is *an invariant over the analysis state used by the block semantics*, rather than merely a scalar interval describing a loop counter.

The historical product formula is a blueprint, not authority for an independent Cartesian product in the current implementation. If the current formal model keeps cache/pipeline correlations inside collecting atoms, the mathematical domain must preserve that structure. Similarly, a consistency predicate relating outer architectural values and buffered/represented core values must be made explicit if the implementation requires one.

## 2. Value and register domains

| Topic | Exact thesis locator | Reusable mathematical content |
|---|---|---|
| Register environment | §6.3.1, p. 78; §6.6.2, p. 97 | Concrete register map `R = N -> W`; abstract register map to abstract values. |
| Data memory | §6.3.2, p. 78; §6.6.2, p. 97 | Concrete map `D = A -> W`; pointwise abstract map for tracked memory values. Only use the actual current admitted memory/address profile. |
| Interval lattice | §6.6.3, p. 98, Eqs. (6.8)–(6.9) | Interval hull join; intersection meet, with empty intersection represented by bottom. |
| Interval adjunction | §6.6.3, p. 100, Eqs. (6.10)–(6.12) | Hull abstraction of concrete word sets and set-of-values concretization. |
| Nonrelational environment abstraction | §6.6.3, p. 100, Eq. (6.13) | Project a set of concrete register maps to one set of possible values per register. |
| Pointwise codomain lift | §6.6.3, p. 101, Eq. (6.14) | Apply interval abstraction/concretization separately to each register's value set. |
| Composed register connection | §6.6.3, p. 101, Eq. (6.15) | The nonrelational interval environment connection, with pointwise order. |

The most useful formulas to adapt, after selecting a precise current word universe `W` and tracked register set `G`, are:

\[
\alpha_R(X)(r)=\alpha_W(\{\rho(r)\mid\rho\in X\}),
\qquad
\gamma_R(a)=\{\rho\mid\forall r\in G:\rho(r)\in\gamma_W(a(r))\}.
\]

The finite map product is a semantic abstract domain with a straightforward adjunction proof. Different syntactic tuples containing bottom components can denote the same empty environment set; an insertion claim needs an appropriate reduction/quotient or canonical bottom. A general connection does not require that stronger representation normalization.

### Historical points requiring correction

1. **Do not transplant the raw `RegVal` datatype as a complete lattice.** On p. 98 the thesis expressly notes that `AbstVal` and `ConcVal` are incomparable and that the mixed datatype is not a lattice. A coalesced sum with shared bottom alone does not create upper bounds for arbitrary cross-summand pairs.
2. **Do not use iteration chronology as semantic order.** On p. 99, `join (ConcVal a) (ConcVal b) = ConcVal b` is motivated by which analysis iteration produced the value. For distinct exact values this is not a join under semantic inclusion. Exact PC/control keys can instead index separate partitions; joining only equal keys requires an explicit rule and coverage proof.
3. **Arithmetic interpretation must be current and exact.** The historical discussion mixes unsigned `Word32`, signed interpretation and infinity notation. The new note should state the selected signed word universe, wrapping behavior and normalized endpoints from the formal implementation, or label an unbounded-integer example as an example only.

These are reasons to adapt the mathematical register connection, not to reproduce the entire historical representation.

## 3. Historical cache domain and why its definitions cannot be copied mechanically

### Locators

- **§6.7.1, p. 122:** the thesis explicitly restricts its cache analysis to the instruction cache, LRU replacement, and must analysis. It does not describe every hardware policy or a universal cache abstraction.
- **§6.7.2, pp. 122–123; Eq. (6.24), p. 123:** concrete cache represented as an ordered sequence of cache lines, most recently used first; an access moves a present block to the front or inserts a missing block and removes the last line.
- **§6.7.3, p. 123:** abstract carrier `C# = L -> 2^M`, with age/line positions and sets of blocks.
- **Eq. (6.25), p. 124:** must join keeps common blocks and places each at the maximum of its two incoming ages.
- **Eq. (6.26), p. 124:** representation map `beta(c)(l_i)={m}` when concrete line `l_i` contains `m`.
- **Eqs. (6.27)–(6.28), p. 124:** abstraction as the abstract join of represented concrete states and concretization as `{c | beta(c) <=# c#}`.
- **§6.7.4, p. 125:** calculational presentation of the cache update.

### Critical qualification

The thesis's p. 124 prose describes the cache order as intuitively induced by pointwise subset inclusion, but Eq. (6.25)'s must-age join is not an upper bound for that order. For example, the ordered states `[a,b]` and `[b,a]` join by placing both common blocks at the older age. Their first-position singleton sets are not subsets of the joined empty first position. The representation/order/join must therefore be reconstructed coherently from the **current formal definitions**, not asserted from this historical paragraph.

Likewise, the all-empty age map is described as bottom on p. 125; in many must-information readings it means no guaranteed cached block rather than no possible concrete cache. Its semantic meaning must come from the selected concretization, not its name.

The useful historical philosophy is: state a concrete cache semantics; choose an explicit information order and representation; prove abstraction and concretization; then derive or soundly approximate access/update. This does not determine which current cache representation to use. The current source audit owns that decision.

## 4. Pipeline collecting domain and resource correlations

### Locators and structure

- **§6.8, p. 126:** historical pipeline profile is five stages, in order, without branch prediction, one instruction per stage. This is a model profile, not a universal CPU claim.
- **§6.8.1, p. 128:** an abstract pipeline state is a set of hybrid pipeline states, `P# = P(P)`, ordered by inclusion with union join and empty bottom.
- **Eq. (6.29), p. 128:**
  \[
  P=Time\times Pc\times Demand\times R'^\sharp\times D'^\sharp
       \times C'^\sharp\times M'^\sharp\times Coord.
  \]
  It retains resource state and pipeline timing/control together in each hybrid element.
- **Eqs. (6.30)–(6.34), p. 129:** `Coord` is a vector of timed tasks; each task includes instruction, stage, next PC, resource demand and buffered resource values. The five stage names are FI, DI, EX, MEM, WB.
- **§6.8.2, p. 130, Eqs. (6.35)–(6.38):** transformations are described at timed-task, hybrid-state and collecting-state levels. The collection transformer maps the appropriate instruction transformation over each possible input state.
- **p. 138:** the thesis explicitly explains why retaining only the locally largest timing value at a merge can be unsound; complete sets of possible final hybrid states must be propagated when different continuations can reverse the cost ordering.

### Required boundaries

1. In a powerset lattice `P(P)`, the top element is `P`, not `2^P` as printed on p. 128. The latter is the carrier, not an element of it.
2. A finite instruction set or finite program alone does not establish finiteness of a hybrid-state space containing clocks, task identities or dynamically generated components. A finite abstract universe, suitable quotient/normalization or another explicit argument is necessary before inferring finite calculation.
3. The p. 130 `Ord (P a)` compares global time and maximum task cycles. This is not automatically a semantic coverage order: two states with equal or ordered costs may have different cache contents, stages, dependencies and future behaviors.
4. The p. 137 use of list prefix/infix/suffix tests is not a complete characterization of mathematical set inclusion. The current checker must use its proved coverage relation.
5. A semantic powerset domain and its finite-list representation are different objects. A finite list can represent one finite element of the powerset, but does not by itself supply a complete lattice implementation or a total abstraction of arbitrary infinite sets.
6. A completion-oriented block transformer must still justify internal instruction observations and completion/progress when those are claimed. Merely defining the result as an iteration until WB does not prove WB is reached.

The current note should expose the joint cache/pipeline representation actually used and its semantic coverage relation. It should not replace that with independent marginal cache and pipeline sets unless correlation loss is expressly justified.

## 5. Figures suitable for adaptation

1. **Figure 6.1, p. 74 — overview of the certifying platform.** Good provenance for a new domain-composition figure. Show values/cache/pipeline participating in the invariant representation. Keep count/progress outside the implication from fixpoint stabilization, and avoid implying that the historical architecture itself proves the current composition.
   - Vector crop: `paper/thesis-tex-project/assets/figures/figure-6-1.pdf`.
   - Inspected render: `fixpoint-note/research/thesis-domain-pages/page-74.png`.
2. **Figure 6.3, p. 78 — Harvard pipeline architecture.** Useful only if explaining why different stage transfers access instruction memory, registers and data memory. It is a hardware flow picture, not a domain lattice or Galois-connection proof.
   - Vector crop: `paper/thesis-tex-project/assets/figures/figure-6-3.pdf`.
3. **Figure 6.12, p. 131 — functional overview of pipeline steps.** Useful as inspiration for instruction-prefix coverage and buffered state evolution. A new small figure showing two retained joint states before and after a block would better serve the present abstract-domain correction.
   - Vector crop: `paper/thesis-tex-project/assets/figures/figure-6-12.pdf`.

A domain picture should show at least one nontrivial abstraction operation. For example, a finite set of two register valuations can be projected to interval ranges, while two joint cache/pipeline alternatives remain separate. That makes the information lost by a value product and the correlation preserved by a collecting representation visible. Use concrete data from the current implemented profile, not invented capacities or unsupported stage behavior.

## 6. Recommended smallest restructuring of the note

Keep the generic fixpoint proofs, but insert an explicitly titled **Abstract domains of the analysis** section before the calculation and validation sections. Its profile table should list each domain's carrier, order, bottom, join, concretization, abstraction (where established), and operations used by blocks.

1. Start from the selected concrete state decomposition.
2. Define the value interval and register environment domains, with the relevant adjunction proofs.
3. Define the actual cache abstraction and its ordering/coverage theorem from current sources.
4. Define the actual pipeline or joint machine-core atom and its collecting/disjunctive representation; state where semantic complete lattices and finite executable evidence differ.
5. Define the combined annotation and any compatibility/coherence predicate linking its components.
6. Show how a block transformer uses these domains and exports all relevant successor alternatives.
7. Instantiate the generic initial-coverage/closure validation theorem for this representation.

This addresses the missing subject matter without turning the note into a loop-bound report. Independent traversal counts can use semantic facts from the invariant, but their correctness does not follow from the number of fixpoint updates.

## 7. Related-work bibliography recovered from the original thesis

These are locators for subsequent primary-source verification, not independent confirmation of every bibliographic field or theorem:

- **Reference [48], original PDF p. 188:** Christian Ferdinand et al., “Cache behavior prediction by abstract interpretation,” *Science of Computer Programming* 35, pp. 163–189, November 1999. The thesis bibliography abbreviates the author list with “et al.”; obtain the full list from the paper itself before citing it.
- **Reference [50], p. 188:** Christian Ferdinand and Reinhard Wilhelm, “On predicting data cache behavior for real-time systems,” LCTES 1998, pp. 16–30, Springer.
- **Reference [122], p. 193:** Jörn Schneider and Christian Ferdinand, “Pipeline behavior prediction for superscalar processors by abstract interpretation,” *SIGPLAN Notices* 34, pp. 35–44, May 1999. Verify the conference/version and issue against the primary paper.
- **Reference [137], p. 194:** Henrik Theiling et al., “Fast and precise WCET prediction by separated cache and path analyses,” *Real-Time Systems* 18(2/3), pp. 157–179, May 2000.
- **Reference [138], p. 195 in the recovered bibliography listing:** Stephan Thesing, *Safe and Precise WCET Determination by Abstract Interpretation of Pipeline Models*, doctoral thesis, Saarland University, July 2004. Check the original item pagination if citing the thesis bibliography itself.

The restored bibliography files are `paper/thesis-tex-project/references.bib` and `references.tex`. Their entries preserve historical text and should not be treated as a clean authoritative BibTeX database.
