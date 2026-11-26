# Thesis background for the fixpoint note

## Authority and citation

**Vítor Rodrigues. _Semantics-based Program Verification: an Abstract Interpretation Approach_. Doctoral thesis, Faculty of Sciences, University of Porto, Joint Doctoral Program in Computer Science of the Universities of Minho, Aveiro and Porto, December 2012.** The identity and date are on physical PDF pages 1–2.

Authoritative source:

`/workspace/scratch/159b04f9a737/revision-2026-11-19/wcetac-review/paper/thesis-tex-project/source/original.pdf`

This PDF has 195 physical pages. In the body pages inspected below, the printed page number equals the one-based physical PDF page number. All page references below use that numbering, **not the reconstructed PDF's pagination**. Text was checked against the original PDF; mathematical pages 23, 34, 37, 38 and 154 were also visually inspected.

The project README identifies the TeX project as a PDF-derived reconstruction, not the original author's TeX. Its prose is searchable, but many equations are vector excerpts rather than semantic TeX. Original historical claims were preserved, rather than silently repaired. Therefore use the original PDF as authority and the reconstruction only as a locator aid.

## Philosophy worth preserving

The strongest continuity is a **calculational, compositional analysis with independent consumer validation**. The abstract (PDF p. 5), Chapter 2's introduction (pp. 19–20), and §3.7 (p. 38) move from concrete meanings to abstract domains and sound transformers, then to a program's system of semantic equations. Chapter 5 describes their solution by structured, fair iteration. Chapter 7 separates the producer's search from the consumer's checking.

In particular, **§7.2.5, p. 154 expressly distinguishes searching for a least fixed point on the supplier side from verifying that the supplied certificate is one post-fixed point on the consumer side**. This supports retaining the user's exact headings **fixpoint calculation** and **fixpoint validation**, with a clear mathematical definition of what validation accepts. It does not support requiring the consumer to establish leastness, reproduce the producer's iteration history, or infer execution counts from that history.

The cleanest calculational foundation is **§3.7, p. 38**: choose a Galois connection, calculate the best sound abstract transformer `α ∘ F ∘ γ`, and use an executable overapproximation `F♯` satisfying `α ∘ F ∘ γ ⊑ F♯`. Derive a concrete invariant from a closed abstract candidate. Present calculations as ordinary equations and inequalities with reasons, followed by a short mathematical algorithm description; neither Haskell nor proof-assistant syntax is needed to preserve this philosophy.

The producer/consumer context occurs in §1.1, pp. 13–14, Chapter 7's introduction, pp. 140–141, and §7.2.1, pp. 146–147. The consumer defensively regenerates program-derived checking obligations. §7.2.2, p. 147 separates invariant checking from LP certificate checking. The new note can preserve this separation while giving its own explicit full-coverage validation theorem.

## Definitions, notation and precise locators

| Topic | Original thesis locator | What can be reused, with explicit current definitions |
|---|---|---|
| Partial order and lattices | §2.1, pp. 20–22 | `⊑`, `⊥`, `⊤`, binary/arbitrary joins and meets, pointwise function order, monotonicity, continuity, ascending-chain condition. Define only what the current theorem uses. |
| Fixpoints | §2.2, p. 22 | `F(x)=x`, `lfp F`, `gfp F`, iterates `Fⁿ`, leastness. The thesis calls `F(x)⊑x` a **post-fixpoint**. State the inequality prominently because terminology is not universal across order theory. |
| Tarski / Kleene separation | §2.2, pp. 22–24, Eq. (2.1) and Eq. (2.2) on p. 23 | Monotonicity and completeness for order-theoretic existence; continuity for an ω-chain formula; separate finite-stabilization assumptions for an algorithm. Do not import the erroneous finite-chain sentence discussed below. |
| Set abstraction | §3.1, pp. 28–29, Eqs. (3.1)–(3.5) | `α:℘(S)→A`, `γ:A→℘(S)`, `α(X)⊑a ⇔ X⊆γ(a)`, unit and counit inequalities. |
| Labelled invariant map | §3.2, pp. 29–30, Eqs. (3.8)–(3.12) | An abstract value per program label and a global update functional. Prefer a plain total map `I:N→A`, with pointwise order, in the new note. |
| General Galois connection | §3.4, p. 34, Eq. (3.17) | `α(c)⊑A a ⇔ c⊑C γ(a)`. The thesis uses `P♮`, `P♯`, `⊑♮`, `⊑♯`; current `C,A` notation is a legitimate explicitly stated simplification. |
| Adjunction consequences | §3.4, pp. 34–36, Eqs. (3.18)–(3.21) | `id⊑γα`, `αγ⊑id`, monotonicity, `γαγ=γ`, `αγα=α`. No Galois insertion or `αγ=id` follows without additional hypotheses. |
| Representation map | §3.4, p. 36, Eqs. (3.22)–(3.24) | `β:S→A`, `α(X)=⨆{β(x):x∈X}`, `γ(a)={x:β(x)⊑a}`. Include only if the new note actually uses representation maps; otherwise do not enlarge the common notation unnecessarily. |
| Abstract transformer calculation | §3.5, p. 37, Eq. (3.25), first soundness paragraph | Pointwise `αFγ⊑F♯`, equivalently `Fγ⊑γF♯` under the stated adjunction and monotonicity. The paragraph's later “reciprocally” direction is not a safe foundation; see below. |
| Sound fixpoint approximation | §3.7, p. 38 | The safe inequality/closure argument. In particular, `F♯(a)⊑a` and local soundness imply `F(γa)⊑γa`; then fixpoint induction gives `lfp F⊑γa` when `F` includes initial states. |
| Program equations | §5.1, p. 44, Eq. (5.1) | A finite system `X_i=F_i(X₁,…,X_n)` and product-domain ordering. |
| Local calculation updates | §5.1, p. 53, Eq. (5.14) | `σ_j^{k+1}=σ_j^k ⊔ f_(i,j)(σ_i^k)`. State fairness and convergence premises separately. |
| Structured iteration | §5.1, pp. 46–55, Eqs. (5.13)–(5.18) | Weak topological orders and loop nesting explain an implementation strategy, not a necessary premise of certificate validity. |
| Consumer objective | §7.2.5, p. 154 | Check that the received candidate is a post-fixpoint. The inequality comparison need not establish equality or leastness. |

### Notation choices to make explicit in the note

Use `S` for concrete states, `N` for a finite set of program nodes, `E⊆N×N` (or a finite indexed edge set supporting parallel edges) for program-derived transitions, `A` for the abstract domain, `I:N→A` for the certificate, `α,γ` for the Galois connection, and `f_e♯` for the edge transformer. This retains the thesis's mathematical structure without its overloaded `Σ`, `P`, `F`, and sharp/natural superscripts.

The conventional adjunction orientation for `α(c)⊑a ⇔ c⊑γ(a)` is **α left/lower adjoint, γ right/upper adjoint**. Thesis p. 36 calls α upper and γ lower in its pair-algebra passage. Do not inherit those names mechanically; use the convention established by the independently checked primary literature, or simply say abstraction and concretization.

Define the accepted object as an **inductive invariant / post-fixpoint**, displaying its inclusion and closure inequalities. Keep the document and section titles “fixpoint calculation” and “fixpoint validation”. These titles describe the established analysis tasks without requiring the validator to prove exact equality.

## Historical claims not to import

These are specific limitations of the historical exposition. They are not findings about the new implementation or current formal proofs.

1. **Finite stabilization from Kleene continuity.** In §2.2, p. 23, immediately above Fig. 2.1, the thesis states that “infinite strictly increasing chains are forbidden” in the preceding Kleene setting. Continuity does not imply this. A Kleene sequence may increase strictly forever while its supremum is the least fixpoint. Separate mathematical existence and limit characterization from finite termination by ACC, finite height, or a properly stated widening guarantee.

2. **Soundness promoted to equality/completeness.** §3.6, pp. 37–38 tries to prove `F♯ⁿ(⊥♯)=α(Fⁿ(⊥))`; p. 38's induction invokes extensivity of `γα` to infer `αF=F♯α`. Extensivity alone gives no such equality. Furthermore, the later “reciprocally” paragraph of §3.5, p. 37 displays an abstraction-direction inequality that is not a consequence of ordinary soundness. Use §3.7's overapproximation argument instead. Exact commuting or least-fixpoint equality needs an appropriate completeness hypothesis and should not be claimed by the generic note.

3. **Traversal counts from stabilization.** §6.1, p. 73 identifies LP capacities with bounds on fixpoint iterations. §6.4, p. 81 describes program-flow extraction as recording iteration counts on graph edges until value stabilization. §6.4.1, p. 83 says loop bounds correspond to recursive calls until stabilization; p. 85 explicitly takes the last such iteration as an upper loop bound. These passages do not establish that algorithmic update counts bound concrete traversals. An invariant may stabilize for a nonterminating loop or after very few updates for an arbitrarily long terminating loop. The new fixpoint note must not derive count/progress/termination facts from stabilization. Any use of counts must cite separate execution-sensitive evidence and its own theorem.

4. **Deleting loop structure to obtain one pass.** §7.1, p. 144 defines `linearize (Unroll (Leaf r) graph) = Empty`; p. 145 and Fig. 7.1 explain its reduced graph. A modern full-obligation checker should not inherit this deletion merely because the thesis's iteration strategy revisits a loop head. Check every required program-derived transition, including backedges and any block-boundary obligations. A reduction is admissible only with a separate obligation-preservation theorem. This is a claim-scope point, not a request to broaden the current model.

5. **Leastness as a consumer result.** §7.2.5, p. 154 actually distinguishes supplier leastness from consumer post-fixpoint validity. Preserve that correct distinction. If calculation uses widening, even the producer generally supplies a sound post-fixpoint rather than the least solution of the original abstract equations.

6. **Old performance and prototype evidence.** Chapter 7's compression and timing data (e.g. pp. 145, 154–155) concern its historical prototype and graph strategy. They do not establish correctness, asymptotic complexity, or a universal speed advantage of the new checker. A “one-pass” theorem should count each finite obligation once while acknowledging the cost and termination requirements of domain operations.

7. **No new theorem is proved by historical citation.** Reusing the thesis's notation and philosophy does not validate the new source frontend, local transfer functions, block-summary correspondence, initial inclusion, count certificates, timing/service model or LP layer. State the exact imported premises at the boundary of the note.

## Figures that would help this independent reviewer

### 1. Galois connection and sound-transformer comparison

**Provenance:** thesis Fig. 3.1, p. 34 (“Galois connection commutative diagram”) and Fig. 3.2, p. 37 (“Commutative diagram of an higher-order Galois connection”). Vector crops:

`paper/thesis-tex-project/assets/figures/figure-3-1.pdf`

`paper/thesis-tex-project/assets/figures/figure-3-2.pdf`

Redraw a compact two-level diagram with `C` and `A`, `α,γ`, concrete `F`, abstract `F♯`, and the displayed soundness inequality `Fγ⊑γF♯`. Call it a **soundness diagram**, not an equality-commuting square. Caption it “Adapted from Rodrigues (2012), Figs. 3.1–3.2; notation and soundness inequality made explicit.” This directly preserves the thesis's useful visual vocabulary while avoiding the later completeness overclaim.

### 2. Calculation and validation in the order

**Provenance:** thesis Fig. 2.1, p. 23 (“Fixpoint positions in a complete lattice”), vector crop `paper/thesis-tex-project/assets/figures/figure-2-1.pdf`.

A new schematic can show an ascending calculation sequence from bottom, the least fixpoint when the theorem's hypotheses apply, and an accepted candidate `a` satisfying `F♯a⊑a`. Explain that validation establishes inductiveness; it does not identify the candidate with the least fixpoint. Avoid visually suggesting all chains terminate, that every abstract domain is totally ordered, or that widening follows exact Kleene iteration. A finite small lattice with explicit order edges may be clearer than the historical overlapping-region drawing.

### 3. One annotated CFG, two uses

**Provenance:** Chapter 5's graph representations, especially Fig. 5.3, p. 52, and local update Eq. (5.14), p. 53. Vector crop `paper/thesis-tex-project/assets/figures/figure-5-3.pdf`.

Use a fresh small loop graph with a branch and backedge. Label its nodes by certificate values. On the calculation side, show updates; on the validation side, show fixed annotations and a check on every edge, including the backedge. If blocks are the actual program units, put the sequence of local transfers inside the block and show its summary composition. Caption the diagram as a new illustration following the thesis's labelled-equation presentation, not as an unchanged copy. **Do not use Fig. 7.1's deleted-loop graph as the new validator architecture.**

Only one or two of these figures may be necessary. The adjunction/soundness diagram and annotated loop are the most useful pair for a standalone review.

## Recommended framing of reuse

In the related-work/background section, provide a visibly framed paragraph stating that the note follows Rodrigues (2012), §3.7 and §7.2.5, in separating calculated abstract approximations from independent post-fixpoint validation, while giving self-contained definitions and proofs under explicitly listed hypotheses. Cite the established primary theorem sources for the Galois-connection/fixpoint results; the thesis locators establish project continuity, not priority or completeness of the new result.

When a theorem or definition is genuinely reused, identify its exact external number and source only after that locator has been verified by the separate literature check. Do not invent a “Theorem x” locator for the thesis: most of the relevant thesis statements are numbered equations and prose, not numbered theorems.
