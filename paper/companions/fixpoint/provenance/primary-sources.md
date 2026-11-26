# Verified primary-source locators for the fixpoint note

Checked 19 November 2026. Sources below are author/institution-hosted original texts. Numbering was checked in extracted page-indexed text and key displays were inspected in rendered pages. This is a research aid, not an implementation review. Consensus was not used in this subtask.

## 1. Cousot and Cousot, POPL 1977

**Citation.** Patrick Cousot and Radhia Cousot, “Abstract interpretation: a unified lattice model for static analysis of programs by construction or approximation of fixpoints,” Fourth ACM POPL, 1977, pp. 238–252. DOI: 10.1145/512950.512973.

**Primary text:** https://www.di.ens.fr/~cousot/publications.www/CousotCousot-POPL-77-ACM-p238--252-1977.pdf

**Local evidence:** `cousot-cousot-1977.pdf`; `cousot-cousot-1977-ocr.txt`; `cousot1977-rendered/page-06.png`, `page-10.png`, `page-16.png`. Physical page 1 is the proceedings cover; physical page 2 is printed 238.

| Locator | Verified scope |
|---|---|
| §5.1, pp. 240–241 | Pointwise context vectors, monotone local/global transformers, extreme solutions. |
| §6, conditions 6.1–6.5, p. 242 | Monotone abstraction/concretization with **α γ = id**, **id ≤ γ α**, and local simulation. This is an insertion profile, stronger than a general connection. |
| Appendix §12, L1/L3, p. 251 | Complete-lattice fixpoints and induction by upper inductive bounds. |
| Appendix §12, T2, p. 252 | Concrete least fixpoint is covered by concretization of the abstract least fixpoint under H1, H̄1, H2, H3. |
| Appendix §12, L4, p. 252 | Continuous-map Kleene construction. |
| §8.1–8.2, p. 244 | Correctness hypotheses and termination of iteration are separate. |
| §9.1.3, p. 246 | Widening coverage, stabilization condition and widening arcs meeting every dependency cycle. |
| §10, p. 250 | Checking a supplied solution and finding/approximating one are distinct tasks. |

The simulation diagram in §6, p. 242 is suitable for an **original redraw**, with attribution and renamed notation. The author's landing page mistakenly says “Sixth Annual” in one place; the cover confirms **Fourth**.

## 2. Cousot and Cousot, PLILP 1992

**Citation.** “Comparing the Galois Connection and Widening/Narrowing Approaches to Abstract Interpretation,” PLILP 1992, LNCS 631, bibliographic pp. 269–295.

**Primary text:** https://www.di.ens.fr/~cousot/publications.www/CousotCousot-PLILP-92-LNCS-n631-p269--295-1992.pdf

**Local evidence:** `cousot-cousot-plilp-1992.pdf`, corresponding `.txt`, rendered `...-page-03.png`, `...-page-07.png`, `...-page-28.png`.

**Version caution:** this author reprint has 29 physical pages; page 28 is visibly numbered **296**, despite the bibliographic range ending 295. Cite Appendix propositions using the **author-reprint PDF page** when necessary.

| Exact locator | Content/limitation |
|---|---|
| Definition 4, Eq. (2), p. 271 / PDF 3 | α(c) ⊑ a iff c ⊑ γ(a). |
| Example 5, Eq. (3), p. 271 | Interval ordering, concretization and hull abstraction. |
| §3, Eqs. (4)–(5), p. 272 | Functional abstraction α ∘ F ∘ γ and pointwise ordering. |
| §4, Eqs. (6)–(9), p. 275 / PDF 7 | Binary widening covers both arguments; increasing-chain stabilization; guarded iteration. |
| Eqs. (10)–(12), p. 275 | Narrowing sandwich and descending iteration. |
| Appendix Proposition 23, PDF 26–27 | Kleene theorem assumes continuity. |
| Propositions 24, 26, PDF 27 | Adjunction's unit/counit; equivalent transformer soundness inequalities under monotonicity. |
| Proposition 32, PDF 28 | Calls **F(A) ⊑ A** a “postfixpoint”; bounds the least fixpoint. |
| Propositions 33–34, PDF 28 | Widening/narrowing conclusions; stated with cpo/continuity hypotheses. |

Example 1, p. 270 observes **loop-body entry**, not the full loop head including exit. Its values {1,…,100} must retain that observation point.

## 3. Cousot and Cousot, JLC 1992

**Citation.** “Abstract Interpretation Frameworks,” Journal of Logic and Computation 2(4), 1992, pp. 511–547.

**Primary text:** https://www.di.ens.fr/~cousot/COUSOTpapers/publications.www/CousotCousot-JLC-n2--3-p103--179-1992.pdf

**Local evidence:** `cousot-cousot-jlc-1992.pdf`, corresponding `.txt`. The filename is misleading; the article and final reprint note identify 2(4), 511–547.

| Locator | Verified scope |
|---|---|
| Example 4.6, Eq. (4.12), p. 518 / PDF 8 | General Galois adjunction. |
| Eqs. (4.14)–(4.17), p. 519 / PDF 9 | Best-representation characterizations and functional lifting. |
| Proposition 6.12, p. 530 / PDF 20 | Monotone semantic approximation via **transfinite** iterations. |
| Proposition 6.14, p. 531 / PDF 21 | A broad widening framework **assumes convergence** of the two iterations. It is not itself a finite termination theorem. |

For the compact note, PLILP 1992 is the cleaner source for binary widening. Do not attribute finite iteration to Proposition 6.14 without its additional convergence hypotheses.

## 4. Albert et al., reduced ACC, ICLP 2006

**Citation.** Elvira Albert, Puri Arenas, Germán Puebla and Manuel Hermenegildo, “Reduced Certificates for Abstraction-Carrying Code,” ICLP 2006, LNCS 4079, pp. 163–178.

**Primary text:** https://cliplab.org/papers/ai-safety-reduced-iclp06.pdf

**Local evidence:** `albert-reduced-2006.pdf`, corresponding `.txt`, rendered pages 12–14. Use physical PDF pages; this author copy does not display the proceedings pagination.

| Locator | Verified scope |
|---|---|
| §5, Definition 8, PDF p. 12 | Checker derived from the reduced analyzer; receives certificate, can report Error, changes answer insertion. |
| Algorithm 3, PDF p. 13 | Tests computed answers against supplied ones, rejects recomputation, **reconstructs and updates** a full answer table. |
| Theorem 1, PDF p. 13 | Correctness is stated with FCert and RCert produced by specified certifiers. |
| Theorem 2, PDF pp. 13–14 | Completeness requires producer's reduced certificate to contain the entries needed by the consumer strategy. |

Thus this is relevant precedent for reducing checking work, not the identical theorem for an **arbitrary, immutable total map of program annotations**. A different traversal strategy may reject an otherwise valid reduced certificate. The full-certificate case is complete across the paper's strategies. Its experiments do not establish performance for the new WCET checker.

The 2005 UPM technical report, 2006 ICLP paper and later journal article are different versions; theorem locators must name the version actually inspected.

## 5. Albert, Puebla and Hermenegildo, full ACC journal version

**Citation.** “Abstraction-Carrying Code: a Model for Mobile Code Safety,” New Generation Computing 26(2), 2008, pp. 171–204. Author bibliographic confirmation: https://costa.fdi.ucm.es/~elvira/publications.php .

**Primary author preprint:** https://cliplab.org/papers/ai-safety-journal.pdf

**Local evidence:** `albert-acc-journal.pdf`, corresponding `.txt`, `albert-acc-journal-page-18.png`, `...-page-19.png`. This preprint has 30 numbered pages; its exact locators below are **not asserted to match final journal pagination**.

| Locator | Verified scope |
|---|---|
| §7.1, pp. 17–18 | Fixed-point checking is distinguished from repeated analysis. |
| §7.2, Definition 7.1, p. 18 | Checker receives an answer table; a separate local answer table starts empty. |
| §7.2, Theorem 7.2, p. 18 | Terminates; if it returns Valid, the certificate is an abstraction of the program/calling patterns. |
| Figure 5, p. 19 | Full certificate is read while a local table is constructed; computed answers are checked by join equality. |

This is a closer precedent for full-certificate validation than the reduced-certificate theorem. The checker still reconstructs an analysis graph; its conclusion should not be relabelled as the exact theorem for the note's different CFG/annotation checker. The new note should prove its own arbitrary-candidate theorem.

## 6. Recommended notation and claim boundaries (new note's own formulation)

These choices are mathematically compatible with the primary spine above. They are **adaptations**, not verbatim historical statements.

- Use a concrete poset/lattice C and abstract domain A; use ⊑C and ⊑A when ambiguity matters. With C = ℘(Σ), its order is subset inclusion. Smaller elements are more precise.
- Write α : C → A and γ : A → C. State the adjunction explicitly. Do not assume α γ = id unless a Galois **insertion** is intended.
- Reserve F for a concrete semantic transformer, F♯ for the implemented abstract transformer, and Fbest = α F γ for the best abstract transformer. A connection supplies best **representations**; it does not by itself prove the implementation equals Fbest or is sound.
- State transformer soundness as F γ ⊑ γ F♯. Under the stated monotonicity and adjunction this is equivalent to α F γ ⊑ F♯ and α F ⊑ F♯ α. Prove any equivalence used locally rather than silently importing stronger source assumptions.
- Use “inductive upper bound” and display F♯(a) ⊑ a. If also using “postfixpoint,” define the orientation once; conventions differ. A successful validator need not establish equality or leastness.
- A complete lattice plus monotonicity is enough for a least fixpoint and induction. The ω-Kleene formula additionally needs suitable continuity (or a separate argument for the concrete transformer). Finite termination needs a finite-chain argument, widening condition or other explicit algorithmic progress argument.
- For widening, both coverage and a finite stabilization property are required. If adopting a stronger modern stabilization definition than the 1992 wording, label it as the note's definition and prove the chosen iteration terminates. Do not require widening to be monotone, associative or commutative unless actually used.
- A one-pass validator may read a frozen candidate and evaluate every initial, edge/block and successor-coverage obligation once. “One pass” describes an enumeration of obligations, not one execution of each instruction, constant running time, or recovery of omitted obligations for free.
- Graph deletion requires an independently justified removal/coverage condition. ACC's reduced-certificate theorem is not such a condition. Keeping an unreachable-source obligation can be vacuous semantically; operationally skipping it still needs an argument that no reachable behavior is lost.
- Fixpoint calculation terminates when the analysis stabilizes. This does not bound loop traversals, establish program termination, or imply finite WCET. Keep progress/count certificates separate.

## 7. Framed source/adaptation paragraphs to use in the manuscript

**Connection and soundness.** “The abstraction/concretization convention follows Definition 4 and Eq. (2) of Cousot and Cousot, *Comparing the Galois Connection and Widening/Narrowing Approaches to Abstract Interpretation* (1992). We rename their domains C and A and prove the needed consequences below. Transformer soundness follows the inequality convention of their Proposition 26; it is a separate assumption on F♯.”

**Calculation.** “The upward and downward calculations adapt §4, Eqs. (6)–(12), and Appendix Propositions 33–34 of the same author reprint. The present hypotheses and iteration are stated explicitly; the proofs below establish the conclusions for this formulation.”

**Validation.** “The separation between deriving an abstraction and validating a certificate is related to Albert, Puebla and Hermenegildo, *Abstraction-Carrying Code: a Model for Mobile Code Safety*, author preprint §7.2, Definition 7.1 and Theorem 7.2. Our checker is defined independently: it checks a fixed candidate against all program-derived obligations. The reduced-certificate reconstruction and completeness results of Albert et al. (2006), Theorems 1–2, are not imported.”

Use theorem names accurately: Definition 4 is not “Theorem 4,” and Proposition 26 is not “Theorem 26.”
