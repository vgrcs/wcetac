# Fixpoint calculation and fixpoint validation: formal correspondence and proof plan

Read-only source analysis for the next standalone mathematical note. No formal source was changed and no build or test result was used as mathematical evidence.

Authoritative source root:
/workspace/scratch/159b04f9a737/revision-2026-11-19/wcetac-review/

All source locators below are relative to that root. The scope is the logical architecture and the precise strength of its existing correspondence theorems. Historical papers can supply terminology and provenance; they must not substitute for the local proofs in the note.

## 1. Main conclusion and title terminology

Keep the requested terms **fixpoint calculation** and **fixpoint validation**. Define them immediately:

- Fixpoint calculation constructs a candidate reachability enclosure, using abstract transfer, joining, widening, and a finite analysis-work budget as applicable.
- Fixpoint validation establishes initial inclusion and inductive closure of immutable supplied annotations. The relevant condition is \(F(C)\subseteq C\), where \(F(X)=I\cup\operatorname{Post}(X)\). It does not require \(F(C)=C\), leastness of the annotation, successful convergence of the producer, or any execution-count interpretation of analysis iterations.

There are two distinct leastness statements. Concrete finite reachability is the least fixpoint of \(F\). The abstraction of a given concrete set can be its best representable enclosure under an adjunction. Neither establishes that a successfully produced or accepted finite certificate is the least inductive abstract invariant.

The source already supports a useful standalone proof architecture. The generic mathematical theory can be stated more generally than a particular instruction set, provided its interface assumptions are explicit. The implementation correspondence must remain confined to its actual semantic and admission interfaces.

## 2. Exact generic interface and assumptions

Source: formal/theories/Invariant.v.

Fix an independently supplied program/model parameter \(p\), concrete state set \(S\), initial set \(I_p\subseteq S\), and transition relation \(\to_p\subseteq S\times S\). The certificate does not determine this relation.

Let \(A\) be an annotation type with concretization \(\gamma:A\to\mathcal P(S)\). A complete lattice structure on \(A\) is **not** needed by the generic validator. The finite table is evidence for a predicate, rather than a claimed complete lattice (source lines 115–116).

The interface consists of:

1. An initial annotation \(a_{\mathrm{init}}(p)\).
2. An annotation admission predicate \(\operatorname{adm}(a)\).
3. A Boolean inclusion test \(\operatorname{inc}(a,b)\).
4. A partial successor generator
   \[
   \operatorname{succ}(p,a)\in
   \{\operatorname{unsupported}\}\cup
   \operatorname{List}(A\cup\{\operatorname{infeasible}\}).
   \]

The three semantic premises, exactly matching Invariant.v:124–132, are:

**Initial containment.**
\[
I_p\subseteq\gamma(a_{\mathrm{init}}(p)).
\]

**Sound positive inclusion.**
\[
\operatorname{inc}(a,b)=\mathrm{true}
\quad\Longrightarrow\quad \gamma(a)\subseteq\gamma(b).
\]
Completeness of the executable inclusion test is unnecessary. It may reject semantically valid inclusions.

**Complete containment of represented successors.**
If \(\operatorname{adm}(a)\) holds and successor generation succeeds with list \(O\), then
\[
s\in\gamma(a)\ \land\ s\to_p t
\quad\Longrightarrow\quad
\exists b\in O\cap A:\ t\in\gamma(b).
\]
This quantification over every represented concrete step prevents missing alternatives. The certificate cannot choose a subset of concrete steps by supplying a shorter coverage list.

Important precision: the source comment calls an inner None a proved-infeasible obligation. The generic soundness hypothesis is the global successor-containment statement above; it does not separately index each output slot by a branch relation. If the note wants a theorem that every individually labelled omitted branch is impossible, introduce an explicit branch decomposition and prove that property. It is unnecessary for the generic coverage theorem. A simpler faithful presentation defines an infeasible slot as carrying no output and retains the global no-omission premise.

Unsupported transfer is distinct from successful generation of an empty list. The former is rejected. A successful empty list is sound for a represented annotation only if there is no \(\to_p\)-successor of any represented state; that follows from the successor-containment premise by contradiction. It does not automatically prove the state is an intended program exit.

Exact declarations:

| Declaration | Locator | Role |
|---|---|---|
| invariant_interface | Invariant.v:10 | Independent operations and partial successor generation |
| invariant_evidence | Invariant.v:19 | Finite count, entry reference, immutable annotation/coverage lookups |
| check_coverage | Invariant.v:39 | Exact positional shape and inclusion checks |
| check_annotation | Invariant.v:55 | Admission, successful generation, coverage |
| check_invariant | Invariant.v:67 | Initial inclusion and every numbered row |
| initial_containment / inclusion_containment / successor_containment | Invariant.v:124–132 | The three semantic interface assumptions |

## 3. Generic reachability and least-fixpoint proof

Define
\[
\operatorname{Post}_p(X)=\{t\mid \exists s\in X:\ s\to_p t\},\qquad
F_p(X)=I_p\cup\operatorname{Post}_p(X).
\]
Define \(R_p\) inductively by initial states and a finite number of transitions. Alternatively set \(X_0=\varnothing\), \(X_{n+1}=F_p(X_n)\), and \(R_p=\bigcup_{n\ge0}X_n\), proving the equivalence to finite-path reachability.

The note can prove the following without importing a general fixpoint theorem:

1. **Monotonicity.** If \(X\subseteq Y\), every predecessor witness in \(X\) is also in \(Y\), so \(F_p(X)\subseteq F_p(Y)\).
2. **Reachability is fixed.** Initial states and one-step extensions of reachable states are reachable, giving \(F_p(R_p)\subseteq R_p\). Conversely, the last constructor of a finite reachability derivation puts every reachable state in \(I_p\) or \(\operatorname{Post}_p(R_p)\).
3. **Leastness by induction.** If \(I_p\subseteq C\) and \(\operatorname{Post}_p(C)\subseteq C\), induction on the finite reachability derivation gives \(R_p\subseteq C\).
4. **Fixpoint induction.** The single premise \(F_p(C)\subseteq C\) yields both conditions in item 3. Therefore \(R_p=\operatorname{lfp}(F_p)\subseteq C\).

Exact source correspondence:

- Invariant.v:165, successor_image.
- Invariant.v:176, reachable.
- Invariant.v:180, successor_image_monotone.
- Invariant.v:185, reachable_fixed.
- Invariant.v:207, reachable_least_closed.
- Invariant.v:213, reachable_least_prefixed.

The partial correctness conclusion concerns all finite prefixes, including every finite prefix of an infinite execution. It does not exclude infinite executions. With \(I=\{s\}\) and the self-loop \(s\to s\), the exact reachable set \(\{s\}\) is already a valid fixpoint although execution may continue indefinitely.

## 4. Galois connection, representation, and sound abstract transitions

### 4.1 Minimal self-contained domain example

For the concrete signed-word universe
\[
W=\{-2^{31},\ldots,2^{31}-1\},
\]
use the semantic interval domain consisting of the empty set and the nonempty intervals contained in \(W\), ordered by containment. Equivalently use normalized endpoints plus a distinct bottom. Define \(\gamma\) as the represented subset of \(W\) and
\[
\alpha(X)=
\begin{cases}
\bot,&X=\varnothing,\\
[\min X,\max X],&X\ne\varnothing .
\end{cases}
\]
Then prove
\[
\alpha(X)\sqsubseteq a\quad\Longleftrightarrow\quad X\subseteq\gamma(a)
\qquad(X\subseteq W).
\]
This is a mathematical use of finiteness, not an algorithm that enumerates all words.

The formal semantic presentation uses hull-closed predicates (a Moore family), with equality understood extensionally. It thereby avoids treating distinct empty or out-of-range endpoint records as different semantic elements:

- WordIntervalDomain.v:11, interval_hull.
- WordIntervalDomain.v:23, word_interval_domain.
- WordIntervalDomain.v:35, word_interval_adjunction.
- WordIntervalDomain.v:44 / 47, word_interval_alpha_sound / word_interval_alpha_best.
- WordIntervalDomain.v:50, word_interval_insertion.
- WordIntervalDomain.v:85 / 101, word_interval_sup / word_interval_inf, with their upper/lower and least/greatest lemmas.
- WordIntervalDomain.v:75, word_interval_embed_order: its equivalence with executable endpoint inclusion assumes the lower interval is well formed.
- WordIntervalDomain.v:174, word_interval_finite_adjunction: a finitely supplied value list has an executable hull agreeing with semantic abstraction.

Avoid claiming a Galois connection for the entire finite certificate-table representation simply because one is proved for intervals. A table denotes a union of annotation concretizations; the generic validation proof only needs that union. Product or disjunctive abstract domains can have their own adjunctions, but those require their own definitions and proofs.

### 4.2 Best representation does not prove an implemented transfer

For a concrete set transformer \(T\) that maps admitted word sets to admitted word sets, define the best abstract transformer
\[
T^{\mathrm{best}}(a)=\alpha(T(\gamma(a))).
\]
The adjunction gives
\[
T^{\mathrm{best}}(a)\sqsubseteq b
\quad\Longleftrightarrow\quad
T(\gamma(a))\subseteq\gamma(b).
\]
An actual transformer \(T^\sharp\) still requires the separate inequality
\[
T(\gamma(a))\subseteq\gamma(T^\sharp(a)).
\]
It need not equal the best transformer.

Exact correspondences:

- WordIntervalDomain.v:139 / 141, word_interval_transform / word_interval_transform_best.
- AssemblyIntervalDomain.v:17, assembly_interval_clip_adjunction: clipping realizes the abstraction of interval/guard intersection.
- AssemblyIntervalDomain.v:31, assembly_interval_shift_sound: modular shift is sound; the statement is an enclosure, not equality with the best transformer.
- AssemblyIntervalDomain.v:11, assembly_interval_normalize_exact: normalization preserves the semantic interval, including the empty case.
- Word32.v:15 / 17, word_wrap / word_wrap_range.
- AssemblyValues.v:19 / 22, value_shift / value_shift_sound: use a sound modular range when available and otherwise the full word interval.

### 4.3 Transfer proof organization for a finite alternative list

Prove local arithmetic and guard lemmas first, then a structural instruction-case theorem. For a comparison, the list of zero, negative and positive cases covers all possible represented values; a branch reads the stored comparison flag. Updates that preserve the flag must not silently reinterpret it using a newly written register.

The standalone equality-flag value profile is precisely:

- AssemblyValueSemantics.v:8, loop_instruction: ADD/SUB immediate, comparison with zero/immediate, BEQ/BNE.
- AssemblyValues.v:9 / 14, value_state / value_gamma: exact program counter and zero flag, intervals for regular register keys below 15.
- AssemblyValues.v:54, value_successors.
- AssemblyValues.v:110, value_successors_sound: every successful concrete step from a represented state belongs to one output annotation when abstract generation succeeds.
- AssemblyValues.v:167, value_successors_progress: separate local existence-of-step theorem for this profile.

The broader stored-ordering-flag profile has separate declarations:

- AssemblyOrderValues.v:44 / 49, order_value / order_gamma.
- AssemblyOrderValues.v:121, order_successors_sound.
- AssemblyOrderInvariant.v:20 / 41 / 60, order_included_sound / order_check_closed / order_check_reachable.

Do not identify the equality-flag producer's supported instructions with all instructions admitted by the integrated pipeline consumer. TR2 explicitly distinguishes the broader architectural BEQ/BNE profile from integrated timing admission, which rejects BEQ/BNE.

## 5. Fixpoint calculation: useful mathematics and precise implementation strength

### 5.1 Generic abstract closure theorem

For the calculation chapter, suppose \((D,\sqsubseteq)\) is an ordered abstract domain with monotone concretization \(\gamma_D\), and \(G:D\to D\) soundly encloses the full concrete functional:
\[
F_p(\gamma_D(d))\subseteq\gamma_D(G(d)).
\]
Any \(d\) satisfying \(G(d)\sqsubseteq d\) gives
\[
F_p(\gamma_D(d))\subseteq\gamma_D(d),
\]
and hence \(R_p\subseteq\gamma_D(d)\) by fixpoint induction.

This result needs soundness and order preservation by concretization; it does not require a best transformer. A pointwise upper-bound operator \(\nabla\) satisfying
\[
d\sqsubseteq d\nabla e,\qquad e\sqsubseteq d\nabla e
\]
gives the calculation sequence \(d_{n+1}=d_n\nabla G(d_n)\). The sequence is increasing. If it stabilizes at \(d_{n+1}=d_n\), then \(G(d_n)\sqsubseteq d_n\), so the stable result is an invariant.

**Existence of a stable index is a separate hypothesis or theorem.** Upper-bound inequalities alone do not imply stabilization. Calling any upper-bound operator a widening without a termination property would be too strong under the standard terminology.

A sufficient generic finite-termination theorem can be added if desired: for a fixed finite set of interval components, each lower endpoint only moves down through a finite set of threshold values and each upper endpoint only moves up through a finite set, with stable treatment of bottom and fixed control keys. There can then be only finitely many strict component changes. This is a theorem about those stated mathematical hypotheses. It is not the existing theorem that every program accepted by a parser makes the actual producer succeed.

### 5.2 Threshold enlargement in the existing producer

For finite threshold list \(T\), the source defines
\[
L_T(v)=\max(\{w_{\min}\}\cup\{t\in T:t\le v\}),\qquad
U_T(v)=\min(\{w_{\max}\}\cup\{t\in T:v\le t\}).
\]
These formulas remain meaningful when source-derived thresholds lie outside the signed-word interval because the boundary values are included. The established containment lemmas use an admitted concrete word \(x\), rather than assuming every syntactic threshold or endpoint is itself a word.

For old interval \([l,h]\) and proposed interval \([l',h']\), threshold enlargement uses
\[
\widehat l=
\begin{cases}L_T(l'),&l'<l,\\l,&l'\ge l,\end{cases}
\qquad
\widehat h=
\begin{cases}U_T(h'),&h'>h,\\h,&h'\le h.\end{cases}
\]
Prove both input concretizations are contained in \([\widehat l,\widehat h]\). When merging full value annotations, the right-input containment additionally requires equal control location and zero flag; it is not valid to merge arbitrary control keys while preserving only the first key.

Source locators:

- AssemblyValueThresholds.v:9 / 13, value_threshold_lower / value_threshold_upper.
- AssemblyValueThresholds.v:17 / 23, value_threshold_lower_sound / value_threshold_upper_sound.
- AssemblyValueThresholds.v:29, value_widen_thresholds.
- AssemblyValueThresholds.v:32 / 41, value_widen_thresholds_left / right.
- AssemblyValueThresholds.v:52 / 54 / 60, value_merge_thresholds and its left/right containment lemmas.
- AssemblyValueThresholds.v:98 / 102, value_instruction_thresholds / value_program_thresholds.

The producer expands a frozen snapshot and merges each generated output into the accumulating rows. This permits a clean induction over insertion and finite folds to prove enclosure of processed alternatives. Such an induction would be a straightforward mathematical theorem for the stated algorithm. Do not label it an existing exported whole-iteration theorem unless a matching source declaration is located.

### 5.3 The actual exported success theorem

The implemented procedure first runs value_check. It returns the current rows if checking succeeds; otherwise it either returns None at exhausted fuel or recurs after expansion.

- AssemblyValueThresholds.v:71, value_expand_thresholds.
- AssemblyValueThresholds.v:76, value_iterate_thresholds.
- AssemblyValueThresholds.v:81, value_analyze_thresholds.
- AssemblyValueThresholds.v:83, value_iterate_thresholds_checked:
  \[
  \operatorname{iterate}(\ldots)=\operatorname{Some}(E)
  \Longrightarrow \operatorname{valueCheck}(E)=\mathrm{true}.
  \]
- AssemblyValueThresholds.v:91, value_analyze_thresholds_sound: successful return, actual initial membership and finite concrete reachability imply representation in the result.
- AssemblyValueAnalysis.v:165 / 173 provide analogous value_iterate_checked / value_analyze_sound results for the ordinary joining/widening producer.

The success theorem follows by induction on fuel, then validation soundness. It does not require termination of an unbounded iteration, monotonicity of every producer choice, or leastness of the result. Fuel bounds the number of analysis expansions, never program executions.

A subtle but legitimate detail: value_expand_thresholds leaves rows unchanged for an unsupported successor request. The producer's final validator rejects unsupported nonterminal rows. The safety argument is the mandatory successful final check; the expansion itself must not be advertised as completing all program obligations in that situation.

This particular producer invokes value_check, whose value_covered operation searches the supplied rows using existsb (AssemblyValueAnalysis.v:30). It is not the same executable data structure as Invariant.v's indexed immutable coverage references. Do not attribute indexed lookup costs or one-pass witness-directed matching to this producer merely because both have a reachability theorem.

## 6. Immutable fixpoint validation: complete proof

Let a certificate contain \(N\) immutable annotations \(a_0,\ldots,a_{N-1}\), an entry reference \(e\), and an equally immutable coverage-reference list for each row. Define
\[
C_E=\bigcup_{i<N}\gamma(a_i).
\]
Require each referenced annotation to be present and within range. Every numbered row must be present and admitted, even if it happens to be unreachable.

Acceptance consists of:

1. \(e<N\) and \(\operatorname{inc}(a_{\mathrm{init}}(p),a_e)=\mathrm{true}\).
2. For every \(i<N\), successful generation of the complete output list \(\operatorname{succ}(p,a_i)\).
3. Exact agreement of output/reference list lengths and optional-slot shape.
4. For every actual output \(b\), its supplied reference \(j<N\) identifies an annotation satisfying \(\operatorname{inc}(b,a_j)=\mathrm{true}\).

The certificate supplies covering destinations, not transition semantics. A malformed reference, an extra or missing slot, or unsupported generation causes rejection. If a concrete transfer has two possible outputs, one valid reference does not discharge both list positions.

Prove:

**Lemma: successful coverage selects a valid enclosure.** For any actual output in a successfully checked list, take its corresponding reference. Shape checking gives a valid annotation and positive inclusion. This is an induction over output/reference lists.

**Lemma: initial coverage.** By initial containment, a concrete initial state belongs to the independent initial annotation. The successful entry inclusion then puts it in \(a_e\), hence \(C_E\).

**Lemma: transition closure.** If \(s\in C_E\) and \(s\to_p t\), choose a represented row \(a_i\). Acceptance supplies admission and successful successor generation for that row. Successor containment provides an actual output \(b\) containing \(t\). The coverage lemma and sound positive inclusion put \(t\) in some \(a_j\), hence \(C_E\).

**Theorem: validated fixpoint enclosure.** Combine the two lemmas to obtain \(F_p(C_E)\subseteq C_E\), then \(R_p\subseteq C_E\) by least-fixpoint induction.

Exact correspondence:

- Invariant.v:76, check_coverage_length.
- Invariant.v:85, check_coverage_selected.
- Invariant.v:104, check_invariant_row.
- Invariant.v:137, checked_initial.
- Invariant.v:147, checked_closure.
- Invariant.v:168, checked_prefixed.
- Invariant.v:199, check_invariant_sound.

Nothing in the proof requires a certificate to have been generated by the declared producer. Overlapping, redundant or nonleast annotations are allowed if all checks pass. The validator may nevertheless reject a semantically sound union because the chosen inclusion test or one-reference-per-output format cannot express a needed coverage argument. Sound acceptance is not completeness of certification.

“One-pass” can refer to immutable scheduled local checking without iterative invariant updates. Invariant.v:229 proves one scheduled visit per annotation. The work-refinement results at lines 387, 395 and 405 separately account for row/reference work. Semantic lookup functions do not themselves prove constant-time executable arrays, and these results do not establish a wall-clock bound linear in source length.

## 7. Normalization and the integrated CFG correspondence

Keep machine-specific proofs outside the mathematical core, but do not hide their assumptions when describing implementation correspondence.

The integrated annotation is a product of architectural ordering information and a finite collecting machine-core representation:

- CfgLocalClosure.v:10, cfg_annotation.
- CfgLocalClosure.v:11, cfg_local_problem includes independent program, model, address universe, exit and entry annotation.
- CfgLocalClosure.v:18, cfg_annotation_included.
- CfgLocalClosure.v:27, cfg_local_successors.
- CfgLocalClosure.v:35, cfg_local_interface.
- CfgLocalClosure.v:46, cfg_annotation_gamma includes architectural meaning, collecting-core meaning and equality of represented general-purpose register values.
- CfgLocalClosure.v:53, cfg_annotation_included_contains.

CfgCheckedInvariant.v:12 defines normalized concretization by
\[
\Gamma(a,(s,c))
 \iff \gamma_{\mathrm{cfg}}(a,(s,N(c)))\land\operatorname{fresh}(c).
\]
Normalization is therefore part of the representation relation. It is not an assertion that an annotation has the same raw concretization before and after arbitrary renaming.

The required ingredients are:

- CollectingNormalized.v:34, collecting_normalize_contains: corresponding abstract and concrete name normalization preserves containment.
- CollectingReification.v:161, collecting_reify_contains: finite reification preserves containment.
- CfgCanonical.v:96, cfg_normalized_successor: a fresh concrete successful preparation has a corresponding successful preparation from the normalized core, with equal normalized resulting cores.
- CfgCollectingSound.v:413, acfg_prepare_contains: every successful concrete preparation is represented by an abstract output, assuming architectural/core containment and register coherence, and successful abstract preparation.
- CfgFreshness.v:154, cfg_prepare_preserves_freshness.
- CfgCollectingSound.v:475, cfg_prepare_preserves_gp_coherence.

These discharge the concrete instance of generic successor containment:

- CfgCheckedInvariant.v:38, cfg_checked_successors_contains.
- CfgCheckedInvariant.v:71, cfg_checked_prefixed.
- CfgCheckedInvariant.v:81, cfg_checked_reachability.
- CfgCheckedInvariant.v:90 / 93, cfg_checked_reachable_fixed / cfg_checked_reachable_least.

The selected concrete relation is explicit: CfgCheckedInvariant.v:17 defines cfg_checked_step as a nonterminal state and a successful cfg_successful_step. The initial set at line 16 is normalized membership in the independent entry region. Thus this theorem covers successful execution prefixes from that region. It does not by itself prove that every attempted machine step succeeds, every pending resource operation completes, execution eventually reaches the exit, or the entry region contains a user's actual initial hardware state.

The terminal test also has a precise meaning: declared exit location, empty pipeline, and no instruction at the declared exit (CfgLocalClosure.v:20–26 and CfgCheckedInvariant.v:14). It should not be simplified to “any location with no successor.”

## 8. Proposed standalone proof organization

1. **Section 1: objective and assumptions box first.** State that calculation proposes an enclosure and validation proves initial inclusion plus closure for an independent transition system. List the three generic containment assumptions, finite immutable evidence, and the meaning of successful return. State that the result exports reachability coverage to the WCET project.
2. **Related work, common definitions and notation.** Define powerset order, fixpoint, pre-fixpoint/inductive enclosure, adjunction, concretization, transfer soundness, join, widening, and finite certificate. Retain the user's vocabulary “fixpoint calculation” and “fixpoint validation,” while explicitly displaying their mathematical conditions. Imported historical definitions should be acknowledged in the requested framed source/adaptation paragraphs.
3. **Concrete reachability and least-fixpoint induction.** Give the complete elementary proof in Section 3 above. It removes dependence on an unstated general theorem.
4. **Abstract representation and transition soundness.** Prove the interval Galois connection and one modular-transfer/guard example. State the generic successor-containment contract. Distinguish best representation from implemented transformer soundness.
5. **Fixpoint calculation.** Give the abstract enclosure theorem, widening enlargement lemmas and a conditional stabilization theorem with explicit hypotheses. Give the fuel-bounded successful-return theorem. Clearly distinguish any new generic mathematical finite-threshold theorem from the actual conditional producer correspondence.
6. **Fixpoint validation.** Define immutable tables and complete output/reference matching. Prove initial coverage, one-step closure and the enclosure theorem in full.
7. **Small worked examples and limitations.** A two-successor example demonstrates why both obligations must be covered; a self-loop demonstrates that a valid invariant does not imply termination; a widened nonleast invariant demonstrates that acceptance does not require precision optimality. These are illustrations, not evidence replacing proofs.
8. **Composition and correspondence.** State the exported reachability contract and the precise remaining assumptions. Keep a short correspondence table or separate source appendix; the PDF's mathematical arguments should not depend on reading Rocq declarations.

It is unnecessary to reproduce machine, timing, LR or LP definitions in this note. If the CFG normalization example is included, frame it as a stated instantiation contract, not a full machine-correctness proof. Omitting that example is preferable to leaving its freshness/coherence premises invisible.

## 9. Required boundaries of the final acceptance wording

The note may conclude:

> Under the stated initial-containment, inclusion-soundness and successor-containment assumptions, any accepted immutable certificate encloses every state reachable by a finite sequence of the specified concrete transitions. Any successful return of the specified fuel-bounded calculation has this property because it passes the validation conditions.

The generic conclusion does not require producer provenance or convergence, and does not promise accepted evidence exists for every input.

The following remain external obligations, rather than consequences of this note:

- Independent architectural count and progress evidence, including no-infinite-execution reasoning.
- Existence/completion of concrete transitions when the represented relation contains successful steps only.
- Correct frontend interpretation and binding of the actual source program and model.
- Membership of the actual initial state in the independent initial region.
- Machine/resource profile admission and any hardware, LR or operational service assumptions.
- Preservation and cumulative charging of elapsed time.
- Execution-to-flow conversion, justified capacities, and terminal flow balance.
- LP feasibility, duality, optimum certificates and any integrality statements.
- Executable serialization, immutable array/refinement and complete consumer cost claims.

These boundaries preserve the six-TR organization. The note makes one mathematical block independently reviewable; it does not replace the separate count/progress, timing, LP, LR or whole-acceptance developments.

## 10. Claim-strength checklist for drafting

| Proposed wording | Defensible replacement or qualification |
|---|---|
| “The validator checks the fixpoint equation.” | It checks sufficient conditions for \(F(C)\subseteq C\), yielding enclosure of the least concrete fixpoint. |
| “Calculation finds the least annotation.” | Successful calculation returns an inductive enclosure; widening and incomplete inclusion may make it nonleast. |
| “The Galois connection proves the implemented analyzer sound.” | The adjunction proves representation properties; local transfer soundness and validation compose separately. |
| “Finite thresholds prove every program converges.” | A finite-component outward-endpoint argument needs fixed finite control keys and complete supported transfer; actual producer success remains conditional. |
| “Fuel bounds executions.” | Fuel bounds producer expansions only. |
| “All CFGs/programs are supported.” | Generic theorems are parametric; each concrete instantiation has explicit semantics and admission conditions. |
| “A missing/unsupported successor is infeasible.” | Unsupported generation is rejected; infeasibility requires semantic justification. |
| “Coverage references define the checked graph.” | Program/model operations derive all obligations; references only identify candidate covering annotations. |
| “Every semantic invariant has an accepted certificate.” | Soundness is established; complete coverage representation and complete inclusion are not assumed. |
| “One pass means linear source-size runtime.” | It means immutable local validation without producer convergence iteration; domain, lookup, arithmetic and certificate-size costs are separate. |
| “A checked fixpoint establishes WCET or termination.” | It establishes reachability enclosure under the specified relation; the listed external obligations supply the remaining conclusions. |

