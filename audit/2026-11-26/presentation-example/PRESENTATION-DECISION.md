# Recommended paper presentation

## Decision: readable mathematics anchored to the existing semantics

The two documents serve different purposes; they are not competing definitions
of the analyzer. The closure package is the verification/audit baseline. It is
not suitable as the paper's prose. The operational-foundations draft offers a
more readable form, but its independent candidate semantics must not replace
the proved machine implicitly.

Use the demonstrative style, corrected to be a transparent mathematical
presentation of the existing definitions, with the closure inventory as the
correspondence backbone. No new independent SOS is needed merely for readable
proofs. If an independent specification is intentionally adopted, its
correspondence is a new research scope requiring explicit approval.

## Organize the article in this order

1. **Running example and three data structures.** Show the source CFG, value
   rows, paired pipeline annotations, and actual timing-round graph. State
   stuttering projection, terminal mapping and must-cache uncertainty. Explain
   producer and consumer in separate subsections, not interleaved.
2. **Declared machine and service semantics.** Give the complete supported
   instruction inventory, word interpretation, states, slot phases and
   synchronized round case tables. Specify selection-time flush versus
   retirement-time redirection and the source-present running condition.
   Describe local service first, then LR and operational RR. Introduce LR as
   a principal service abstraction from the opening motivation.
3. **Abstract semantics and invariant production.** Define concretizations,
   domain orders/joins, calculated/backward guards, collecting successors,
   normalization and fixed-point closure. Explain producer search independently
   of acceptance. Distinguish separate architectural value rows from paired
   timing rows. Prove containment for all represented admitted states.
4. **Independent count/progress evidence.** Define traversal potential and
   ranks, prove prefix inequalities and termination separately. State the
   current conservative retirement-to-round capacity, not a tighter imagined
   loop-to-edge bound. Do not obtain counts from invariant convergence.
5. **Timing graph and LR envelope accounting.** Define supplied projection,
   coverage references and per-output edge references. Prove edge/path
   coverage and cumulative time/envelope domination, including integer cost
   rounding. Do not assume a uniform individual actual response bound.
6. **LP and certificate acceptance.** Give incidence/balance/independent bounds,
   exact primal/dual equations, weak-duality upper bound and separately the
   integral-optimum/strong-optimality results with all hypotheses. Define
   completed versus prefix flow. Show immutable local validation explicitly.
7. **Main results.** State finite-maximal soundness, no-infinite and constructive
   existence separately. Present local, coherent LR and operational RR premises
   in separate columns; RR does not assume a generic contract or supplied run.
8. **Complexity and evaluation.** Distinguish structural invocations, priced
   operations, lookup widths, frontend/decoding, arithmetic and measured runtime.
   Separate fresh examples from historical thesis measurements.

## Proof-writing contract: no compression by hidden premises

For each principal result provide: quantified domains; initial/model/admission
hypotheses; exact conclusion; definitions of every auxiliary relation; an
explicit proof with induction invariant and all cases; and a stable Rocq
module/declaration locator. Declare whether a displayed rule is definitionally
expanded source, a proved consequence, or an independent proposed specification.
The appendix may hold exhaustive phase cases, but must not replace them with
"by the implementation" or an undefined scheduler predicate. Main-text proofs
may refer to proved lemmas only when their statements and full proofs are in
the same self-contained article/appendices or a clearly cited established source.

For example, the clock/envelope lemma in WALKTHROUGH.md is proved mathematically
there; the service theorem supplying its finish inequality is a separate lemma
whose assumptions must be stated, not hidden behind the word "LR". Likewise,
flow feasibility requires terminality; cannot be inferred for arbitrary prefixes.

The worked example is evidence and exposition, not a universal soundness proof.
The audit is verification provenance, not a replacement mathematical proof.
Neither this package nor the foundations draft yet constitutes a fully rewritten
journal with every full proof. This package supplies the faithful worked example
and the editorial specification for that next revision.

## Corrections carried forward from the foundations review

Selection flushes other slots before control retirement; redirection waits for
retirement. Running traces require source presence. W1 needs completed/terminal
execution for fixed exit balance. RR does not validate indexed request identity.
The local-service route and normalized LR-envelope argument need explicit
coverage. The fresh findings do not reopen the already scoped closure decision.

## Requested ChatGPT review

Read WALKTHROUGH.pdf or WALKTHROUGH.md first. Cross-check its tables and figures
against example/decoded.json and recomputed-transitions.tsv. Check that producer
search is never confused with consumer validation, and that CFG edges are not
mistaken for timing-round edges. Assess this presentation proposal against both
supplied prior documents and the actual source/assumption inventory.

Return a proposed paper outline and a proof-by-proof writing checklist. Identify
specific gaps in the proposed exposition and actual mathematical contradictions
separately. Do not invent extra machine states, loop unfolding, hidden schedules,
new constants, or new refinement obligations merely to improve notation.
Do not treat the fresh run's 34/1 as exact concrete WCET or the old 37/1 model.
