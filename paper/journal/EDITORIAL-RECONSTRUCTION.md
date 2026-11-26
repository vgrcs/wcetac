# Journal manuscript reconstruction — response to Consensus referee review

## Editorial decision

The Consensus review recommends **major revision before submission**. It finds the mathematical core credible but identifies an account organized as a proof dossier, with insufficient reader motivation, a schematic example, dense language, a weak account of the scientific difficulty, and development-history residue. The new article is therefore a *fresh authored narrative*, not a sentence-level polishing of the previous technical manuscript.

## Main reconstruction choices

1. **One governing question:** What does independent acceptance establish for an execution of the modeled machine, and why is that connection nontrivial under shared-resource interference?
2. **Reader-first order:** Motivation → one loop followed across analysis layers → ACC workflow → machine and service semantics → inductive coverage and counts → same-event timing → checked LP/terminal WCET theorem → RR instance → implementation evidence → related work.
3. **Contribution focus:** The development-specific results are machine/state coverage, independent traversal and capacity evidence, event-coherent resource timing, execution-flow projection and exact objective certification. Standard ACC, LR service theory, abstract interpretation and weak duality are cited as foundations.
4. **Running example:** The countdown loop is worked through architectural intervals, a counted potential, projected flow multiplicities, and paired hit/miss service charges. An archived LR producer/consumer run reports 125 annotations, 128 timing edges, count 3, and an accepted bound of 37/1. The illustrative three-edge CFG is labelled as a projection rather than an extracted checker graph.
5. **Selective mathematics:** Full mathematical statements and proofs of invariant closure, count/progress, event-coherent transitions, cumulative LR ledger, valid checking and the upper-bound theorem remain in the main body. Generic Galois mathematics and structural-work accounting move to short appendices. Implementation-specific Rocq declaration names appear only in `SOURCE-CORRESPONDENCE.md`.
6. **Evaluation question:** Archived executable examples document independent acceptance for source features and service configurations. Results are presented as acceptance witnesses under stated parameters, not evidence of bound precision or scaling.
7. **Positive scholarly prose:** The article explains the formal objects and the purpose of each interface once. Architecture and trust assumptions are stated in focused sections rather than repeated as negated claims throughout.

## Suggested next author-review decisions

- **Authorship and venue:** Decide the author list, journal scope, page limits and citation style.
- **Scientific emphasis:** Review the claim that event coherence is the central development-specific semantic interface, and decide whether capacity/progress evidence deserves equal status in the contribution statement.
- **Example fidelity:** The archive supplies a full numeric wire certificate and logs. If desired, a small decoded abstract annotation and graph edge can be extracted from that wire format in a subsequent revision; this draft identifies the illustrative projection explicitly.
- **Artifact release:** Publish a stable source/verification artifact and corresponding release identifier before submission.
- **Evaluation expectations:** If the selected venue expects quantitative precision/scalability results, design that evaluation against explicit baselines. The current archived suite supports executable feasibility and independence.
- **Independent reading:** A referee-style review should now address the article's narrative, exact mathematical hypotheses and example fidelity, rather than re-running the settled producer/checker-boundary debate.

No Rocq code or executable checks were modified as part of this editorial rewrite. The PDF was rebuilt from the included LaTeX and inspected for layout and reference errors.
