# Scientific revision and claim boundaries — 26 November 2026

## Principal changes made

1. Replaced the old partially illustrative countdown fragment with the **actual measured** 26 November LR example: PC 0/4/8/12; two value rows at PC 8; 125 paired annotations; 128 costed transitions; 126 flow vertices; 34/1 rational LP witness. The older 37/1 example is now explicitly historical and attributed to a different LR parameter set.
2. Added measured CFG and a legible timing fragment. Explained five normalized rounds that do not advance the architectural PC until SUB retirement, and that slots are distinct from pipeline stages.
3. Distinguished **producer search** (value/count, pipeline/cache worklist, labelled successor pass, GLPK) from **consumer validation** (immutable row recomputation, inclusion, binding, count, cost, LP).
4. Corrected cache abstraction: empty **must-cache** means no proof of residence, hence the abstract cold entry admits hit/miss alternatives even though the actual cold cache misses.
5. Replaced the misleading equality between full machine request and timing label with three separate projections of the same successful preparation; coarse hit/miss/no-access graph labels do not carry request identity.
6. Made source-presence, branch selection-time flush, retirement-time redirection, and terminal draining clear in the mathematical account.
7. Expanded cumulative LR timing using a **path-local** clock/envelope upper-bound ledger, not an independently bounded response time for each fetch.
8. Proved mathematically that *prefixes* have their own endpoint balance and only completed terminal traces yield the fixed entry-to-exit supply vector.
9. Added explicit incidence-TU and integral-optimum derivation with independent capacities, rational strong-duality explanation, exact witness optimality, and complete source-LR consumer pricing formula.
10. Added the reported **constructive RR existence** theorem with full model premises, distinct from generic raw LR constructive existence under a coherent resource contract; included exact later source declarations.
11. Supplied a reproducibility script to re-evaluate the example's numeric LP constraints and certificate binding table.

## Classification

**Existing formal result reported previously:** finite-maximal local/LR/RR WCET, operational RR constructive termination, generic raw LR constructive termination and checked abstract/sparse-flow components.

**Mathematical exposition newly written here:** detailed labelled graph correspondence, terminal flow proof, LR ledger, TU proof, LP certificate reasoning and overall producer/consumer pipeline. These are conventional mathematical consequences under explicit premises and are *not* claimed to have been turned into new Rocq scripts in this revision.

**No new proof obligations opened:** independently authoritative second SOS, hardware conformance or producer algorithm verification. The declared machine semantics is the one used in source `cfg_prepare` and associated source-running relation.

**Remaining work for final submission:** an independent expert review of the **specification adequacy** of the declared formal model and complete theorem-premise table; checking the journal's full mathematical derivations against all public Rocq theorem types and imported premises; physical-target applicability is a separate research task. The report is therefore a strong **working manuscript**, not yet a certified publication-ready final draft.
