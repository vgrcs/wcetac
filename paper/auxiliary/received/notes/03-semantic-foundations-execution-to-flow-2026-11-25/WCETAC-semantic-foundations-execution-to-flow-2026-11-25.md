---
title: "WCETAC: Semantic Foundations and Execution-to-Flow Correspondence"
subtitle: "Mathematical reconstruction and independent proof-contract review"
author: "Technical review based on the 25 November 2026 source package"
date: "25 November 2026"
geometry: margin=28mm
papersize: a4
fontsize: 10pt
lang: en
header-includes:
  - '\usepackage{microtype}'
  - '\usepackage{xurl}'
  - '\emergencystretch=3em'
  - '\sloppy'
  - '\usepackage{amsmath,amssymb,amsthm,mathtools}'
  - '\usepackage{booktabs}'
---

# Review status and scope

**Decision.** For the admitted register/control profile, the source supports a mathematically coherent *conditional* route from raw resource executions to checked timing paths and capacity-feasible flows. The most conspicuous problem identified in the journal is a **representation error in the mathematical exposition**: a finite timing label cannot be equated with a complete identity-bearing request. A correctly typed replacement is given below. The source contains the required distinct projections and corresponding compositional lemmas. No missing Rocq implication has been established by this focused review.

**Qualification.** The generic `machine_coherent_resource` contract is a strong external premise, not a consequence of certificate acceptance. We have not identified an independently constructed model satisfying that *entire* raw indexed contract; the operational RR theorem supplies a separate proved execution route and must not be presented as a theorem instantiating every raw-contract field. The review is also **not** a fresh Rocq kernel replay or a complete transitive definition/axiom audit.

**Material actually inspected.** The authoritative source for this review is the user-provided `wcetac-proof-chain-closure-review-2026-11-25.zip`. The report examines the actual files under `formal/theories/` and `paper/wcetac-journal-with-full-mathematics/article.tex`. All theorem references below are to that archived source tree. The source archive is a historical evidence package; no formal sources or manuscript were edited.

**Methodological caveat.** This is a *new, explicit mathematical reconstruction*, written in ordinary proof style and evaluated against source interfaces. It is **source-informed**, not a claim that these specifications were independently fixed before any Codex or Rocq development. The latter stronger assurance requires separate review of the approved model and theorem contracts.

# 1. Independent mathematical objects

We fix an admitted program $P$ and a normalized single-client fetch-machine model $M$. No statement in this section identifies a machine-state abstraction with a resource history or with a graph node merely because a similar identifier occurs in its implementation.

## 1.1 Machine preparation and three observable projections

A **successful normalized machine preparation** is an instance

$$
  \operatorname{prepare}_{P,M}(m,q)=(m',\pi),
  \qquad q'=\operatorname{after}(\pi).
  \tag{1}
$$

Here $m$ is the architectural state, $q$ contains pipeline/cache and request-counter state, and $\pi$ is the prepared round. The preparation is authoritative: all the observations below must be derived from **this same** $\pi$.

Let $t\in\mathbb{Q}$ be the resource clock immediately before the round. Define three different projections:

* **Full request:** $R_t(\pi)\in\{\bot\}\cup\mathsf{Request}$, with a request represented by $r=(\mathrm{id},\mathrm{owner},t,s)$. The arrival time is the current **external** service clock, not a stale internal core clock.
* **Service event:** $S(\pi)\in\{\mathsf{Idle}\}\cup\{\mathsf{Request}(s):s\in\mathbb{Q}\}$.
* **Finite graph/timing class:** $L(\pi)\in\{\mathsf{NoAccess},\mathsf{Hit},\mathsf{Miss}\}$.

Their coherence is a *typed* proposition:

$$
\begin{aligned}
R_t(\pi)=\bot &\Longrightarrow S(\pi)=\mathsf{Idle},\quad L(\pi)\ne\mathsf{Miss},\\
R_t(\pi)=r &\Longrightarrow
S(\pi)=\mathsf{Request}(r.s),\quad L(\pi)=\mathsf{Miss}.
\end{aligned}
\tag{2}
$$

In the modeled successful preparations, the converse $L(\pi)=\mathsf{Miss}\Rightarrow R_t(\pi)\ne\bot$ also holds. A no-request preparation may nevertheless be a cache *hit* or a *no-access* round; these classes both induce an idle service step. On a successful preparation, the emitted request identity is the current request counter and the next request counter advances once for a miss.

Crucially, **there is no equality** $R_t(\pi)=L(\pi)$: these objects have different types and information content. Neither an arrival nor a request identity is stored by a graph's `LocalCacheMiss` label.

## 1.2 Resource state, raw departures, and the contract

An LR observation state is $z=(t,b)$, where $t$ is a rational service clock and $b$ is a busy-period/history accumulator. Write $v_{\Theta,\rho}(z)$ for its computed completion envelope. We assume

$$\Theta\ge0,\qquad \rho>0. \tag{3}$$

A raw round is defined using the same preparation $\pi$ as (1):

* If $R_t(\pi)=\bot$, it updates the clock by one and preserves the busy-period block.
* If $R_t(\pi)=r$, it requires an **actual departure witness** $f$ with $D(r.\mathrm{id},f)$, and sets the new resource state to $\operatorname{indexedAfter}_{\rho}(z,r.s,f)$.

This raw rule **does not itself assert the LR upper bound** on $f$. That is an important separation between an operational step and the service-theory argument.

Let $d_k(u)$ be the rational delivered-service function associated with request identity $k$. The coherent LR contract is the conjunction of the following conditions for the **fixed initial machine and every prefix coherent with the resource's own departures**:

**R1 — Global indexed accounting.** For the fixed machine request amount $s$,

$$ 0\le d_k(u)\le s \qquad\text{for all identities }k\text{ and times }u. \tag{4}$$

**R2 — FIFO service order.** If $k<j$ and $d_k(u)<s$, then $d_j(u)=0$.

**R3 — Pending-service guarantee.** For the history and newly emitted request determined by a coherent reachable prefix, the computed busy-period owner receives the formal LR pending-service guarantee. This is **not merely** a pointwise final-departure inequality. It quantifies over the owner prefix and rational-time delivered-service curve.

**R4 — Delivery-to-departure, uniqueness, and causality.** For each newly emitted reachable request $r$:

$$
\begin{aligned}
  d_{r.\mathrm{id}}(u)=s&\Longrightarrow
  \exists f\le u:\ D(r.\mathrm{id},f),\\
  D(r.\mathrm{id},f_1)\land D(r.\mathrm{id},f_2)&\Longrightarrow f_1=f_2,\\
  D(r.\mathrm{id},f)&\Longrightarrow t\le f.
\end{aligned}
\tag{5}
$$

Here R3 and R4 are **resource assumptions**, not facts checked by the WCET certificate. The source's quantification is over coherent prefixes from a fixed initial state, not arbitrary syntactic histories. The legacy `machine_path_resource` uses a stronger all-LR-prefix quantifier; one-way implication from the legacy contract to the coherent contract is proved, not equivalence.

The contract does **not** assume the final program-time inequality $T(\tau)\le B$. Nevertheless, it includes a substantive completion/service guarantee. It therefore cannot be omitted when presenting the generic theorem or replaced by the scalar formula

$$f_k\le\max(a_k+\Theta,v_{k-1})+s_k/\rho$$

without proving that R1–R4 follow in the intended resource model.

## 1.3 Abstract coverage and the checked timing graph

Let $I=(a_i)_{i<N}$ be immutable finite annotation rows, $\gamma(a_i)$ their concrete meanings, and $\operatorname{CheckInv}(P,M,I)$ the checked invariant result. The relevant validated properties are:

1. The designated initial concrete state belongs to a checked entry annotation.
2. For each successful nonterminal preparation from a state covered by row $i$, at least one checked successor row $j$ covers the resulting concrete state and has timing label **exactly** $L(\pi)$.

The graph $G=(V,E)$ is a finite *directed multigraph*. The validator provides a projection $\eta:i\mapsto v\in V$ and checks that each such labelled successor $(i,j,L(\pi))$ is represented by a graph edge **dimension** $e\in E$ satisfying

$$
\operatorname{src}(e)=\eta(i),\quad
\operatorname{dst}(e)=\eta(j),\quad
c_e\ge\chi(L(\pi)),
\tag{6}
$$

where $c_e\in\mathbb Z_{\ge0}$ is the checked graph cost. Graph edges need not store request identities. *The obligation is that the graph edge selected for this round has the same normalized timing class as the preparation that generated its service event.*

For a fixed checked machine request amount $s$ (which may be zero in the generic LR checker, though the RR instance requires positive `units`), define

$$
\chi(\ell)=
\begin{cases}
1,&\ell\in\{\mathsf{NoAccess},\mathsf{Hit}\},\\[2mm]
\max(1,\Theta+s/\rho),&\ell=\mathsf{Miss}.
\end{cases}
\tag{7}
$$

This is a **round charge**, not a per-instruction execution constant. It is conservative for the LR service update, and the checked edge cost may be larger.

## 1.4 Count evidence, capacities, and optimization

The **count/progress checker** is distinct from invariant checking. Its acceptance and the initialized machine's retirement-to-round accounting give a finite uniform allowance

$$n_{\mathrm{round}}(\tau)\le K
    =\operatorname{cfg\_total\_round\_capacity}(U,\mathrm{cap}).\tag{8}$$

Separately, the graph-capacity validator checks for every edge

$$u_e\in\mathbb Z_{\ge0},\qquad K\le u_e.\tag{9}$$

The current source's capacity policy is deliberately simple and conservative: a global pipeline-round bound is checked against **each** edge capacity. We do not infer (8) from fixpoint convergence, and we do not infer (9) from the graph shape.

The flow graph has a distinct entry $v_{\mathrm{in}}$ and exit $v_{\mathrm{out}}$. Define the outgoing-positive incidence matrix

$$
A_{ve}=\mathbf 1[v=\operatorname{src}(e)]-
\mathbf 1[v=\operatorname{dst}(e)],
\qquad b_v=\mathbf 1[v=v_{\mathrm{in}}]-\mathbf 1[v=v_{\mathrm{out}}].
\tag{10}
$$

The numerical certificate checks a rational feasible primal vector, nonnegative dual multipliers and exact agreement with a claimed bound $B$. The WCET implication below requires the **validated upper-bound property**

$$\forall x\in\mathbb Q^E:\quad
 (Ax=b\land0\le x\le u)\Longrightarrow c^\top x\le B.
\tag{11}$$

This follows from the checked rational dual witness; total unimodularity or a verified producer is not needed for (11).

# 2. Mathematically explicit correspondence theorems

## Proposition 1 — One preparation generates compatible request, service, and label observations

**Statement.** For any successfully prepared normalized round (1) and current LR clock $t$, the full request, service event and graph class satisfy the typed relations (2). In the request case, the full request preserves the preparation's emitted identity, owner and size while assigning arrival $t$; in the modeled CFG preparation the identity equals its current next-request counter.

**Proof.** Inspect the optional request emitted by the successful preparation. If none is present, the service projection is `Idle`; the timing classifier uses the recorded non-miss fetch observation to choose `Hit` or `NoAccess`. If a request is present, the service projection records only its size while the timing classifier selects `Miss`. The full-request projection preserves the emitted id/owner/size and rebinds arrival to $t$. Successful preparation's counter discipline supplies the identity statement. All are projections of the *same* $\pi$; no equivalence between a full request and a timing label is needed. $\square$

**Mechanized status.** The individual statements are directly supported by `MachineServiceEvents.v:9–43`, `MachineResourceTrace.v:42–62`, `CfgLRTiming.v:13–25` and `CollectingTimedRound.v:26–45`. This is a source-level inspection, not a new Rocq proof added here.

## Proposition 2 — Raw resource round refines to an LR service step (conditional)

**Statement.** Suppose (3), R1–R4 for a fixed initialized resource, a coherent prefix to $(m,q,z)$, and a successful preparation $\pi$ with a raw resource update $z'$. Then

$$\operatorname{Step}_{LR}(S(\pi),z,z').\tag{12}$$

**Proof.** For an idle round, the raw resource update is exactly the LR idle constructor. For a request round, (1) supplies the request identity, owner, arrival and size; the coherent prefix supplies consistent prior request indices and busy-period history. Global accounting and FIFO restrict to the current request's owner segment. R3 supplies pending LR service to that segment. By delivery-to-departure, there is a departure witness, and uniqueness/causality identify and bound the raw round's recorded departure by the LR completion envelope. The `indexedAfter` update is therefore admitted by the LR request-step rule. This reasoning applies only to the fixed reachable coherent prefix described in the contract. $\square$

**Mechanized status.** `CfgLRResourceRefinement.cfg_resource_round_service`, lines 16–59, derives (12) via `machine_derived_pending_contract` and `indexed_contract_departure_step`/`indexed_contract_all_departures_bounded`. `cfg_resource_trace_coherent`, lines 65–84, lifts it by induction. The theorem **does not** derive R1–R4 from the certificate or from an arbitrary RR implementation.

## Proposition 3 — The same round admits a checked timing edge

**Statement.** Assume a validated invariant and flow binding, a represented nonterminal source state, and the same successful preparation $\pi$. Then there exist a successor annotation $j$ and graph dimension $e$ satisfying

$$
(m',q')\in\gamma(a_j),\quad
(\eta(i),\eta(j))=(\operatorname{src}(e),\operatorname{dst}(e)),\quad
c_e\ge\chi(L(\pi)).
\tag{13}
$$

Moreover, whenever that preparation is a request round, the service step (12) uses $S(\pi)$ corresponding to the **same** preparation whose classifier is $L(\pi)$.

**Proof.** Inductive abstract successor coverage for the actual $\pi$ chooses a row successor with label precisely $L(\pi)$. The immutable coverage references and graph-row validator select the dimension bound to this row successor. Their checked cost comparison yields (13). Proposition 1 ensures the service event and the class arise from the same successful preparation, and Proposition 2 provides the LR step under the resource contract. $\square$

**Mechanized status.** `CfgLRGraph.cfg_checked_prepared_timing_edge` (36–65), `CfgFlowBinding.cfg_timing_edge_flow` (31–47), `CfgLRGraph.cfg_checked_lr_edge_charge` (125–159), and `CfgLRResourceRefinement.cfg_resource_round_graph` (87–110) support the decomposed statement. The *source* does not claim that graph labels themselves contain arrival/identity.

## Lemma 4 — One-round charge preservation

**Statement.** Let $z=(t,b)$ be an LR state, let $v=v_{\Theta,\rho}(z)$, and suppose the incoming timing ledger $O$ dominates both:

$$t\le O,\qquad v\le O.\tag{14}$$

For a service step using $S(\pi)$, and a graph edge $e$ satisfying (13), its successor state $z'$ satisfies

$$t'\le O+c_e,\qquad v'\le O+c_e.\tag{15}$$

**Proof.** In an idle step, the clock increases by one and the busy-period envelope is unchanged; $c_e\ge\chi(L(\pi))=1$. In a request step of size $s$, the LR service-step observation theorem bounds the new envelope by $\max(t+\Theta,v)+s/\rho$. Thus (14) implies $v'\le O+\Theta+s/\rho$. The round clock is bounded by $\max(t+1,v')$, hence by $O+\max(1,\Theta+s/\rho)=O+\chi(\mathsf{Miss})\le O+c_e$. The new envelope obeys the same ledger bound. $\square$

**Mechanized status.** `LRResidualTiming.lr_residual_zero_step` and `lr_zero_run_contains` (72–109), `LRLabelCharges.lr_label_charge_exact` (9–18), and `CfgLRGraph.cfg_checked_lr_edge_charge` (125–159). The source's actual residual invariant is

$$\operatorname{lr\_residual\_gamma}(\Theta,\rho,O,0,z)
\equiv [t\le O\ \wedge\ v\le O].\tag{16}$$

Do **not** confuse the computed LR envelope $v$ with the actual departure of a request, nor interpret $\Theta+s/\rho$ as the real response time of every individual request independent of preceding service history.

## Theorem 5 — Prefix execution-to-path, accumulated flow, and timing bound

**Statement.** Assume (3), R1–R4, an initialized raw execution prefix $\tau$ of $n$ normalized rounds, accepted immutable invariant coverage, checked timing-graph binding and the initial coverage condition. Then there exist a sequence of covered rows $(i_0,\dots,i_n)$, graph dimensions $(e_1,\dots,e_n)$, a nonnegative **integer** edge-multiplicity vector $x^{\tau}\in\mathbb N^E$, and accumulated cost $C_\tau$ such that:

$$
\begin{gathered}
  \operatorname{src}(e_k)=\eta(i_{k-1}),\quad
  \operatorname{dst}(e_k)=\eta(i_k),\qquad 1\le k\le n,\\
  x_e^{\tau}=\#\{k:e_k=e\},\qquad
  C_\tau=\sum_{k=1}^n c_{e_k}=c^\top x^{\tau},\\
  t_n\le C_\tau,\qquad
  x_e^{\tau}\le n\quad\text{for each }e\in E.
\end{gathered}
\tag{17}
$$

The terminal row is a checked abstraction of the terminal concrete state. A full request history, separate service events, and normalized labels may be retained along this same trace; they are **not** identified with each other.

**Proof.** By induction on the number $n$ of raw rounds. The empty trace begins at the checked entry row, has no graph steps, $x=0$, $C_\tau=0$, and the initialized LR clock/envelope are dominated by zero. For an extension, the raw-to-coherent refinement (Proposition 2) supplies the LR service step. Proposition 3 selects a checked edge $e_{n+1}$ from the actual preparation and preserves successor coverage. Update the edge-count vector by $x'=x+\mathbf 1_{e_{n+1}}$ and the ledger by $C'=C+c_{e_{n+1}}$. Lemma 4 preserves domination of clock and envelope; hence $t_{n+1}\le C'$. Each component of $x$ counts selected edges, so it remains an integer and at most $n+1$. The graph path and request/service/label histories are extended *in the order of the actual rounds*. $\square$

**Mechanized status and caveat.** `CfgLRResourceRefinement.cfg_resource_to_cfg` (154–202) directly states the raw-to-coherent, request-history, checked timing-path, flow-prefix and time-bound composition. `cfg_resource_to_flow` (114–137) and `CfgLRFlow.cfg_lr_trace_flow` (18–58) provide the inductive flow/ledger proof. `Flow.flow_prefix` (333–340) builds counts from zero by unit increments. The paper-level claim that these rationally typed counts have an **integer** representative follows by a simple induction on that constructor; this report did **not** locate and independently check a separately named Rocq `flow_prefix_integral` theorem. The numerical soundness theorem only needs rational feasibility.

In particular, `cfg_resource_to_cfg` provides a **prefix**, not yet a terminal feasible flow with checked capacities: terminal binding and count/capacity obligations are additional steps.

## Theorem 6 — Terminal execution induces a capacity-feasible network flow

**Statement.** In addition to Theorem 5, assume:

1. The initialized concrete state satisfies the independently checked *count-invariant* entry region and structural reachability assumptions, not just the static invariant.
2. The count/progress validator has accepted the evidence giving the uniform round bound $n\le K$.
3. Every graph edge passes the capacity check $K\le u_e$.
4. The final machine state is the declared drained terminal configuration, and the checked terminal-binding rule maps its covered row to $v_{\mathrm{out}}$.

Then there exists a counted terminal flow $x_\tau$ satisfying

$$
\boxed{
  Ax_\tau=b,\quad x_\tau\in\mathbb N^E,\quad
 0\le x_\tau\le u,\quad
 T(\tau)\le c^\top x_\tau.}
\tag{18}
$$

**Proof.** Theorem 5 provides the graph-edge sequence from the checked graph entry to the checked graph exit. Telescoping each edge's outgoing-positive incidence vector cancels internal vertices and leaves precisely $b=\mathbf 1_{v_{\mathrm{in}}}-\mathbf 1_{v_{\mathrm{out}}}$, proving $Ax_\tau=b$. Each $x_e$ is an occurrence count, so it is integral and nonnegative. The count theorem gives $n\le K$; hence $x_e\le n\le K\le u_e$. Finally, the initialized LR clock is zero, so the accumulated ledger inequality in (17) is exactly $T(\tau)=t_n\le C_\tau=c^\top x_\tau$. $\square$

**Mechanized status.** `CfgLRTerminalBound.cfg_lr_terminal_flow` (14–44) produces a terminal `flow_prefix` and elapsed ledger bound; `CfgLRCountProjection.cfg_lr_checked_round_capacity` and `CfgFlowCapacity.cfg_flow_capacity_checked` establish the cap transfer; `Flow.flow_completed_path_feasible` (375–385) supplies conservation and rational feasibility. The full terminal WCET composition appears in `CfgLRTerminalBound.cfg_lr_terminal_bound_using` (45–73), with nonterminal/maximal exit in `CfgLRBound.cfg_lr_checked_finite_maximal_bound` (43–75). The raw-resource finite adapter `CfgLRResourceFinite.cfg_resource_finite_maximal_bound` (25–44) uses the coherent route, **not** the aggregate `cfg_resource_to_cfg` as a direct proof-term dependency. Consequently, do not present the aggregate as an indispensable historical repair to the final theorem.

## Corollary 7 — Exact numeric WCET conclusion

If the exact primal/dual checker establishes (11), then (18) implies

$$
T(\tau)\le c^\top x_\tau\le B.
\tag{19}
$$

**Proof.** Apply (11) to the capacity-feasible flow from Theorem 6. Alternatively, expand the checked rational dual identity $A^\top p-\ell+y=c$, with $\ell,y\ge0$:

$$
  c^\top x_\tau
  =p^\top b-\ell^\top x_\tau+y^\top x_\tau
  \le p^\top b+y^\top u=B.
\tag{20}
$$

No total-unimodularity or LP-integrality theorem is used in this inequality. Such theorems concern the tightness and integer interpretation of the *graph optimum*, not semantic exactness of concrete WCET. $\square$

# 3. Termination, scope, and the operational RR result

**Universal finite-maximal bound.** The source `CfgLRResourceFinite.cfg_resource_finite_maximal_bound` requires a *supplied* initialized raw trace and raw finite maximality, in addition to certificate acceptance, initial register/flag membership and R1–R4. It concludes the declared drained exit and the bound. By contrast, `CfgLRResourceExistence.cfg_resource_finite_exists_and_bounded` (11–49) removes the trace/maximality hypotheses and **constructs** such a trace from an accepted certificate and the same fixed coherent resource contract. It does not construct the resource itself.

**Why the construction is noncircular.** In `CfgLRResourceTermination.v:83–126`, any initialized raw prefix is bounded in normalized rounds by the accepted count evidence; the nonterminal-successor lemma extends such a prefix under the coherent service contract; induction on remaining allowance constructs a terminal prefix. This is a valid mathematical use of an assumed resource progress property. Its assumption must not be paraphrased as a fact established by certificate acceptance.

**Operational RR is a distinct route.** `CfgRoundRobinExistence.cfg_rr_finite_exists_and_bounded` (11–46) constructs a finite maximal RR trace under accepted LR-parameterized evidence, valid initial registers/flags, finite `NoDup` population containing the target, positive `units` and matching request size. The independent readiness function `others` is arbitrary. It assumes **neither** a caller-supplied trace nor `machine_coherent_resource`; its proof uses operational RR completion and RR-to-LR projection. This does **not** prove every field of the separate raw indexed LR contract for RR.

**Profile boundaries.** The new raw and constructive LR/RR existence results inspected here concern admitted register/control fetch execution. Existing aligned Word32 memory finite-maximal and no-infinite results have different statements. No physical hardware refinement, joint all-core execution theorem or shared data-memory interference theorem follows from (18)–(20).

# 4. Premise provenance and anti-shortcut review

The list below is a **fixed publication gate** for this reconstructed result. A document or formal lemma should not hide any of these entries inside the undefined word "coherent".

| ID | Premise / proof obligation | Origin and role | Closure result |
|:--|:--|:--|:--|
| P1 | Admitted source, supported instruction image, fixed machine/model | Input/model scope | Conditional model premise |
| P2 | Initial architectural, flag, cold-cache/drained-core containment | External initial state + checker coverage | Initial membership externally supplied; checker proves abstract entry inclusion |
| P3 | Valid parameters $\Theta\ge0$, $\rho>0$, nonnegative model request amount | Validated numeric model | Checked by `lr_parameters_validb`; RR `units>0` separately |
| P4 | Fixed, prefix-scoped accounting/FIFO/pending-service/departure contract R1–R4 | External generic resource assumption | **Not discharged** by certificate; raw-contract instantiation unresolved |
| P5 | Raw trace with actual departures tied to generated identities | Execution relation | Constructed under P4 for accepted register/control finite profile |
| P6 | Machine-to-request/service/label origin equations | Definitions + preparation semantics | Source established; typed projections required |
| P7 | Post-fixpoint initial/successor coverage with immutable row references | Certificate validation | Source established for admitted profile |
| P8 | Checked graph dimensions, endpoints and sufficient integer edge charge | Certificate validation | Source established; does not store complete request identity |
| P9 | Count/potential/rank check, initial count inclusion, retirement-to-round bound $K$ | Separate evidence and pipeline model | Source established under the actual initialization/progress interface |
| P10 | Each capacity $u_e\ge K$ and terminal binding | Certificate validation | Source established |
| P11 | Exact primal/dual validation and claim $B$ | Certificate validation | Source established; no TU needed for upper bound |
| P12 | End state is terminal or finite maximality plus progress/exit theorem | Operational trace or proved maximality | Source established; cannot be inferred from graph flow alone |

### Anti-shortcut tests and verdicts

**Goal-equivalent assumption.** I found no explicit hypothesis $T(\tau)\le B$, terminal flow feasibility, or `cfg_finished_at` inside R1–R4 or in the public raw-refinement theorem. The full generic contract **does** grant the per-request service/progress needed for timing; this is appropriate only for a *conditional resource theorem*. **Verdict: no direct goal-as-premise shortcut identified in the inspected critical path.** This is not an exhaustive definitional audit of every imported sublemma.

**Potential vacuity.** The constructive generic theorem proves execution existence **assuming P4**; this does not prove P4 is satisfiable. A realizability witness for the complete indexed delivered-service/departure functions was not identified in the inspected source package. Operational RR gives an independently specified nonvacuous *separate semantic route* for admitted configurations but must not be used as a retroactive proof of P4. **Verdict: generic contract realizability remains unverified here, not contradicted.**

**Circular use of coherent traces.** R3 is quantified over coherent reachable prefixes, and deriving a new service step invokes R3 on the previously constructed prefix. The induction is on the existing prefix length, so this is not proof-theoretic circularity. However, the contract's actual universal quantification is an essential strength that the paper must expose. **Verdict: legitimate conditional induction.**

**Information loss.** Collapsing the full request $r=(\mathrm{id},\mathrm{owner},t,s)$ into `LocalCacheMiss` would erase identity and arrival; nothing in the graph checker can recover these fields from that class alone. The correct proof preserves full requests in the machine/service relation and uses the class only to choose a justified graph charge. **Verdict: current article's informal identity of events is too strong; source bridge is finer.**

**Verified producer / hardware claims.** No trust in producer discovery is required by the checked numeric implication. A theorem about a formal machine does not establish conformity of physical hardware. **Verdict: state both boundaries.**

# 5. Resolution of the closure-audit findings

| Finding | Verdict from this review | Required next action |
|:--|:--|:--|
| Complete indexed coherent LR contract omitted or abbreviated | **Substantive external premise**; not a derivational defect | State R1–R4 precisely in the article; justify resource applicability independently |
| Full machine request confused with finite timing label | **Confirmed mathematical exposition error** | Replace event equality with typed projections (1)–(2) and Propositions 1–3 |
| `cfg_resource_to_cfg` positioned as critical missing proof link | **Overstated historical/dependency role** | Present it as an explicit new aggregate interface; distinguish from final adapter route |
| Premise laundering / proof-contract adequacy | **No direct shortcut found in critical path; full independent adequacy audit not completed** | Freeze this theorem/premise ledger and obtain independent model review |
| Terminal flow from raw trace | **Supported only after separate terminal/count/capacity hypotheses** | Present Theorems 5 and 6 separately |
| LP/TU and full-consumer cost proofs | **Outside this focused semantic derivation; earlier report notes manuscript omissions** | Complete those mathematical appendices after semantic section correction |
| Novelty relative to formal WCET and ACC literature | **Not settled by source inspection** | Independently compare Theorems 5–7 with earlier published theorem statements |

# 6. A corrected journal-ready mathematical proposition

The old article's `article.tex:627–662` uses $m\xrightarrow e m'$ and $e=e_j$ while later speaking of events as full requests $\mathsf{req}(i,a,s)$. Here is a type-correct replacement, stated independently of tactic syntax.

**Proposition (Prepared-round coherence and charged graph coverage).** Fix $P,M,\Theta,\rho$, an initialized resource with R1–R4, a validated immutable invariant $I$ and checked graph binding $(G,\eta)$. Let a nonterminal concrete configuration $(m,q,z)$ satisfy $(m,q)\in\gamma(a_i)$ and let

$$\operatorname{prepare}_{P,M}(m,q)=(m',\pi),
  \qquad z\xrightarrow{\operatorname{raw}(R_t(\pi))}z'. $$

For this **same** $\pi$, define $r=R_t(\pi)$, $\sigma=S(\pi)$ and $\ell=L(\pi)$. Then:

1. If $r\ne\bot$, it carries the original emitted id/owner/size and arrival $t$, $\sigma=\mathsf{Request}(r.s)$ and $\ell=\mathsf{Miss}$; otherwise $\sigma=\mathsf{Idle}$ and $\ell\ne\mathsf{Miss}$.
2. The resource contract and reachable coherent prefix yield $z\xrightarrow{\sigma}_{LR}z'$.
3. There exist a checked target row $j$ and graph dimension $e$ with $(m',\operatorname{after}(\pi))\in\gamma(a_j)$, endpoints $(\eta(i),\eta(j))$ and $c_e\ge\chi(\ell)$.
4. If the incoming clock and LR envelope are at most $O$, both corresponding outgoing observations are at most $O+c_e$.

**Proof.** Item 1 follows from the three typed projections of the actual preparation. Item 2 follows from the pending indexed resource contract and the actual raw departure. Item 3 follows from labelled abstract successor coverage and the checked graph dimension associated with that successor. Item 4 is the LR zero-residual charge calculation together with the checked edge-cost inequality. The same $\pi$ occurs throughout; the proof never equates a full request with a timing class. $\square$

**Editorial consequence.** Keep the old paired-abstract-successor schematic **only if its $e$ is explicitly typed as the normalized label $\ell$**. Do not then describe that $e$ as an identity-bearing request. Introduce a separate preparation-to-request/service proposition and use the proposition above for the final composition. The graph identifies a *justified charged class for each actual step*, not an injective encoding of every full resource event.

# 7. Exact Rocq correspondence index

These locations are sufficient to trace the central proof argument; they do not replace a complete kernel/assumption audit.

| Mathematical obligation | Archived Rocq declaration(s) / exact source location |
|:--|:--|
| Authoritative request and service projections | `MachineServiceEvents.v:9–43`; `MachineResourceTrace.v:44–62` |
| Timing-class projection | `CollectingTimedRound.v:26–45`; `CfgLRTiming.v:13–25` |
| Raw step without LR-bound constructor | `MachineResourceTrace.v:12–18, 71–85` |
| Strong indexed resource contract | `MachineLRCoherent.v:55–70`; `LRGlobalAccounting.v:8–12`; `MachineLRRealization.v:13–19` |
| Pending service to actual admitted LR step | `LRIndexedPendingStep.v:11–48, 51–90`; `CfgLRResourceRefinement.v:16–59` |
| Coherent trace obtained from raw trace | `CfgLRResourceRefinement.v:65–84` |
| Machine preparation to checked labelled successor | `CfgLRGraph.v:14–65` |
| Checked labelled successor to graph dimension and cost | `CfgFlowBinding.v:10–47` |
| One-round LR charge on checked edge | `CfgLRGraph.v:125–159`; `LRResidualTiming.v:72–109` |
| Inductive flow/count/ledger | `CfgLRFlow.v:18–58`; `CfgLRResourceRefinement.v:114–137, 154–202` |
| Terminal binding, count capacities and flow feasibility | `CfgLRTerminalBound.v:14–73`; `CfgLRCountProjection.v:54–67`; `CfgFlowCapacity.v:75–118`; `Flow.v:333–395` |
| Checked rational upper-bound property | `Flow.v:242–269, 375–395` |
| Generic conditional constructive termination | `CfgLRResourceTermination.v:83–126`; `CfgLRResourceExistence.v:11–49` |
| Operational RR constructive theorem, independent of raw contract | `CfgRoundRobinExistence.v:11–46` |

# 8. Acceptance decision and next gate

**Semantically explained now:** the mathematical content of the three distinct event projections, the conditional service-step refinement, paired abstract graph coverage, cumulative LR charge, flow conservation/capacity and exact WCET inequality. The proof is given above without Rocq tactics, and key premises are separated by origin.

**Source-grounded conclusion:** the archive contains declarations supporting each of these links for the admitted register/control formal profile. The formal proof of the final raw-resource bound can proceed through an older coherent interface; no need to invent a direct aggregate dependency. On the inspected path there is **no demonstrated result-as-premise shortcut**.

**Still not established by this report:** a complete independent model of R1–R4 realizing the generic raw contract; adequacy of that contract for physical memory arbiters; exhaustive inspection of all transitive definitions and implicit parameters; a fresh pinned kernel build; publication novelty; or finished LP/TU/full-consumer mathematical appendices. These are differentiated because they require different actions, not one indefinite new-proof task.

**Next publication gate:** freeze Definitions (1)–(11) and the four-part proposition in §6 as a candidate independent proof contract; have a reviewer validate its semantics and authorized assumptions; then require a bidirectional Rocq interface review against this fixed document. Correct the mathematical event statements in the journal only after that review, followed by the numerical/cost appendices and related-work contribution assessment. **No new Rocq lemma is requested by the present finding.**
