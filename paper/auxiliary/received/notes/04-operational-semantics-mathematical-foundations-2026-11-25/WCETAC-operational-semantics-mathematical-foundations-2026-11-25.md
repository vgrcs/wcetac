---
title: "WCETAC: Operational Semantics and Mathematical Foundations"
subtitle: "A relational reference specification for the admitted register/control and instruction-fetch service profile"
author: "Independent mathematical reconstruction from the 25 November 2026 source archive"
date: "25 November 2026"
geometry: margin=25mm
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

# Status, purpose, and central qualification

**Purpose.** This report proposes a conventional, explicitly relational operational semantics for the *admitted initialized register/control WCETAC machine* and its instruction-fetch service. The main judgment is

$$
P,\mathcal M,\mathcal R\ \vdash\ \sigma\xrightarrow{\omega,\delta}\sigma'.\tag{OS}
$$

Here $P$ is the program, $\mathcal M$ is the fixed core model, $\mathcal R$ is a resource-model instance, $\sigma$ is a complete configuration, $\omega$ is a **list of observations**, and $\delta$ is the elapsed modeled time. We give explicit rules for the architectural operations, fetch/cache behavior, pipeline phases, one-round publication, and service. We do *not* identify the timed graph label with a full identity-bearing request.

**Essential distinction.** The rules in Sections 2--6 are a **candidate independent reference specification**, not existing Rocq inductive declarations. The current Rocq operational traces are built from successful evaluations of `cfg_prepare` (or `memory_pipeline_prepare`) and formal resource steps. An independently defined semantics is not automatically equivalent to those traces. The source-based correspondence audit in Section 9 explicitly records the properties currently proved and the new implication(s) that would be required to claim full refinement. Neither the manuscript nor the audit should silently assert that new refinement already exists.

**Scope.** The main profile is the single selected core with register/control instructions, a three-slot pipelined fetch engine, cold instruction cache initially, and one blocking instruction-fetch request at a time. The generic LR server and the operational RR arbiter are **alternative formal service profiles**. Aligned Word32 *data-memory* semantics, a joint all-core execution theorem, RTL correspondence, and an actual physical processor are outside this report. The report does not change source files, prove Rocq statements, or alter the approved WCET claims.

**Source basis.** The attached `wcetac-proof-chain-closure-review-2026-11-25.zip` is the authoritative archive for source citations. References of the form `Name.v:lines` refer to that package's `formal/theories/` directory. The semantics below are reconstructed from the data constructors and operations in those files but deliberately distinguished from the functions themselves.

# 1. Static parameters, dynamic configuration, and syntactic judgments

Let $\mathsf{Addr}\subseteq\mathbb Z$ be instruction addresses and let $\mathsf{Word}_{32}$ be signed 32-bit words with modular map $w:\mathbb Z\to\mathsf{Word}_{32}$. Let $\mathsf{RegFile}$ be a register map. The *source program* is a partial map

$$P:\mathsf{Addr}\rightharpoonup\mathsf{Instr},$$

where the admitted instruction forms are covered by the source ordering semantics (`AssemblyValueSemantics.v:8--43`; `AssemblyOrderSemantics.v:8--45`). A branch address is obtained from the program's operand, whereas sequential advancement uses $pc+4$.

A *core model* $\mathcal M$ fixes the pipeline structure (three slots), instruction image, register dependencies, issue and decode selection, instruction-cache capacity and update policy, supported instruction encodings, and amount $s_{\mathcal M}$ of each issued miss. In the current Rocq representation, `machine_round_model` also stores $\Theta$ and $\rho$; in the mathematical presentation these parameters are required to agree with those of the selected service profile $\mathcal R$ when LR reasoning is used. There is no separate processor model input that dynamically changes during the trace (`MachineRoundCore.v:17--24`; `CfgLocalClosure.v:11--17`).

Let $\mathcal R$ denote a *resource instance*. It fixes either a raw/coherent LR contract (indexed departure and delivered-service functions, $\Theta,\rho$), or an operational RR configuration (population, selected client, positive request units, and arbitrary other-client readiness). It is static; its *state* changes.

The architectural state is

$$a=(pc,\mathrm{regs},z,lt_s,lt_u),$$

where $z$ is the saved zero-test flag and $lt_s,lt_u$ are signed and unsigned comparison flags. The core state is

$$q=(\mathrm{regs}_{q},\mathrm{fetchpc},S_0,S_1,S_2,\nu_i,\nu_r,\kappa,\eta),$$

with three slots, issue/request counters, instruction cache $\kappa$, and a legacy embedded service field $\eta$. **The external service state $r$, not $\eta$, supplies the authoritative arrival/clock for a completed round.** The two register representations must agree where mandated by the concrete/abstract coherence invariant; they must not simply be identified by notation (`MachineRoundCore.v:39--73`; `CfgLocalClosure.v:44--52`; `MachineServiceEvents.v:1--19`).

Finally let

$$\sigma=\langle a,q,r\rangle,\qquad
\omega\in\mathsf{Obs}^{*},\quad\delta\in\mathbb Q_{\ge0}.$$

The turnstile means **derivable using the displayed semantic rules**; it is not semantic entailment. For specialized judgments we write $P\vdash\cdots$, $P,\mathcal M\vdash\cdots$, or $\mathcal R\vdash\cdots$, depending on which fixed parameters are actually consulted. The common context is not decorative: the premises explicitly use $P(pc)$, the cache/slot policy of $\mathcal M$, and the service rule of $\mathcal R$.

# 2. Architectural execution: instructions are retired, not executed once per round

Write $P\vdash a\xrightarrow{\mathsf{ret}(i)}_{\!A} a'$ for a source-level *retirement effect*. This relation changes the architectural state only when an instruction retires. A pipeline round may have **no retirement** while issuing or advancing other occurrences. Let $\mathrm{next}(pc)=pc+4$ and $\mathrm{upd}(R,d,v)$ update destination $d$ with $v$.

Representative rules, to be read with the declared admissibility of registers and addresses, are:

$$
\frac{P(pc)=\mathsf{ADD}(d,u,k)\quad v=w(R(u)+k)}
 {P\vdash\langle pc,R,z,l_s,l_u\rangle\xrightarrow{\mathsf{ret}(i)}_{A}
    \langle pc+4,\mathrm{upd}(R,d,v),z,l_s,l_u\rangle}
\quad\textsc{A-Add},\tag{A1}
$$

$$
\frac{P(pc)=\mathsf{SUB}(d,u,k)\quad v=w(R(u)-k)}
 {P\vdash\langle pc,R,z,l_s,l_u\rangle\xrightarrow{\mathsf{ret}(i)}_{A}
    \langle pc+4,\mathrm{upd}(R,d,v),z,l_s,l_u\rangle}
\quad\textsc{A-Sub}.\tag{A2}
$$

For comparison against $k$ (including zero), let $x=R(u)$, $y=w(k)$, and let $\mathrm{unsigned}_{32}$ interpret the corresponding unsigned bit pattern:

$$
\frac{P(pc)=\mathsf{CMP}(u,k)\quad z'=[x=y]\quad l_s'=[x<y]\quad
 l_u'=[\mathrm{unsigned}_{32}(x)<\mathrm{unsigned}_{32}(y)]}
 {P\vdash\langle pc,R,z,l_s,l_u\rangle\xrightarrow{\mathsf{ret}(i)}_{A}
  \langle pc+4,R,z',l_s',l_u'\rangle}
\quad\textsc{A-Cmp}.\tag{A3}
$$

For a conditional or unconditional branch, $\mathrm{test}(c,z,l_s,l_u)$ is the explicitly specified signed/unsigned/always guard (`AssemblyOrderSemantics.v:8--15`):

$$
\frac{P(pc)=\mathsf{BR}(c,t)\qquad
      pc'=\begin{cases}t&\mathrm{test}(c,z,l_s,l_u),\\pc+4&\text{otherwise,}\end{cases}}
 {P\vdash\langle pc,R,z,l_s,l_u\rangle\xrightarrow{\mathsf{ret}(i)}_{A}
    \langle pc',R,z,l_s,l_u\rangle}
\quad\textsc{A-Branch}.\tag{A4}
$$

The admitted `OrderBase` base-branch instructions are also interpreted by `loop_next`; this is the **representative** arithmetic/compare/order-branch fragment, not a claim that the displayed four rules exhaust every accepted parsed instruction. Precise admissibility and branch phase conditions must remain fixed by the approved profile. The source-level `order_step` is already a *relation defined from an option-valued function*, whereas our $\xrightarrow{\mathsf{ret}}_A$ is the proposed independent relational presentation (`AssemblyOrderSemantics.v:24--45`).

**Architectural stuttering.** An ordinary core round can publish $a'=a$; on a retirement it must satisfy $P\vdash a\xrightarrow{\mathsf{ret}(i)}_A a'$. The existing one-way Rocq result is `cfg_prepare_architectural` (`CfgRound.v:174--191`), showing that a successful `cfg_prepare` produces either $a'=a$ or `order_step P a a'`. This is *not* a proof of a converse or complete equivalence of independently specified rule sets.

# 3. Instruction fetch, cache, and pipeline phases

## 3.1 Exact instruction-cache access

Let $\kappa:\mathsf{Addr}\rightharpoonup(\mathbb N\times\mathsf{CacheValue})$ be an *age map*, with capacity $c_{\mathcal M}\in\mathbb N$. A cached entry at address $p$ is a hit exactly when $\kappa(p)\ne\bot$. Let $V_{\mathcal M}(p)$ denote immutable cache data associated with address $p$; in this machine specialization it is the address value itself (`MachineRoundCore.v:241--258`), **not the source instruction** $P(p)$. Let $\mathrm{keep}_c(n,v)$ return $(n,v)$ when $n<c$ and be absent otherwise. The **concrete** LRU update on a fetch of $p$ is defined pointwise by

$$
\kappa'(x)=
\begin{cases}
\mathrm{keep}_c(0,V_{\mathcal M}(p)), &x=p,\\
\bot, &x\ne p,\ \kappa(x)=\bot,\\
\mathrm{keep}_c(n+1,v), &x\ne p,\ \kappa(x)=(n,v),\ \kappa(p)=\bot,\\
\mathrm{keep}_c(n+1,v), &x\ne p,\ \kappa(x)=(n,v),\ \kappa(p)=(j,\_),\ n<j,\\
\mathrm{keep}_c(n,v), &x\ne p,\ \kappa(x)=(n,v),\ \kappa(p)=(j,\_),\ n\ge j.
\end{cases}\tag{C1}
$$

The local $\mathcal M$-judgment

$$\mathcal M\vdash\kappa\xrightarrow{\mathsf{fetch}(p,h)}_{C}\kappa'$$

holds precisely when $h=[\kappa(p)\ne\bot]$ and (C1) holds. This is the *concrete* LRU transition of `CacheLRU.v:48--61`, **not** the conservative must-cache update of abstract interpretation. The source's generic cache-value function is immutable and instantiated here by an address-valued payload; the instruction decoder consults $P$ separately. Modifying instructions at runtime is outside its admitted interpretation (`CacheLRU.v:22--30,172--178`).

## 3.2 Tasks and single-round stage advance

An active task is $T=(\mathrm{occ},pc_{\rm seq},\varphi,R_{\rm saved},W,\kappa_{\rm saved})$, where

$$\varphi\in\{\mathsf{MissFI},\mathsf{DI},\mathsf{EX},\mathsf{MEM}\}.$$

A reusable slot has status $\mathsf{Ready}$ or $\mathsf{OldDone}$. Exactly three slots $S_0,S_1,S_2$ are present (`MachineRoundCore.v:25--57`). The task occurrence distinguishes dynamic issue identities from static instruction addresses; these must not be equated.

Let $\mathrm{decodeOldest}(q)$ select the oldest DI-stage occurrence, and $\mathrm{clear}(P,\mathcal M,q,T)$ mean that the selected occurrence's register/CPSR dependencies are not reserved by older executable tasks. Let $\mathrm{retireOldest}(q,T)$ assert that a MEM-stage task may retire with the required architectural address/cursor coherence. These are side conditions with explicit intended meanings; their **full phase-sensitive definitions**, including branch flags, are given operationally in `MachineRoundCore.v:163--232`, `ComparisonRound.v:35--114`, `CfgRound.v:24--79`, and `BranchFlagDependencies.v`. They may not be replaced in a formal refinement by an arbitrary uninterpreted predicate.

For *a task that is not the uniquely selected retiring task*, the normal phases have rules

$$\frac{\varphi=\mathsf{MissFI}}
{P,\mathcal M\vdash T\xrightarrow{\mathsf{slot}}T[\varphi:=\mathsf{DI}]}
\quad\textsc{S-MissReady},\tag{S1}$$

$$\frac{\varphi=\mathsf{DI}\quad\mathrm{decodeOldest}(q)=T\quad
\mathrm{clear}(P,\mathcal M,q,T)}
{P,\mathcal M\vdash(q,T)\xrightarrow{\mathsf{slot}}(q,T[\varphi:=\mathsf{EX},R_{\rm saved}:=\mathrm{capture}(q,T)])}
\quad\textsc{S-Decode},\tag{S2}$$

$$\frac{\varphi=\mathsf{DI}\quad(\mathrm{decodeOldest}(q)\ne T\ \lor\ \neg\mathrm{clear}(P,\mathcal M,q,T))}
{P,\mathcal M\vdash(q,T)\xrightarrow{\mathsf{slot}}(q,T)}
\quad\textsc{S-Stall}.\tag{S3}$$

For admitted numeric and comparison operations, the EX stage computes and buffers results from **saved operands**, not from a newer register file:

$$\frac{\varphi=\mathsf{EX}\quad P(\mathrm{addr}(T))=i\quad
   \mathrm{eval}_{\mathcal M}(i,R_{\rm saved})=W'}
{P,\mathcal M\vdash T\xrightarrow{\mathsf{slot}}T[\varphi:=\mathsf{MEM},W:=W']}
\quad\textsc{S-Execute}.\tag{S4}$$

For branches, this rule is *specialized*: the branch condition is decided at DI after the required flag-dependency check, the target is buffered into the task, and EX then advances that buffered decision to MEM; it does not reread newer flags or redirect the fetch cursor prematurely (`CfgRound.v:55--70`, `BranchControlEffects.v`). For comparisons the stored flag update is committed at retirement (`ComparisonRound.v:72--91`, `MachineComparisonCommit.v`).

Finally, for the selected oldest MEM task, apply the relevant architectural rule (A1)--(A4), replace its slot by $\mathsf{OldDone}$, and emit $\mathsf{RetireObs}(\mathrm{occ},pc',\kappa_{\rm saved})$. Another slot cannot retire in the same round (`CfgRound.v:24--55,71--79`; `MachineRoundCore.v:260--310`). A branch's target-redirection and flush are applied **at the specified control publication boundary** (`CfgRound.v:79--98`), not automatically at EX. Reusable slots retain the source's priority ($\mathsf{OldDone}$ before $\mathsf{Ready}$).

These rules describe the individual stage transitions. **Their coordinated simultaneous publication is a separate rule below**: all slot decisions inspect the same incoming $q$; results are not sequentially forwarded between slot updates. This is vital for saved flags, register dependencies, the single-issue port, and at-most-one retirement.

## 3.3 Issue a new occurrence while other slots advance

Let $j$ be the chosen reusable slot, if any. The issue judgment reads $p=\mathrm{fetchpc}(q)$, **not necessarily $pc(a)$**, because several occurrences may already be in the pipeline.

When there is no reusable slot, no fresh occurrence is issued. When $P(p)=\bot$, no fresh access occurs, although existing tasks may continue advancing; absence of a fetch instruction is **not** alone a drained terminal state (`ComparisonRound.v:55--70`; `CfgMaximalExecution.v:13--15`).

For $P(p)=i$ admitted by $\mathcal M$, we have

$$
\frac{P(p)=i\quad \mathrm{issueable}_{\mathcal M}(i,p,q)\quad
  \mathcal M\vdash\kappa\xrightarrow{\mathsf{fetch}(p,h)}_{C}\kappa'
  \quad j=\mathrm{reuse}(q)}
{P,\mathcal M\vdash q\xrightarrow{\mathsf{issue}(j,p,h)}
  (T_{j},\kappa',\nu_i+1,\nu_r+[\neg h])}
\ \textsc{S-Issue},\tag{S5}
$$

with new occurrence $(\nu_i,p)$, $T_j.\varphi=\mathsf{DI}$ for a hit and $\mathsf{MissFI}$ for a miss. For a miss the prepared request is $(\nu_r,\mathrm{owner}=0,\mathrm{arrival\ placeholder},s_{\mathcal M})$; for a hit there is no request. The placeholder arrival is **overridden by the actual external resource clock** in the completed round. This matters because the source core retains a legacy embedded LR clock that is not the authoritative arrival (`MachineRoundCore.v:241--285`; `MachineServiceEvents.v:9--19`).

The notation on the right of (S5) is the **issue result**, not the whole new core; all unchanged fields and already active slots are subsequently included by publication. The fresh issue is forbidden when a selected control occurrence is pending under the source's control gate (`CfgRound.v:79--113`).

## 3.4 Synchronized core round

Write

$$P,\mathcal M\vdash\langle a,q\rangle\xRightarrow{m,\omega,\lambda}_{\!\mathrm{core}}
\langle a',q'\rangle,$$

where $m\in\{\bot\}\cup\mathsf{Req}$ is an optional fetch request, $\omega$ is a list of observations (possibly containing **both** a fetch and a retirement observation), and $\lambda\in\{\mathsf{NoAccess},\mathsf{Hit},\mathsf{Miss}\}$ is a *coarse timing class*. Its rule is

$$
\frac{\begin{gathered}
 j=\mathrm{reuse}(q)\qquad k=\mathrm{oldestDI}(q)\qquad h=\mathrm{selectedMEM}(a,q)\\
 \mathrm{Issue}_{P,\mathcal M}(a,q,j,I)\qquad
 \bigwedge_{i=0}^{2}\mathrm{Advance}_{P,\mathcal M}(a,q,k,h,i,O_i)\\
 \mathrm{Retire}_{P,\mathcal M}(a,q,h,O_0,O_1,O_2,a',W)\\
 \mathrm{Publish}_{\mathcal M}(q,I,O_0,O_1,O_2,W,q',m,\omega,\lambda)
\end{gathered}}
{P,\mathcal M\vdash\langle a,q\rangle\xRightarrow{m,\omega,\lambda}_{\mathrm{core}}
\langle a',q'\rangle}
\quad\textsc{CoreRound}.\tag{S6}
$$

The premises are **not arbitrary semantic axioms**. They abbreviate the finite cases (S1)--(S5), the following *explicit publication conditions*, and the admitted branch/control cases:

1. All issue/slot/retirement decisions are computed from the **same incoming** $a,q$; they are published together. The selected reuse slot receives $I$, otherwise each slot receives its own $O_i$; no second issue or retirement is permitted.
2. The new register file is the retirement's committed register file, if there is a retirement, or the old register file otherwise; the architectural state either stutters or changes by (A1)--(A4). The branch flush/redirect is applied at control retirement, with the source's specified preservation of already published observations.
3. $\nu_i$ increments iff an occurrence is issued; $\nu_r$ increments iff that occurrence missed. The new cache is exactly the issue cache if an access took place, otherwise the old cache. The request identifier is $\nu_r$ and has the model's size $s_{\mathcal M}$.
4. $\omega$ is the fetch-observation singleton (when issued), concatenated with the retirement-observation singleton (when retired), in that order. The class is $\mathsf{Miss}$ iff $m\ne\bot$; otherwise it is $\mathsf{Hit}$ iff a fetch observation occurred; otherwise $\mathsf{NoAccess}$.
5. If any admitted structural check fails (`Unknown`), (S6) has **no successfully prepared successor**. This is not a permitted silent transition, and it is not a mathematical assertion that the physical processor deadlocks. Progress must be separately established on reachable admitted states.

This is an **explicitly structured relational specification**, but it is not yet a complete source-independent formal language for the complicated branch/scheduler subrelations. To replace the executable preparation in a fully abstract mathematical foundation, the indicated `Advance`, `Retire`, `Issue`, and `Publish` premises must be expanded into exhaustive syntax-directed cases and independently compared with the machine's intended architecture. A finite-case equivalence theorem for those subjudgments is **not contained** in the inspected source evidence. We deliberately do not conceal that limitation.

# 4. The resource semantics: two different instantiations

The core round emits an optional request $m$ before its service time is known. The service is *blocking at the round boundary*: the prepared $a',q'$ is published as the completed round once that request's service step is admitted.

The full request has fields $(\mathrm{id},\mathrm{owner},a,s)$, where $a$ is the actual external arrival. The service event $\epsilon(m)$ is $\mathsf{Idle}$ or $\mathsf{Request}(s)$. The timing class $\lambda$ remains a separate, coarser object.

## 4.1 Raw LR resource: departures and a separate service contract

An LR observation state is $r=(t,b)$, with rational clock $t$ and busy-period accumulator $b$. Fix $\Theta\ge0$, $\rho>0$, indexed departure relation $D(k,f)$, and delivered-service functions $d_k(u)$. For this model write

$$\mathcal R_{LR}=(\Theta,\rho,D,d).$$

The **raw** service rules are

$$
\frac{m=\bot}
 {\mathcal R_{LR}\vdash (t,b)\xrightarrow{\mathsf{Idle},\,1}_{\mathrm{srv}}(t+1,b)}
\quad\textsc{LR-Idle},\tag{L1}
$$

$$
\frac{m=(k,owner,t,s)\quad D(k,f)\quad
  t'=\max(t+1,f)\quad b'=\mathrm{extend}_{\rho}(b,t,s)}
 {\mathcal R_{LR}\vdash (t,b)\xrightarrow{m,\,t'-t}_{\mathrm{srv}}(t',b')}
\quad\textsc{LR-RawRequest}.\tag{L2}
$$

The raw request rule requires **an actual departure witness** but does *not* include the claimed LR deadline inequality as a constructor premise (`MachineResourceTrace.v:12--18`). It is not, by itself, a total service scheduler. The full request's arrival is the pre-round external clock, and the block extension is computed from that same clock.

For a generic bounded-execution theorem, fix the **coherent resource contract** $\mathsf{Coh}_{LR}(P,\mathcal M,\mathcal R_{LR},\sigma_0)$ as a separate hypothesis over *initialized reachable coherent histories*. It includes: (i) global indexed service accounting, (ii) FIFO indexed order, (iii) a pending-service guarantee for the owner of a newly generated request, and (iv) delivery-to-departure existence, uniqueness and completion not before the incoming clock. This is a **rich behavioral assumption**, not merely the scalar recurrence. The exact Rocq record is `machine_coherent_resource` (`MachineLRCoherent.v:55--70`).

Under this contract, the existing source theorem `cfg_resource_round_service` proves that each admitted raw round of a coherent prefix refines to `lr_service_step`; the latter's request constructor contains *service curve and completion* premises, not an assumed final WCET bound (`CfgLRResourceRefinement.v:16--59`; `LRSemantics.v:40--58`). The contract is not established by certificate checking. Its consistency and realization by a specific raw indexed scheduler have not been independently shown here.

**Nonvacuity warning.** The existence of a model satisfying $\mathsf{Coh}_{LR}$ is a distinct question from the validity of $\mathsf{Coh}_{LR}\Rightarrow\mathrm{WCETBound}$. The operational RR result below is a separate trace semantics, not a proof that RR satisfies every field of this indexed raw contract.

## 4.2 Operational RR: unit-grant rounds and finite completion

Let the selected client be $k_*$, the finite duplicate-free population be $J$ (containing $k_*$), and the request amount be $u\in\mathbb N_{>0}$. The resource state is $(n,h,Q)$, with integer clock $n$, previous selected-request completion $h$, and an ordered rotation $Q$, initially $(0,0,J)$. Other-client readiness is a fixed but arbitrary function $\mathsf{others}:\mathbb N\times J\to\{0,1\}$.

For an active target request, the pending predicate at grant cycle $n$ is

$$\mathsf{pending}_n(j)=[j=k_*]\lor\mathsf{others}(n,j).\tag{R0}$$

A **grant** selects the *first eligible* member in the current rotation $Q=A\cdot j\cdot B$, and rotates to $Q'=B\cdot A\cdot[j]$; the clock advances by one. When $j=k_*$ it decreases the target's remaining units by one; otherwise the target remains pending. Repetition until $u$ target grants defines an RR completion boundary $f$ and continuing rotation $Q'$ (the source implements this finite repetition in `rr_step` and `rr_serve`: `RoundRobinResource.v:10--24,186--203`). The target is always pending during its own request, so a nonempty duplicate-free population containing it ensures progress. No fairness assumption about $\mathsf{others}$ is needed.

The *complete blocking service step* for an idle core round or an RR fetch is then

$$
\frac{m=\bot}
 {\mathcal R_{RR}\vdash(n,h,Q)\xrightarrow{\mathsf{Idle},\,1}_{\mathrm{srv}}
   (n+1,h,Q)}\quad\textsc{RR-Idle},\tag{R1}
$$

$$
\frac{m=(k,owner,n,s)\quad s=\mathsf q(u)\quad
 (n,h,Q)\xRightarrow{\mathrm{RR\ grants}\ (u)}(f,Q')\quad n'=\max(n+1,f)}
 {\mathcal R_{RR}\vdash(n,h,Q)\xrightarrow{m,\,n'-n}_{\mathrm{srv}}
   (n',f,Q')}
\quad\textsc{RR-Fetch}.\tag{R2}
$$

The grant-run premise includes the source's `rr_fifo` conventions for the previous completion $h$ and the persistent rotation. A new request starts at the current RR clock, not at a newly reset server. The judgment in (R2) is therefore **schematic unless the grant-run definition includes those exact FIFO/last-completion clauses**; the source-level precise constructor is `rr_machine_service` with `rr_fifo [(now,units)] others last target order` (`RoundRobinMachineService.v:10--21`). The converted request size $\mathsf q(u)$ is the natural-to-rational embedding. **This RR service relation consumes the existence/amount of the fetch request, not its emitted request identity or owner**; the source `machine_rr_requested` likewise turns the optional prepared request into a Boolean (`MachineRoundRobin.v:11--20`). Hence (R2) must not be advertised as an identity-preserving *indexed* RR departure adapter. If necessary one can conservatively take (R2)'s grant-run meaning *exactly* from this source constructor; proving it coincides with an independent grant-level SOS is then a separate lemma.

The source proves total existence of service successors on duplicate-free populations containing the target (`rr_machine_service_total`, lines 23--33), and a one-way RR-to-LR embedding at $\Theta=|J|-1$, $\rho=1/|J|$ (`rr_machine_service_embeds`, lines 40--92). It also proves constructive **program-level** RR termination for accepted finite certificates (`CfgRoundRobinExistence.v:11--26`). None of these is a proof of the stronger indexed `machine_coherent_resource` contract; the direct RR route does not require it.

# 5. The complete machine step (one judgment)

The auxiliary core judgment (S6) and the appropriate service judgment (L1)--(L2) or (R1)--(R2) are embedded in **one** complete operational rule:

$$
\frac{\begin{gathered}
 P,\mathcal M\vdash\langle a,q\rangle\xRightarrow{m,\omega,\lambda}_{\rm core}
     \langle a',q'\rangle\\
 \mathrm{bindArrival}(m,\mathrm{clock}(r))=\widehat m\\
 \mathcal R\vdash r\xrightarrow{\widehat m,\delta}_{\rm srv}r'
\end{gathered}}
 {P,\mathcal M,\mathcal R\vdash\langle a,q,r\rangle
     \xrightarrow{\omega,\delta}\langle a',q',r'\rangle}
\quad\textsc{Round}.\tag{O1}
$$

`bindArrival` leaves $\bot$ unchanged; for a request, it preserves emitted identity, owner and size while replacing the placeholder arrival by $\mathrm{clock}(r)$. In the source this is precisely `machine_service_request` (`MachineServiceEvents.v:9--19`) and its identity/arrival lemmas. The resource type determines $\mathrm{clock}(r)$: rational LR clock, or natural RR clock embedded into rationals for comparisons. The cost $\delta$ is the actual difference of external resource clocks; both profiles advance by at least one unit per complete round. A single $\omega$ can include a new fetch and an older retirement.

**There is no timed transition for `Unknown`.** If a source-level preparation function returns `RoundCoreUnknown`, the executable relation does not admit a normal successful step. That must be handled by supported-program admission and progress proofs, not by interpreting unknown as an infeasible successor or as a physical deadlock. No timing-graph or certificate information is part of (O1).

**Clock/phase qualification.** The current formal core state contains a historical internal LR-service component retained through publication. In (O1) the externally threaded resource state $r$ controls arrivals and elapsed time. A correspondence proof must therefore show how the mathematical $q'$ relates to the source's `machine_round_prepared_after` (which retains that internal field). Simply identifying $q$ with a model using only the external clock would lose a source field.

# 6. Executions, endpoints, maximality, and time

Let $\xRightarrow{\Omega,T\!*}$ be the finite closure of (O1), with observation-list concatenation and additive elapsed time:

$$
\frac{}{P,\mathcal M,\mathcal R\vdash \sigma
     \xRightarrow{[],0\!*}\sigma}\quad\textsc{Trace-Empty},\tag{T0}
$$

$$
\frac{P,\mathcal M,\mathcal R\vdash\sigma_0\xRightarrow{\Omega,T\!*}\sigma
 \quad P,\mathcal M,\mathcal R\vdash\sigma\xrightarrow{\omega,\delta}\sigma'}
 {P,\mathcal M,\mathcal R\vdash\sigma_0
    \xRightarrow{\Omega\cdot\omega,T+\delta\!*}\sigma'}
 \quad\textsc{Trace-Snoc}.\tag{T1}
$$

Initial conditions fix $a_0$ in the admitted register/flag region; three **reusable Ready** slots; zero issue and request counters; cold instruction cache; fetch cursor equal to source entry; and the resource's own initial clock/state (`MachineRoundCore.v:318--321`; `CfgFiniteCertificate.v:162--165`; `LRSemantics.v:63--65`; `RoundRobinMachineService.v:10--14`).

Define a *running* configuration by $P(pc(a))\ne\bot$; a trace is **maximal** when the chosen source-execution relation has no further one-round extension. Define the **declared drained exit** by

$$
\begin{aligned}
  P(pc(a))&=\bot, & pc(a)&=pc_{\rm exit},\\
  \mathrm{drained}(q)&=\mathsf{true}, & \mathrm{fetchpc}(q)&=pc_{\rm exit}.
\end{aligned}\tag{T2}
$$

This matches the conclusion's shape in `CfgMaximalExecution.v:13--15`. **Absence at the architectural PC alone is not defined as the declared drained exit**. The existing running-trace constructors have a *source-present* premise for a further step; maximality is therefore relative to that source-running relation, not necessarily to every idle resource transition the resource model could perform after the program has finished (`MachineResourceTrace.v:71--85`; `MachineRoundRobin.v:40--49`).

If $t_0=0$ is the initial external resource clock, $T$ equals its final clock in either profile (interpreting the RR natural clock as rational). Generally, if $t_0\ne0$, $T=t_f-t_0$, not $t_f$.

**No circular definition.** Neither (O1), the initial region, the running relation, the final-state predicate, nor the finite-trace closure refers to certificate acceptance, the claimed bound $B$, graph capacities or a pre-assumed value of $T$. Thus the desired WCET conclusion is not placed inside *this proposed* admissibility predicate. This does not by itself settle whether the separate LR contract contains an independently realizable service model.

# 7. Elementary mathematical consequences of the rules

**Proposition 7.1 (Nonnegative elapsed time).** Every finite derivation under (O1) has $T\ge0$; every nonempty derivation has $T\ge$ its number of complete machine rounds.

*Proof.* In (L1) and (R1) the clock increments by one. In (L2), $t'=\max(t+1,f)\ge t+1$; in (R2), $n'=\max(n+1,f)\ge n+1$. Consequently every (O1) step has $\delta\ge1$. Induction on (T0)--(T1) sums these inequalities. $\square$

**Proposition 7.2 (One round has a common structural origin).** Every (O1) step has a single core-round derivation producing both its optional full request and its observations; if the core issues a miss, the service step consumes its rebased request with the **same** identity, size and owner. Its coarse label is $\mathsf{Miss}$. Otherwise the service step is idle, with class $\mathsf{Hit}$ or $\mathsf{NoAccess}$.

*Proof.* Invert (O1). The only source of $\widehat m$ is the single `bindArrival` premise; it preserves identity, size, and owner. Invert the publication cases in (S6): `Miss` holds exactly when its optional request is present; a request-free round has the idle service case. There is no independent selection of a request or unrelated graph class. $\square$

**Proposition 7.3 (Architectural projection).** Suppose the exhaustive staged premises of (S6) satisfy the explicit retirement discipline of Section 3. Then the architectural component of each (O1) step either stutters or takes one retirement step (A1)--(A4), and at most one retirement observation occurs per round.

*Proof.* Invert the `Retire` and `Publish` premises in (S6). If no MEM task is selected, publication keeps $a'=a$. Otherwise exactly one admitted oldest task retires, so the architectural update is the corresponding instruction rule and one retirement observation is emitted. The at-most-one condition is a side condition of `Publish`; publication does not combine two retirement results. $\square$

**Qualification.** Propositions 7.2--7.3 follow from the **candidate SOS as defined**. They do not imply that the existing executable `cfg_prepare` implements all of (S6) without the additional source-to-SOS correspondence described below.

# 8. Relation to WCET certification (not part of the execution rules)

Only **after** the operational semantics has been fixed do we introduce a certificate checker. A sound certificate induces an abstract-coverage relation and a timing graph $G=(V,E)$ with matrix $A$, balance $b$, edge charges $c$, and capacities $u$. The desired mathematical bridge is

$$
\begin{gathered}
\mathsf{Accepted}(P,\mathcal M,C,B)\quad\land\quad
 P,\mathcal M,\mathcal R\vdash\sigma_0\xRightarrow{\Omega,T\!*}\sigma_f\\
\land\quad\mathsf{Initial}(\sigma_0)\quad\land\quad
 \mathsf{Coh}_{LR}(\mathcal R)\ \text{(for generic LR only)}\\[2pt]
\Longrightarrow\quad
\exists x_\tau\in\mathbb N^E:
\quad Ax_\tau=b,\quad 0\le x_\tau\le u,\quad T\le c^\top x_\tau\le B,
\end{gathered}\tag{W1}
$$

where completion at the declared exit is separately required or derived by progress/maximality. This is an **intended theorem schema**, *not an established theorem about the newly defined SOS*. Its point is to keep the reference transition system logically independent of the certificate and timing-graph evidence.

The identity-bearing request, LR service event, and timing label must be distinguished. For one prepared round, define the projections

$$\widehat m=\mathrm{Req}_t(\pi),\qquad
\epsilon=\mathrm{ServiceLabel}(\pi),\qquad
\lambda=\mathrm{TimingClass}(\pi).\tag{W2}$$

The graph needs the **last**, not the full request identity. But the service refinement needs the request's id/owner/arrival/size and global history. The source proves these typed projections separately (`MachineResourceTrace.v:44--62`; `MachineServiceEvents.v:9--43`; `CfgLRGraph.v:36--65`). The source's aggregate `cfg_resource_to_cfg` additionally establishes a matched coherent LR trace, timing path, flow prefix, and cumulative clock/charge comparison **under its explicit coherent-resource and checked-evidence premises** (`CfgLRResourceRefinement.v:154--202`). There is no proof that a graph's `LocalCacheMiss` label equals an entire request record.

# 9. Mathematics-to-Rocq correspondence audit

This audit distinguishes **identical source definitions**, **one-way established implications**, and **newly proposed reference-rule correspondences**.

For auditability, each entry below separates source identity, established conclusion, and limitations. The references identify the exact archived files; their mathematical interpretation must still be checked.

**Program and architectural state.** Sources: `AssemblyValueSemantics.v:8--44` and `AssemblyOrderSemantics.v:8--45`. The source constructors and option-valued semantics were inspected. Rules (A1)--(A4) are a proposed mathematical reformulation; no independently established equivalence with all admitted instruction cases has been identified.

**Static machine model and three-slot core.** Source: `MachineRoundCore.v:17--73`. The reference specification respects the three slots, dynamic occurrence counters, cache, and the distinction between the externally threaded service clock and the legacy internal field.

**Instruction-cache LRU.** Source: `CacheLRU.v:22--61`. Its exact concrete age-map update matches (C1) with immutable address-valued cache payload; it is distinct from the conservative must-cache abstraction.

**Pipeline phases and publication.** Sources: `MachineRoundCore.v:163--320`, `ComparisonRound.v:35--114`, and `CfgRound.v:24--129`. Executable phase transitions exist, but an independently defined, exhaustive relational scheduler/branch semantics and its full correspondence proof are **not established** by the inspected sources.

**Architectural projection.** Result: `CfgRound.cfg_prepare_architectural`, `CfgRound.v:174--191`. **Established one way:** successful `cfg_prepare` implies architectural stutter or `order_step`; neither converse nor full simulation of the proposed SOS follows from it.

**Request identity and service/timing projections.** Sources: `MachineServiceEvents.v:9--43,95--106` and `MachineResourceTrace.v:44--62`. The source preserves emitted id, owner and size, rebases arrival to external clock, and classifies the round. A timing class is **not** an identity-bearing request.

**Raw LR round and trace.** Source: `MachineResourceTrace.v:12--18,64--85`. The constructors use actual departures; they do **not** contain `lr_service_step` as a premise.

**Raw LR to coherent LR step.** Result: `CfgLRResourceRefinement.cfg_resource_round_service`, `CfgLRResourceRefinement.v:16--59`. This is established **conditionally** on `machine_coherent_resource` and a coherent prefix; certificate acceptance does not discharge the resource contract.

**Operational RR and LR projection.** Sources: `RoundRobinMachineService.v:10--52` and `MachineRoundRobin.v:33--70`. RR service preserves rotation/last completion and has a proved RR-to-LR *observed-step* projection. This does not construct an identity-preserving indexed raw-resource contract.

**Constructive RR existence.** Results: `CfgRoundRobinExistence.v:11--26` and `CfgRoundRobinTermination.v:63--104`. The archived theorem constructs a finite maximal operational RR execution without assuming its existence. It refers to the **source** `cfg_prepare` trace, not to the independent proposed SOS.

**Machine-to-CFG/flow composition.** Results: `CfgLRGraph.v:36--65` and `CfgLRResourceRefinement.v:154--202`. These prove source-semantics correspondence under accepted evidence and stated LR assumptions; not equivalence between independent SOS and source semantics.

**Independent SOS to executable correspondence.** No theorem of this full generality was identified in the inspected dependency path. **Open specification/refinement obligation**, not permission to infer equivalence from theorem names.

## 9.1 Precisely what would a refinement theorem require?

Let $\to_{\rm SOS}$ be (O1), $\to_{\rm exec}$ the completed-round source relation (`cfg_prepare` plus admitted LR or RR service), and $\approx$ relate reference states to source states without erasing issue/request identities or authoritative service clocks.

For **implementation soundness**, the direction is

$$
\sigma\approx s\ \land\ s\to_{\rm exec}^{\omega,\delta}s'
 \ \Longrightarrow\ \exists\sigma':\sigma\to_{\rm SOS}^{\omega,\delta}\sigma'\ \land\ \sigma'\approx s'.\tag{Ref-Sound}
$$

For **coverage of all reference executions** (if the WCET theorem is advertised for all mathematical SOS executions), one needs the converse direction, or a suitable trace-refinement argument:

$$
\sigma\approx s\ \land\ \sigma\to_{\rm SOS}^{\omega,\delta}\sigma'
 \ \Longrightarrow\ \exists s':s\to_{\rm exec}^{\omega,\delta}s'\ \land\ \sigma'\approx s'.\tag{Ref-Complete}
$$

The directions have **different scientific meanings**. Proving only (Ref-Sound) would establish that executable runs respect the proposed SOS, but would not, by itself, extend a certificate bound established over executable runs to every SOS run. Likewise, (Ref-Complete) could establish coverage for the stated mathematical machine if the source bound is already proved, but does not establish that the executable transitions are themselves intended processor behavior. A bisimulation would be stronger than either requires when the semantics admit stuttering or different internal labels.

There is no basis to infer either implication solely from `cfg_prepare_architectural`, abstract successor coverage, or checker acceptance: those results address different interfaces. Moreover, for generic LR, a *history-sensitive* relation is necessary to carry request-id indices, departure/serviced histories and the busy-period accumulator; a memoryless product-state relation may be insufficient. For RR, correspondence must preserve the rotation and previous completion boundary.

## 9.2 Shortcut and vacuity checks

The source-level record `machine_coherent_resource` assumes a pending-service and completion obligation **for every qualifying reachable coherent request**; this is not syntactically a premise $T\le B$ or `Terminated`, but it provides a significant progress property. The paper must not attribute it to the certificate checker. The operational RR resource supplies a separate execution existence theorem without taking this generic record as a premise (`CfgRoundRobinExistence.v:11--26`). The independent SOS above also does not encode $B$ in its transition rule, which avoids a particularly direct circularity; that fact **does not** certify adequacy relative to a physical processor or guarantee that the proposed SOS is realized by the source.

# 10. Decisions and next actions

**D1: Adopt a single main timed judgment** $P,\mathcal M,\mathcal R\vdash\sigma\xrightarrow{\omega,\delta}\sigma'$ for the *mathematical presentation*, with internal structural/resource premises; do not treat a successful preparation-function equality as a free-standing complete machine transition.

**D2: Preserve the complete source semantics.** Architectural instructions retire; the three slots advance from one incoming core; a miss generates exactly one indexed request; a fetch and a retirement may occur in the same normalized round. The external LR/RR clock controls service, not the historical core service field.

**D3: Do not overclaim source correspondence.** The reconstructed relational rules are **candidate specifications**. The verified WCET bounds currently apply to the source operational semantics. A journal that defines (O1) as an independently different execution model must either prove the required refinement directions or restrict its theorem claims to source-equivalent executions via a fully transparent definition.

**D4: Do not create new Rocq proof tasks until the reference semantics is approved.** First independently review the source instruction/control rules, arbitration and phase updates, LRU policy, and LR/RR time assumptions. Then decide whether the article should use (a) a source-equivalent relational presentation, minimizing new proof obligations, or (b) an independently authoritative SOS, requiring explicit adequacy/refinement proofs. The two approaches must not be silently mixed.

**D5: Resume the WCET theorem only after this choice.** Then use the existing execution-to-flow reconstruction and validate its premises against the selected operational semantics; handle strong duality/TU and checker complexity as separate mathematical foundations, not as transition rules.

# Source inventory and audit limitations

**Primary inspected formal sources:** `AssemblyValueSemantics.v`, `AssemblyOrderSemantics.v`, `AssemblyOrderSource.v`, `MachineRoundCore.v`, `ComparisonRound.v`, `CfgRound.v`, `CacheLRU.v`, `MachineServiceEvents.v`, `MachineResourceTrace.v`, `MachineLRCoherent.v`, `LRSemantics.v`, `CfgLRResourceRefinement.v`, `MachineLRObserved.v`, `MachineLRCoherentObserved.v`, `CfgLRCoherentProgress.v`, `RoundRobinResource.v`, `RoundRobinFIFO.v`, `RoundRobinMachineService.v`, `MachineRoundRobin.v`, `CfgRoundRobinProgress.v`, `CfgRoundRobinExistence.v`, `CfgRoundRobinTermination.v`, `CfgMaximalExecution.v`, `CfgLocalClosure.v`, and `CfgFiniteCertificate.v`.

**Not performed:** original thesis/Haskell pipeline correspondence; full branch phase-by-phase machine equivalence; full bidirectional SOS/Rocq refinement; new Rocq compilation; all-transitive-assumptions replay; hardware validation; a new Word32-memory SOS. The independent source in the 25 November package is adequate to identify these limits, but it is not evidence that they were already discharged. This is a mathematical draft and source audit, not a theorem-prover certificate.
