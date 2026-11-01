# Calculational pipeline soundness audit

Assessment date: 2026-10-30. The assessed commit is
`f9d213046d2c6bbf0f5b95d2eb896773f4da96aa`, whose tree is
`1974fdcecf25453d7c3232e5aac334698c07fd3a`. This is exactly the reviewed v21
prepared tree. The working tree was clean before this audit. The audit changes
documentation, source-package document listings and validation records; it
changes no executable semantics,
tests, certificate fields, model identity or default checking mode.

The existing resource, scheduler and LR arguments compose for the declared
blocking LR model. Two explanatory steps needed to be made explicit: the
observation boundary of the pipeline containment claim, and preservation of a
coherent continuation under permitted numeric widening. The derivations below
supply those steps without an additional machine premise. No implementation
mismatch was demonstrated by this audit.

## Carriers, observations and the formerly untyped containment statement

Fix a supported source program, its read-only instruction image `I`, the
initialization contract, the single active local core and a constant LR
contract `(Theta,rho)`, with unit fetch requests. The concrete interpretation
uses 32-bit words, register maps, word-memory maps, concrete LRU instruction
caches and the declared in-order blocking pipeline. Its actual request history
satisfies the supplied LR finish inequalities. Concrete objects here are
mathematical objects; the analyzer need not run or enumerate them.

The following carriers have different roles:

| Carrier | Elements and observations |
| --- | --- |
| `Q` | Actual machine configurations of this declared model: architectural words, concrete cache, actual pending instructions and operands, clock and service history. `Run(Q)` consists of their admitted executions from the loader. |
| `A` | Admitted abstract CPU alternatives with source location and calling context, coordinated resource products and one complete calculated pipeline continuation. Normalized alternatives quotient clock origins and occurrence names. |
| `X_e` | Concrete resource valuations at ownership event `e`: the current or historical register/data maps, operands, effects and cache to which that event refers. Event tags retain the owner and occurrence; they do not require physical and calculated stage labels to agree. |
| `A_e` | The existing resource-domain products used by that event, with their calculated ownership frame. These are projections of `A`, not additional implemented domains. |
| `O` | Completion observations `(location, context, occurrence, architectural words, elapsed time)`. Occurrences are matched by address and issue order, not by equality of absolute serials after normalization. |

The concrete collecting order is subset inclusion. Resource approximation is
inclusion of concretizations, with the positional meanings of storage,
projections and unreachable from the
[domain contract](INVARIANT_DOMAIN_CONTRACT.md). The outer abstract collecting
construction is `P(A)` with union. Supplied numeric coverage uses the sufficient
product predicate `stateIncludedFor`, rather than literal inclusion of abstract
state names or the legacy structural `Ord` instances. Timing observations use
the ordinary order on nonnegative elapsed times; elapsed cost is never an order
for selecting a pipeline continuation.

For an ownership event, let `gamma_e : A_e -> P(X_e)` apply the declared resource
concretizations at the respective ownership points. Registers and buffers
contain concrete words in their value meanings; saved comparison projections
have their separate selected-relation meanings; a cache supplies must-age
promises over `I`. Historical task snapshots are not identified with current
resources. The ownership conditions in the next section relate the components.

For a resource operation, the correctly typed containment claim is

```text
T_e  : P(X_e) -> P(X_e')             (pointwise concrete resource operation)
T_e# : A_e -> P_fin(A_e') + Unknown (implemented calculated resource operation)

T_e(gamma_e(a)) subset union { gamma_e'(b) | b in T_e#(a) }.
```

The equation applies when the operation succeeds. `Unknown` leaves the
obligation undischarged; it does not denote an empty concrete result. An empty
result is justified only by the established infeasibility calculation. The
usual containment-composition law applies when the output and input ownership
interfaces agree. For instance, EX consumes the buffer established by DI;
MEM uses that buffered effect with current committed memory.

There are also two different pipeline operations:

```text
T_round  : P(Q) -> P(Q)               (one actual blocking round)
T_round# : A -> P_fin(A) + Unknown    (one calculated stage-vector update)
T_o#     : A -> P_fin(A x N x N) + Unknown
                                      (selected completion, elapsed, charge).
```

`T_o#` includes the existing import, selected completion and export operations.
`T_round#` denotes the stage-vector update lifted to the continuation component
of an alternative, before instruction-boundary normalization.
The old phrase "for a stage operator T" did not specify which of these
operations it meant. In particular, we do not claim
`T_round(Gamma(a)) subset union Gamma(T_round#(a))` for an interpretation
requiring identical actual and calculated stages after one round. A real hit
and a conservative calculated miss need not satisfy that relation. This is
not an implementation failure.

The timing claim instead concerns matching selected completions and complete
execution. Let `H` be a sequence of the existing calculated local evaluations,
coverage inclusions and representative changes. It is a proof index, not a new
runtime history representation. Lift its local clocks to one continuous clock,
and write `A_H` for its elapsed time. For its endpoint `a`, the observation
interpretation is

```text
Gamma_obs(a,A_H) = { o in O |
  o has the matching location, context and completed occurrence,
  o's architectural words satisfy the committed-resource meaning of a,
  0 <= elapsed(o) <= A_H }.
```

The timing component is the usual downward closure of a supplied upper bound.
Defining that interval does not prove an execution belongs to it. Sections
below derive both the existence of a covering `H` and the inequality from the
scheduler and LR recurrences. `Gamma_obs` is an **observation**, not the domain
on which to resume a pending pipeline: resources plus `time <= A_H` would lose
pending timing information. Local execution retains the full continuation in
`A`, and the proof retains the established event-order and LR induction.

Thus the complete statement is: for each admitted execution prefix ending at
a selected completion, there is a coherently covered calculated prefix `H`
whose endpoint observation contains it in `Gamma_obs(a,A_H)`. Extending that
prefix uses resource containment, exact continuation transport and the timing
calculation below. It does not assume the timing statement in the definition
of resource concretization.

## Resource calculations and ownership

For capacity `K=1024`, a must entry `(x,j)` asserts
`age_k(x) <= j < K`; absent blocks have concrete age `K`. The supported L2
capacity is zero. All cache copies have the same immutable image `I`.

For exactly known address `x`, concrete LRU access sets its age to zero and
increases another block's age by at most one. `updateCache` installs `(x,0)`,
increases each retained other age bound by one and drops out-of-capacity
promises. Consequently

```text
F_C,x(gamma_C(c)) subset gamma_C(F_C,x#(c)).
```

The exact address is a parameter to an abstract cache transformer. A matching
must entry implies a real hit. Lack of an entry gives no residency guarantee;
it does not prove absence. `mergeMustLRU` keeps common matching-word entries
with maximum age bounds, so `gamma_C(C) subset gamma_C(C join S)`. This
one-sided law holds even when `S` is a historical fetch snapshot. It proves
safe weakening of current promises, without a timing conclusion by itself.

The ownership argument is an induction from initialization:

1. A successful fetch uses the current cache and `nextpc`, allocates one
   immutable occurrence, and commits one access. FI miss completion is not a
   second access. An unavailable image word commits neither access nor request.
2. DI, including retries, imports current ordinary operands. PC is always
   `address(occurrence)+4`. Successful decode reserves its canonical input and
   explicit destination resources. At most one decode succeeds in a round,
   and its tested-clear resources are disjoint from existing reservations.
3. Reservations remain through ordered retirement. All ordinary numeric writes
   belong to their owner's reserved set, so a competing task cannot alter a
   reserved numeric input before its use. EX's buffer therefore contains the
   calculated scalar effect on the right operands.
4. MEM imports current committed registers and data memory, then applies the
   actual write set. Loads use current memory. Forgetting obsolete comparison
   projections and buffered load origins weakens facts; buffered reads cannot
   restore earlier state. Unique ordered writeback exports that result.
5. Conditional selection refreshes its comparison metadata; the selected oldest
   occurrence cannot have an older write interpose before its commit. Implicit
   PC/guard effects use these control rules, not the ordinary numeric-reservation
   argument. Control flush discards younger tasks while retaining issued cache
   effects and installs the computed target only at WB.
6. Retirement joins current instruction-cache information with the task's saved
   information. Export/import applies this same boundary after each instruction,
   inside grouped transfers and between separate transfers. Pending tasks,
   buffers, reservations and delays continue with it.

These facts identify where to apply the existing scalar, guard and memory
containment lemmas. They do not require all snapshot copies to denote one
instant. Source/CFG correspondence separately supplies the correct selected
instruction, guard alternatives and checked destination. The scheduler result
below supplies the access ordering needed to extend the cache argument through
fetch ahead, including accesses by instructions later flushed.

## Deriving timing containment without stage equality

Use logical rounds within an ordinary segment beginning with empty-slot
availability. `I_i,D_i,W_i` are issue, successful decode and WB rounds;
`h_i` is the extra FI-round bit and `R_i` the fixed reservation set. The
[scheduler derivation](FETCH_TIMING_ARGUMENT.md) establishes

```text
I_0 = 0,
I_i = max(I_(i-1)+1, W_(i-3)+1),
D_i = max(I_i+1+h_i, D_(i-1)+1, {W_j+1 | j<i, R_j intersects R_i}),
W_i = D_i+2.
```

Omit nonexistent predecessors. The equations use three slots, oldest-first
arbitration, one fresh fetch per round and unit EX/MEM transitions; they are
derived from the supported model, not assigned opcode constants. They imply
`I_(i+2) <= W_i` and `I_(i+3) = W_i+1`. Hence the fetch/retirement-join order is
`I0,I1,I2,J0,I3,J1,...`, independently of the hit/miss bits. Unavailable words
truncate the prefix identically. For a selected control at index `b>0`, the
previous ordinary retirement has issued through `b+1`; the fetch gate issues
nothing further. For `b=0`, only that control issues. Flush retains those cache
effects. The next segment has the same empty-slot availability.

Now apply cache containment along this independently established event order;
the actual cache has no operation at an abstract retirement join. It gives
`h_actual <= h_calculated`. Monotonicity of max/add then gives
`W_actual <= W_calculated`, and the common issued prefix gives
`M_actual <= M_calculated` for the number of misses through the compared WB.
This order of proof avoids assuming timing containment to justify cache
containment. Actual and calculated internal stages can differ throughout.

For actual arrival `a`, finish `f` and previous envelope `v`, the LR premise is

```text
v' = max(a+Theta,v) + s/rho,    f <= v',    0 < s <= 1,
next actual round = max(a+1,f).
```

Let `d=ceil(Theta+1/rho)>=1`. The
[joint LR induction](LR_COMPOSITION_ARGUMENT.md) defines proof-only `U`,
initially zero, advancing by one on a round without a real miss and by `d`
on a real miss. Maintaining **both** `a<=U` and `v<=U` gives

```text
v' <= max(U+Theta,U)+1/rho <= U+d,
max(a+1,f) <= max(U+1,v') <= U+d.
```

This does not assert `f-a<=d`. The actual envelope can exceed the actual clock
after an early response. Both `v` and `U` continue across control boundaries.

The calculated service checks its own `V<=A`, uses exact rational arithmetic
and outward rounding, and advances a new miss round by exactly `d`. At the
matching completion the two calculations therefore give

```text
actual time
  <= U_entry + W_actual + 1 + (d-1)*M_actual
  <= A_entry + W_calculated + 1 + (d-1)*M_calculated
   = calculated completion time,
```

provided `U_entry<=A_entry`, supplied initially and at each control boundary.
Extra calculated misses add nonnegative terms; no bijection between real and
calculated requests is needed. These are cumulative comparisons from a
consistent segment origin. Subtracting bounds at successive retirements of
different executions would not justify a local elapsed-time comparison.

## Supplied invariants, coherence and normalization

Representation admission checks shape and component membership. It does not
claim that every supplied annotation was generated by the producer. The local
proof instead preserves a witness for every execution already covered.

For a normalized alternative, let `kappa` be its retained calculated frame and
`V_j` its permitted numeric restrictions. The set of coherent resource
realizations has the form

```text
Gamma_res(a) = C_kappa intersect intersection_j inverseImage(pi_j, gamma_j(V_j)).
```

`C_kappa` expresses the ownership relationships established above: occurrence
identity, current versus historical resources, protected operands, pending
effects, and the shared instruction image at the corresponding event prefix.
It contains no assertion that actual time is below the calculated clock. It
also does not require the actual pipeline to occupy the calculated stages or
the record to have been produced by exact exploration. These relationships
concern concrete words and owners, not equality of interval endpoints.

`stateIncludedFor model a b` retains `kappa` and establishes
`gamma_j(V_a,j) subset gamma_j(V_b,j)` for each permitted numeric component.
Thus **the same realization** survives by monotonicity of intersection and
inverse image. Buffers, cache copies, stages, reservations, task costs, clocks,
occurrences and pending-effect ownership remain exact after normalization;
permitted numeric snapshot restrictions may widen. In particular,
widening a historical register interval need not widen its retained operand
buffer. The [domain contract](INVARIANT_DOMAIN_CONTRACT.md#inclusion-preserves-a-coherent-realization)
details all these comparisons.

For every actual execution, construct its covering calculated continuation by
induction: loader inclusion supplies the initial realization; matching resource
events preserve it; the checked successor reference preserves it by the
weakening lemma; normalization transports it. The scheduler/cache-prefix and
LR inductions continue on this same witness. Disconnected extra annotations
create no new executions of the source program, but still must pass all their
local checks. No reachability search over supplied annotations is necessary.

LR normalization uses a common **integer** clock translation. Since

```text
Phi(a+delta,v+delta,s) = Phi(a,v,s)+delta,
ceil(x+delta) = ceil(x)+delta                   (integer delta),
```

the service calculation, maxima, comparisons and clock differences commute
with it. `normalizeStateFor` shifts the pipeline clock, busy clock and every
stored arrival/finish. Durations and task costs stay fixed. Relative timestamps
can be negative; `materializeStateFor` chooses a nonnegative executable
representative. This offset is neither elapsed time nor a reset of service
history. Occurrence rank renaming preserves identities, relative order and
addresses, including target references; the next issue gets a fresh name.

Aligning each local representative with its predecessor therefore gives one
continuous calculated history, including its retained pending work. The
proof-only actual envelope and `U` can be translated with the same origin.
The optional TDM comparator instead admits period-two shifts; its separate
whole-pipeline timing theorem is outside this audit.

## Fixed-point and certificate interfaces

For a precise global fixed-point statement, let `Q_arch` contain the source
location, calling context, architectural register/data words and concrete
guard state at instruction boundaries. Let `pi_arch` project a coherent
resource realization onto those coordinates, and set
`gamma_arch(a)=pi_arch(Gamma_res(a))`. The program's admitted concrete
instruction/guard/control operations define
`Post_arch : P(Q_arch) -> P(Q_arch)`. Primitive resource containment at the
ownership interfaces, composed through the selected completion, establishes

```text
Post_arch(gamma_arch(a))
  subset union { gamma_arch(b) | b is a successfully computed successor of a }.
```

Source-derived control obligations determine which operations apply. Initial
coverage and every successor inclusion therefore give an inductive set
`Gamma_arch(I)=union_a gamma_arch(a)` containing the initial architectural
states. Fixed-point induction in `P(Q_arch)` yields architectural reachability
coverage, without a least supplied invariant or equality of abstract names.
This proof projection does not replace the full analyzer state. The preceding
simultaneous witness induction preserves a complete calculated continuation
for each covered execution. The scheduler/LR calculation on those continuations
then proves membership of each completion observation in `Gamma_obs`. A local
checker need not prove these general lemmas afresh, converge, unfold source
loops or invoke an optimizer.

For completion clocks `t_j` in the **same lifted calculated history**, the
ledger checks `q_j=max(t_j-t_(j-1),retiredTaskCost_j)`. Thus

```text
time(admitted complete execution)
  <= calculated complete elapsed time
   = sum_j (t_j-t_(j-1))
  <= sum_j q_j
  <= sum_e C_e*n_e
  <= B.
```

The consumer checks each arc charge against its computed ledger and reconstructs
`C_e` as the maximum checked charge for that machine edge. Counts `n_e` are
integer traversal counts. The separate checked count and flow interfaces
establish that their vector is feasible for the reconstructed continuous LP.

The other interfaces remain separate:

- Initialization and scalar/guard/memory contracts supply their resource
  meanings and transformer containment; source/CFG correspondence supplies
  selected instructions, control outcomes, calling contexts and flow equations.
- Local selected-occurrence progress follows from finite service and ordered
  reservations. All-prefix traversal bounds plus the compiled control-only
  progress ranking exclude an infinite program execution. Stabilization alone
  supplies no count bound. See the
  [count/progress argument](ONE_PASS_CERTIFICATE_CONTRACT.md#affine-traversal-counters).
- Exact dual feasibility bounds the objective for every feasible count vector;
  the checked primal and equal objective additionally establish LP optimality.
  See the [local LP interface](ONE_PASS_CERTIFICATE_CONTRACT.md#composition-with-timing-and-the-lp-certificate).

The default consumer remains reference replay. The opt-in local consumer checks
immutable supplied invariants and every derived obligation once. Both use the
same local semantic and timing calculations; their evidence-discovery and
validation procedures remain distinct.

## Proof-to-code map and disposition

Line anchors refer to the assessed source, which this audit does not change.

| Obligation and premises | Implementation | Disposition |
| --- | --- | --- |
| Fixed image, valid unique must entries, L1 1024/L2 0; known-address update and classification | `Arm/Memory.hs`: `updateLRU` (377), `readMemInstrWord` (443), `updateCache` (505); `Analyzer/LRU.hs`: `access` (139), `mergeMustLRU` (91) | Existing resource argument sufficient. |
| Successful fetch/access exactly once; immutable occurrence and image truncation | `ARM5StagePipeline.hs`: `fetchInstrAlternatives` (306); `PipelineModel.hs`: `regularAlternatives` (1072), `cacheToContext` (913) | Existing event ownership sufficient. |
| Canonical operand dependencies, DI refresh/retry, reservation stability | `PipelineModel.hs`: `operators` (273), `block`/`blocked` (335), `decodeOperands` (722), `cpsrToContext` (941); `ARM5StagePipeline.hs`: `decodeInstr` (336) | Existing ownership induction sufficient. |
| Current memory, actual write set, stale metadata weakening, unique commit | `PipelineModel.hs`: MEM rule (1164), `fileToContext` (878), `completedWriteback` (547); `ARM5StagePipeline.hs`: `memoryInstr_` and commit helpers (1108) | Uses existing scalar/guard/memory lemmas at their required inputs. |
| Common instruction boundary and full pending continuation | `PipelineModel.hs`: `isDone` (527), `importResources` (738); `Interpreter.hs`: `simulateLiveAlternativesUsing` (289) | Existing resource containment and composition sufficient. |
| Oldest selected occurrence, checked target, no fresh unresolved-target fetch | `PipelineModel.hs`: `selectOccurrence` (474), `deferControlFetchBy` (619), `prepareBranch` (676), `flush` (773) | Existing control-prefix argument sufficient. |
| Three slots, oldest arbitration, hit/miss extra round, unit EX/MEM | `PipelineModel.hs`: `nextAlternatives`, `stalled`, `priority` (955), stage rules (1096) | Existing recurrence and fixed-prefix derivation sufficient; completion boundary made explicit here. |
| Fixed valid LR contract, blocking calculated envelope, exact clocks | `LRService.hs`: `mkLRContract`, `lrCompletion`, `lrBlockingCompletion`, `lrBlockingDelay`; `PipelineModel.hs`: `sharedAccess` (198), `timeToContext` (840) | Existing joint envelope/clock induction sufficient. |
| Numeric weakening only; retained frame and coherent witness | `InvariantState.hs`: `stateIncludedFor` (248); `Arm/Register.hs`: `valueIncluded` (350), `registersIncluded` (403); `Arm/Memory.hs`: `sharedMemoryIncluded` (157) | Explicit intersection/weakening derivation supplied; no additional admission rule. |
| Common model-specific clock shift and order-preserving occurrence renaming | `InvariantState.hs`: `translate` (150), `renameOccurrences` (166), `normalizeStateFor` (195), `materializeStateFor` (226) | Existing operations sufficient; stale period-two documentation corrected. |
| Every obligation, containing successor, sufficient local charge | `OnePass.hs`: `checkInvariant` (231), `localSummary` (292); `Interpreter.hs`: `completeAlternatives` (318), `chargeCompletions` (342) | Existing local-closure and ledger arguments sufficient; complete chain stated above. |

The issues and acceptance criteria are:

| Location | Unmet explanatory obligation | Smallest repair and acceptance criterion |
| --- | --- | --- |
| `PIPELINE_TRANSFORMER_CONTRACT.md`, semantic statement | Untyped `T/Gamma` mixed resource operations, calculated stages and timed observations. | Use the typed resource claim and separate derived completion theorem above; no same-stage physical interpretation and no assumed whole-time bound. |
| `INVARIANT_DOMAIN_CONTRACT.md`, resource products | Coherence transport under supplied nonleast restrictions was described but not derived explicitly. | Retained-frame/intersection argument and initial-transfer-inclusion-normalization induction; preserve every existing witness without requiring producer reachability. |
| Domain normalization paragraph | Universal two-cycle wording disagreed with production v21 LR period one. | Name explicit `For` APIs and LR/TDM periods; retain materialization and rounding laws. |
| `TIMING_COMPOSITION_CONTRACT.md`, status and replay sections | Historical v13 and deferred-LR statements could be mistaken for current status. | Label historical scopes and link the v21 scheduler/LR and local-checker arguments. |

These are presentation/notation clarifications and explicit derivations of
existing composition steps. No substantive proof premise remains missing in
this audited link under its stated component contracts, and no executable
repair is justified by the findings. This is a written mathematical and
code-correspondence argument, not machine-checked verification of Haskell.

Existing cache, pipeline-state, ownership, recurrence, LR, normalization and
local-checker regressions are reused. They preserve witnesses and check
correspondence; they do not establish the quantified theorem by enumeration.
Exact validation commands and results are in the
[audit record](../audit/2026-10-30/calculational-pipeline/README.md).
