# Pipeline transformer and timing composition

This document connects the implemented pipeline to the thesis's calculated
abstract semantics. Its scope is the declared sequential, in-order five-stage
model and the supported instruction subset. Model v20 restored the thesis's
coordinated must-cache calculation and collecting treatment of incoming
pipeline alternatives. It removes the experimental v19 may-residency domain
and systematic hit/miss splitting. The publication's timing-compositionality
premise is made explicit by the [scheduler calculation](FETCH_TIMING_ARGUMENT.md).
Model v21 supplies the [absolute LR envelope induction](LR_COMPOSITION_ARGUMENT.md)
for its explicit service contract and admitted blocking pipeline. It does not
assume each actual response is bounded by the calculated fixed increment.
The optional TDM mode retains a separate whole-pipeline timing obligation.

The primary sources are thesis §§6.7–6.8, pp.122–139, especially equations
(6.29)–(6.40), and *Certifying execution time in multicores*, Science of
Computer Programming 111 (2015), pp.517–520 and 528–529. The initialization, scalar,
memory, control and source arguments used here have separate contracts:
[initialization](INITIALIZATION_CONTRACT.md),
[instruction effects](INSTRUCTION_TRANSFORMER_CONTRACT.md),
[word memory](MEMORY_UPDATE_CONTRACT.md),
[guards](GUARD_PROJECTION_CONTRACT.md),
[source correspondence](SOURCE_CORRESPONDENCE_CONTRACT.md), and
[invariant inclusion](INVARIANT_DOMAIN_CONTRACT.md).

## Cache facts and memory-service timing

Must-cache analysis depends on the LRU domain and its calculated transformers,
not on the LR server. The pipeline consumes cache classifications; when the
fetch rule needs main-memory service, the configured service model supplies its
delay. LR is one implementation of that timing interface. Its interference
argument neither establishes must-cache soundness nor determines whether must
information suffices for the coordinated single-core calculation. The core
value/cache/pipeline review remains separate from general LR-server work.

## Three distinct composition claims

The following distinctions are necessary to read both the thesis and the code.

1. **Stage and instruction transformers compose.** Thesis equations
   (6.35)–(6.40) define a stage-vector update, context synchronization, and
   repeated application until the selected instruction completes. Equation
   (6.38) lifts that operation pointwise to a set of hybrid pipeline states.
   Resource-transformer composition follows from containment at matching
   ownership interfaces. Ordinary functional associativity introduces no
   additional timing assumption. Relating actual and calculated completion
   times additionally uses the scheduler/LR calculation below; this is not a
   claim of identical actual and calculated stages after each vector update.
2. **The architecture is assumed timing-compositional.** Article p.519 states
   this premise for the modeled ARM9 architecture. It also explicitly requires
   collecting all hybrid states arriving at a control-flow join. Thesis p.138
   explains why the state with the greatest current timing property cannot
   replace the other continuations. An absence of architectural timing
   anomalies does not authorize that replacement.
3. **Numerical timing bounds are extracted after state analysis.** Article
   p.520 takes the maximum of the observed local costs `{11,9,9,9}`. Thesis
   §7.2.3 then uses fixed coefficients in an LP. These are derived bounds for
   program positions and represented contexts, not a table assigning a fixed
   duration to each opcode.

The code preserves this distinction. `simulateAlternatives` advances every
complete incoming CPU/context through the coordinated calculation; collecting
union retains the resulting alternatives.
`chargeCompletions` observes clocks and task costs, and `localCostVector` takes
maxima over checked arcs only after their successors have been obtained. No
coefficient is used to choose which pipeline state continues.

## Semantic statement and calculation

The [calculational audit](CALCULATIONAL_PIPELINE_AUDIT.md#carriers-observations-and-the-formerly-untyped-containment-statement)
types the resource operations, calculated pipeline operations and completion
observations separately. Write `Gamma_res` for the coordinated resource meaning
of a complete alternative: the declared register, data-memory and must-cache
concretizations, interpreted at their ownership points and constrained by the
ownership/dependency conditions below. Historical task snapshots need not equal
the current architectural resources. Pending operands, occurrences and effects
remain represented; stored stages and clocks describe the calculation.

For a resource event `e`, let `X_e` be its concrete owner valuations, `A_e` its
existing abstract resource products and `gamma_e : A_e -> P(X_e)` their meaning.
The well-typed local claim is

```text
T_e  : P(X_e) -> P(X_e')
T_e# : A_e -> P_fin(A_e') + Unknown

T_e(gamma_e(a)) subset union { gamma_e'(b) | b in T_e#(a) }.
```

It applies to a successful resource operation at a matching ownership event,
such as access, operand import or commit. `Unknown` does not discharge a closure
obligation and is not an empty semantic result. A genuinely infeasible guard
uses its separate containment argument.

For an admitted instruction `i`, its calculated scalar transformer has the
usual obligation

```text
F_i(gamma_R,D(a)) subset gamma_R,D(F_i#(a)),
```

as in thesis equation (6.18). The pipeline wrappers must supply the resource
environment required by this calculation. A resource-domain Galois connection
does not supply a different instruction semantics: the implemented wrapper
must realize the import, effect and export functions used in the calculation.

When resource interfaces match, containment composes directly:

```text
U_e'(T_e(gamma_e(a)))
  subset union { U_e'(gamma_e'(b)) | b in T_e#(a) }
  subset union { gamma_e''(c) | b in T_e#(a), c in U_e'#(b) }.
```

This is the calculational abstract-interpretation argument. It does not
replace the thesis's fixed-point foundation with a separate simulation theory.
Ownership-preserving stage calculations extend resource containment until the
selected writeback. They do not require a concrete hit and a calculated miss
to occupy identical internal stages. The earlier unqualified phrase "for a
stage operator T" must not be read as that stronger, lockstep timed claim.

For completion of occurrence `o` from `a`, the calculation returns an endpoint,
elapsed time and charge `q(o,a,b)`. These depend on the incoming pipeline,
cache, operands, delays and service, not an opcode constant. For each admitted
execution prefix ending at a selected completion, initial coverage and the
resource calculations construct a covering calculated prefix. The
[scheduler recurrence](FETCH_TIMING_ARGUMENT.md) and
[joint LR envelope/clock induction](LR_COMPOSITION_ARGUMENT.md) prove that its
**cumulative completion time** bounds the actual time. This is the timing
component of the completion-observation interpretation `Gamma_obs` in the
audit. It is a derived inequality, not assumed in `Gamma_res`, nor a
consequence of cache containment or the charge ledger alone.

The continuation retains all pending work. Clocks may be translated together
and occurrence names renamed in relative order, as proved below. A completion
observation consisting only of resources and a scalar upper time bound is not
sufficient state for resuming execution. Collecting lifting retains the full
alternatives:

```text
Gamma_res(S) = union { Gamma_res(a) | a in S }
F_i#(S)  = union { completion_i#(a) | a in S }.
```

Each represented input is advanced. A maximum over the costs of this set is a
numerical summary; it is not its state-domain join.

## Implementation obligations at each boundary

The correspondence is at semantic operations, not literal source-code
identity. The thesis leaves `memoryInstr` to the prototype (p.136); its printed
code and current implementation also differ in timing representation,
occurrence bookkeeping and the explicit Unknown boundary.

| Operation | Implementation | Required correspondence |
| --- | --- | --- |
| Entry | loader and `Initialization` | The declared initial register/data/cache states are included, with a cold pipeline and the model's entry PC. |
| FI | FI stage rule, `fetchInstr`, `readMemInstrWord` | Fetch uses the current instruction memory and its must classification, allocates one occurrence, applies the calculated hit or miss treatment, updates the cache at that event, and creates the operand PC `address(o)+4`. |
| DI | `decodeOperands`, `decodeInstr` | Fresh decode and retries import current ordinary operands; PC is occurrence-relative. A dependency stall preserves the task and retries without executing it. |
| EX | `regular ... EX`, `executeInstr_` | The admitted scalar/guard transformer operates on the established buffer. A structural stall preserves that buffer until EX is available. |
| MEM | `regular ... MEM`, `memoryInstr_` | Current committed resources are imported, then the instruction's actual writes are applied. Buffered reads do not overwrite unrelated architectural state. |
| WB/context | `completedWriteback`, `fileToContext`, `cpsrToContext`, `isDone` | Commit is unique and ordered; completed data-memory effects are not joined with stale snapshots; demand is released for the retiring instruction. |
| Control | `prepareBranch`, `deferControlFetch`, `flush`, occurrence selection | The selected guard is refreshed at its CFG boundary; the selected task survives; younger pipeline activity is flushed and the computed PC becomes a fetch address only at writeback. |
| Instruction boundary | `Semantics.update`, `importResources`, `simulateLiveAlternativesUsing` | Each completed task exports its resources and complete endpoint, then the next instruction imports those resources through the same operation in grouped and separate execution. |

The loader's initial inclusion and the scalar/memory effects are supplied by
the linked contracts. Canonical register identity applies to imports,
dependencies, writes and demand bits. There is no distinct semantic register
for an alias.

### Ownership of pending effects

Let `D(i)` be the canonical register resources named by `operators i`. In the
supported ordinary instruction cases it contains the numeric inputs whose
stability is required and the actual explicit destinations; this conservative
reservation can serialize otherwise independent reads. A fetched or
decode-stalled task has no reservation. Successful decode reads the current
file, tests the demand bits for `D(i)`, and reserves those resources when
`cpsrToContext` processes its `Decoded` result.

At most one task advances through DI in one stage-vector update. Assume the
existing reservations belong to the active decoded, executing or memory-stage
tasks. A successful new decode has tested every bit of its reservation as
clear, so its set is disjoint from every existing reservation. Its reservation
remains until retirement. Induction from the empty initial pipeline therefore
gives pairwise disjoint active reservation sets. Since actual numeric writes
belong to their instruction's reserved set, another instruction cannot modify
a reserved numeric input before its owner consumes it. This is the operand
stability needed by the scalar calculation; it is stronger than merely
checking that the operand was read once at DI.

The induction also uses chronological instruction ownership: a retired task's
WB snapshot is observation state, not a second reservation. A later scheduler
step reuses or idles that slot; `completedWriteback` refuses two new completions
without a defined order. Flush releases demand only while discarding the
corresponding other pending tasks.

The exceptions have distinct existing rules. The instruction-local PC is
`address(o)+4`, so ordinary architectural PC retirement cannot change it.
Non-flag-setting metadata invalidation only forgets restrictions and preserves
numeric inputs and comparison may-bits. A conditional branch reimports its
comparison projections at the selected boundary, as below. Control transfers
and their implicit effects use the flush/control-boundary rule. These cases
must not be treated as ordinary disjoint explicit register writes.

Task resources have distinct roles. DI establishes operand values. EX produces
buffered results. MEM rebases on the current architectural resources and
commits only `writtenRegisters instruction`. Data memory is read at MEM, so a
fetch or decode snapshot cannot hide an earlier committed store.

Removing comparison constraints for a written register and forgetting stale
load-origin links are domain weakenings. They preserve numeric meanings and
prevent an overlapping task from restoring an invalidated historical fact.
The exact statement and calculations are in the instruction-effect contract.

Conditional guards need an additional boundary operation. `prepareBranch`
reimports the current comparison record for the selected occurrence. If EX
has already occurred during pipeline overlap, it recalculates the buffered
guard without advancing the clock or charging another EX. This is abstract
restriction for the selected CFG alternative. The occurrence checks prevent
another instruction from retiring during that selected transfer. Consequently
an intervening earlier assignment cannot invalidate the refreshed projection
between preparation and commitment.

### Control completion and fresh fetches, model v18

Thesis p.131 makes the new fetch PC available after the branch's writeback;
pp.135–137 describe flushing the other tasks. The previous implementation
installed the continuation supplied by the CFG into `nextpc` before WB. A
later microstep could therefore fetch and cache the destination before the
branch completed, even though that task was subsequently flushed. This was a
concrete mismatch with the declared no-prediction control rule.

`deferControlFetch` now holds empty Ready slots and previously retired Done
slots idle while the selected control instruction is pending. An already
issued access retains its cache effect; no new access is initiated from the
unresolved continuation. `flush` installs `Done.taskNextPc` only for the
selected occurrence's WB, using the instruction's computed result rather than
the supplied CFG target. The enclosing transfer subsequently checks that
result against its expected edge. The rule includes both branches and admitted
explicit PC-writing instructions.

Thus a source/CFG destination is evidence about where execution may continue,
not permission to perform an earlier fetch. The selected instruction's own
initial fetch remains possible, and after its WB the next transfer can fetch
the computed target. This repair changes the machine's cache/timing behavior;
the `control-fetch1` model-v18 marker requires certificate regeneration.

### Cache event ownership

An instruction fetch is an event, not a task-cost value. A first fetch can
have a cost other than one, and completion of an outstanding miss is not a
second access. `cacheToContext before after` recognizes a new fetch from the
FI/Ready or WB/Done transition to DI/Fetched or FI/Structural-stalled. It
exports that task's cache, next fetch PC and fresh issue counter exactly once.
It refuses simultaneous accesses without a specified ordering.

Context export occurs before branch flushing. A sequential fetch performed in
the same model step as a branch still changes the cache, even if the task is
subsequently flushed. This is fetch ahead in the thesis's in-order model,
which has no branch prediction; it does not introduce a speculative predictor.
An older stalled task's later transition to DI cannot restore its old cache
snapshot over a newer access.

The retirement-time cache join remains a resource-domain operation prescribed
inside the pipeline transformer. Its containing must-cache meaning is
different from the outer collecting union. It does not establish that one
hybrid state literally contains another under powerset inclusion.

That resource containment can be stated independently of timing. For capacity
`K`, let `age_k(x)` be a concrete block's LRU age, with `K` denoting absence.
An abstract must entry `(x,j)` promises `age_k(x) <= j < K`:

```text
gamma_C(A) = { k | every (x,j) in mustL1(A) has age_k(x) <= j < K }.
```

Instruction words belong to the fixed read-only image. Empty must information
makes no residency promise; it does not prove that the cache is empty and is
not the empty collecting state. The cold loader is a separate initialization
fact whose abstraction is this empty must record.

`mergeMustLRU` retains common blocks with matching words and takes the maximum
of their age bounds, as in thesis equation (6.25), p.124. Each input cache
satisfies the retained promises, so this resource join contains both inputs.
On access to `x`, `updateCache` makes `x` age zero, removes its old entry, and
shifts retained other promises one position older, dropping promises outside
the capacity. A concrete LRU access increases another block's age by at most
one, so these retained upper bounds remain valid. An unnecessary increase
loses precision but preserves resource containment.

### Retirement and import: resource containment, model v20

The resource boundary follows the joins prescribed in thesis §6.3, p.77 and
§6.8.1, p.128, and the `updateCPU . FP# . updateHS` composition on p.139.
The copies have different owners; they need not describe one instant:

| Copy | Meaning and update point |
| --- | --- |
| `PState.mem` | Current instruction-cache abstraction after all fetch events already issued by this continuation. `cacheToContext` commits each new access once. |
| `Task.taskMemory` | The cache result saved when that task fetched. Later tasks can fetch before this task retires, so this snapshot can be older than `PState.mem`. |
| Returned completion's `taskMemory` | `isDone` joins the current cache with the retiring task's snapshot. This is a returned resource result; the saved coordinate itself is not rewritten. |
| `Core.instrMem` | `Semantics.update` installs that returned result at the instruction boundary. The complete endpoint, including pending tasks, is stored alongside it. |
| Next imported `PState.mem` | `importResources` installs `Core.instrMem` before the next selected instruction, both within a grouped transfer and across separate transfers. |

Write `C` for the current endpoint cache and `S` for the retiring task's saved
cache. For a common immutable instruction image `I`, define `gamma_I` by the
must-age interpretation above. Retirement publishes `J = C join S`. For every
entry `(x,j)` retained in `J`, both inputs contain `x`, and
`j = max(ageBound_C(x), ageBound_S(x))`. Consequently, for any `k in gamma_I(C)`,

```text
age_k(x) <= ageBound_C(x) <= j,
therefore gamma_I(C) subset gamma_I(C join S).
```

Dropped entries impose no condition. This one-sided containment does not
require `S` to describe the current concrete cache. Its promises may be
historical: joining them can only weaken the promises of `C`. The operation
does not add a false guaranteed hit. It can lose a guaranteed hit, which is a
precision issue whose subsequent timing treatment belongs to the coordinated
timing argument below.

Let the endpoint's committed architectural resources be `(R,D,C)` and its
complete pending continuation be `P`. `fileToContext` has already installed
the unique writeback's register file and actual data-memory effects; `isDone`
uses the current shared memory rather than joining a historical data snapshot.
The boundary equations are

```text
export(P,task) = CPU[R:=R, D:=D, C:=C join S, endpoint:=P],
import(export(P,task),P) = P[R:=R, D:=D, C:=C join S].
```

Import also synchronizes the existing execution-mode flags. It preserves
pending tasks, operand buffers, demand, target occurrences, clocks, order and
outstanding delays. In particular, immediately after export `Core.instrMem`
and the saved endpoint's `mem` may differ. Requiring equality of
their complete cache records would exclude valid outputs of this operator.

**Fixed-image premise.** `Memory.join` copies its right operand's main array;
it is a cache-domain join over a fixed image, not a join of arbitrary program
images. That premise is established by induction for the covered computation:

1. `Loader.loadProgram` installs the same image in the core, endpoint and all
   initial tasks, with cold cache records.
2. Admitted instruction effects write registers and data memory, not the
   instruction image. Fetch updates cache ages/contents from that image;
   import, export, flushing and retirement preserve the common image. The
   generic instruction-memory write API is outside the admitted runtime ISA.
3. Normalization changes clocks, occurrence names and statistical metadata;
   it does not change any instruction image. `stateIncludedFor` compares the
   core, endpoint and task instruction memories exactly, even when numeric
   register/data components are widened.
4. `checkInvariant` checks initial coverage and every program-derived
   successor. Starting at the checked entry, induction along these references
   therefore preserves the common source image in every reached annotation.

Shape admission alone checks each copy against its own image; it does not
claim cross-copy equality for every arbitrary serialized record. An
unreachable annotation with inconsistent images cannot cover a reachable
successor because of the exact comparisons in step 3. Thus no new admission
condition is needed to discharge this premise, and no certificate format or
model change follows from this audit.

The cache boundary also commutes with clock/occurrence normalization: the join
depends only on image/cache fields, which normalization leaves unchanged;
the boundary leaves the clock and occurrence coordinates unchanged. This is
a transport law, not a timing-monotonicity theorem.

`TransferTimingTests` retains a source-derived witness: at first retirement,
the endpoint has word addresses/age bounds `[(2,0),(1,1),(0,2)]`, the task
snapshot has `[(0,0)]`, and the exported/imported cache has `[(0,2)]`.
The test checks this precision loss, pending-state transport and normalization
commutation. `InvariantStateTests` checks that changing any instruction-image
copy cannot discharge an inclusion obligation. These witnesses supplement the
general arguments; they do not prove future timing containment by enumeration.

This discharges resource containment and transport at retirement/import.
It does not identify the new hybrid state with an outer powerset superset:
forgetting a hit can change the next fetch's modeled stage/delay. Justifying
that conservative timing treatment needs a coordinated timing argument in
addition to the resource-domain inclusion proved here. The
[fixed-service calculation](FETCH_TIMING_ARGUMENT.md) supplies that argument
for the current phase-independent configuration.

### Coordinated must-cache fetch, model v20

Thesis p.122 specifies an instruction-only LRU cache and must analysis. Pages
123–124 use local cache results within the combined analysis, and the printed
`fetchInstr` on pp.133–134 has the deterministic rule

```text
must-classified Hit  => fetched timing and advance to DI,
otherwise           => missed timing and structural FI stall.
```

The second line is a conservative timing treatment, not a proof of definite
absence from the concrete cache. No may component or newly introduced hit/miss
choice is required by that definition. Both classifications update the cache
at the actual fetch event. Stalled retries do not perform another access, and
flushed fetched instructions retain the resource effects of an issued access.
The v18 control-fetch repair remains in force.

`fetchInstrAlternatives` and `stepAlternatives` retain their list interfaces
for composition, but each complete admitted input has one coordinated result.
The collecting lift advances every incoming pipeline alternative. It does not
merge different continuations by selecting the largest elapsed cost.

This restores implementation correspondence with the published operation.
It does not establish a new theorem that arbitrary hit/miss substitutions are
monotone, or that all serialized pipeline records satisfy the composition
premises. Resource synchronization has the containment and transport argument
above. The [fetch-timing calculation](FETCH_TIMING_ARGUMENT.md) connects cache
weakening to total elapsed time for the phase-independent service mode, using
the implemented scheduler and its fixed access prefixes. It also explains how
normalized fixed-point reuse preserves a coherent history. Invariant
stabilization still supplies no loop bound. The phase-dependent TDM mode needs
its own whole-pipeline composition argument.

### Separation of analysis components

Separate modules and certificate components are useful: value facts provide
operands, addresses and feasible control flow; cache facts inform fetch timing;
pipeline states determine when accesses occur and which fetches have already
been issued. A value-analysis prepass can avoid repeated computation if its
facts are safely reused at the corresponding contexts.

Running independent value, cache and pipeline analyses in that order is a
stronger change. A global cache classification can forget the correlation
between a control-flow path, its cache history and its pipeline continuation.
An unclassified access can then introduce both hit and miss possibilities;
this is precisely the extra nondeterminism described on thesis pp.124 and 138
and article §6.2, pp.528–529. Pipeline scheduling also determines the fetch sequence and
resource synchronization, so a one-way summary cannot simply replace those
coordinated events.

Separation can reduce work through reuse, but it does not guarantee fewer
pipeline states. The current repair retains coordinated cache/pipeline
updates while removing v19's artificial fetch splitting. A future value
prepass needs a stated interface and correlation argument; it is not a
prerequisite for this repair or for separate traversal-count certification.

## Finite service and clock normalization

The main LR route uses [`LRService`](../src/Analyzer/LRService.hs).
`mkLRContract` admits exact rational `Theta >= 0` and `rho > 0`;
`lrCompletion` calculates `max(a+Theta,v)+s/rho`. For the supported unit request
and calculated `V <= A`, `lrBlockingCompletion` rounds the finish outward to
`A + ceiling(Theta+1/rho)`. This is finite, positive and equivariant under
every common integer clock shift. Requestor identifiers need only be positive;
they are not TDM slots. Clock conversion and overlap failures produce Unknown.
The [composition argument](LR_COMPOSITION_ARGUMENT.md) connects this calculated
increment to whole execution under the supplied LR envelope guarantee, even
when a represented request's actual response exceeds that increment.

`TimingModel.clockPeriod` selects one for LR and two for the optional
comparator. `normalizeStateFor`, `materializeStateFor` and `stateIncludedFor`
receive this model explicitly. The service configuration is constant during
a run and is bound to `certificateService`, checked against consumer inputs.

For the supported two-slot TDM mode, core `c` is 1 or 2 and its eligible start
times have phase `c-1` modulo two. For integral arrival `a`, define

```text
e_c(a) = min { s | s >= a and s mod 2 = c-1 },
F_c(a) = e_c(a)+1,
d_c(a) = F_c(a)-a.
```

The implementation computes exactly this wait followed by one service cycle.
Thus `d_c(a)` is either one or two, so an admitted blocking request has finite
service. If `a <= b`, the eligible times for `b` form a suffix of those for
`a`; therefore `F_c(a) <= F_c(b)`. This is monotonicity of **completion time**.
The delay itself need not be monotone: on core 1, arrivals one and two have
delays two and one but both finish at three.

The checker requires the previous request's finish to be no later than the
new arrival. It also checks integral clocks, exact representation, supported
core identifiers and arithmetic bounds. Overlapping requests or unrepresentable
times produce Unknown. These are admission conditions for the declared
blocking service, not an inference that every possible arbiter has that form.

For an even common translation `2k`,

```text
F_c(a+2k) = F_c(a)+2k,
d_c(a+2k) = d_c(a).
```

`reset`, `update`, `flushed` and context transport copy the shifted timestamps;
`timeToContext` uses maxima and the unit increment, which commute with a common
translation. Arrival, finish and busy/request clocks all participate. Durations
and task costs are unchanged. This establishes the timing-operation part of
normalization and preserves completion-clock differences and the ledger
charge. Renaming occurrence serials by relative rank likewise preserves the
equality and ordering used by selection and arbitration. A new rule depending
on an absolute epoch or serial magnitude would require another calculation.

Completion monotonicity of this optional TDM arbiter does not by itself prove
monotonicity of an entire pipeline under a changed cache classification.
Conversely, a completion-clock reversal in this TDM mode is not a refutation
of the LR abstraction or the publication's composition argument. These are
different service calculations. The LR argument uses its supplied contract
instead of this comparator's phase-sensitive request rule.

## Progress of a selected occurrence

This argument concerns states reached from initialization through the admitted
scheduler protocol. Shape admission of an arbitrary serialized task vector is
not a substitute for that reachability induction.

Initially every slot is Ready and no resource is reserved. At most one fresh
fetch starts in a stage-vector step, receiving a new serial greater than every
existing live occurrence. Its FI service is finite under the preceding rule.
DI candidates are arbitrated by issue age, so a younger candidate cannot
overtake an older DI candidate. Successful decode reserves its resources; a
waiting older DI candidate can depend only on older tasks that already passed
DI. EX candidates are likewise arbitrated by age. At most one enters MEM per
step, and MEM advances to WB in one step in this model. The result is a unique
ordered completion and release of its reservations.

Consider the finite set of occurrences no younger than the selected one.
New fetches cannot add a member to this set. Its oldest unfinished reserved
task advances through EX, MEM and WB without being preempted by a younger
task. Releasing it removes the corresponding causes of an older DI wait.
Induction on this finite issue order, and then on remaining stages, gives
completion of the selected occurrence. Unknown scalar effects, unsupported
memory addresses or invalid protocol states do not produce accepted results.
The control-fetch hold removes fresh starts but preserves the selected task's
stage advance and the effects of already-issued accesses, so it introduces no
new wait dependency. Normalization preserves stage/task constructors,
reservations and issue order, and therefore preserves this progress argument.

This is local progress, separate from program termination. Loop traversal
bounds still require their count evidence. A successful bounded local check
computes every local completion for its annotation; exhausting that bound
returns Unknown rather than classifying the represented continuation as
infeasible.

`completeAlternatives` advances the selected occurrence through the
coordinated stage transitions to its matching WB. Each admitted input has one
local completion; alternatives entering from control flow remain separately
represented. Local work limits count stage evaluations, not program-loop
iterations. Failure or exhaustion leaves the local obligation undischarged.
This progress calculation establishes completion of the model operation; its
timing soundness still uses the transformer premise stated above.

## Sequential boundaries and observations

Let `H` import current CPU resources into its live pipeline endpoint, `P_i`
collect completions of occurrence `i`, and `U` export a completion's task and
endpoint. The instruction
boundary is

```text
F_i(C) = { U(C,b) | b in P_i(H(C)) }.
```

`simulateLiveAlternativesUsing` performs that export and import on every
completion after every instruction, including inside a grouped expression.
Grouped and separate straight-line transfers therefore apply the same ordered
set-valued functions, with union over the intermediate results. Associativity
of this collecting composition establishes equality
for permitted regroupings, including endpoint resources and chronological
completion observations. PC-writing and control-transfer instructions retain
their own CFG boundaries, so this argument never moves call, return or guard
selection through a grouping boundary.

Within one completion calculation, `keep` discards intermediate observations
and retired target entries. It retains the final endpoint and its pending
tasks. These are different from the other incoming alternatives, which remain
in the collecting domain. Instruction occurrence serials disambiguate repeated
instructions at the same address; elapsed cost cannot do so.

## Time accounting and LP coefficients

For chronological completion clocks `t_0,...,t_k`, let `r_j` be the
nonnegative task-cost observation at the unique matching writeback. The
implemented ledger defines

```text
q_j = max(t_j - t_(j-1), r_j),
Q   = sum_j q_j.
```

`chargeCompletions` checks the occurrence/opcode match, one observation per
requested instruction, monotone clocks, endpoint agreement, nonnegative costs
and representability. Addition is checked through mathematical integers.
Consequently `Q >= t_k-t_0` by telescoping and `Q >= sum_j r_j`. These are two
inequalities; their sum is not justified or needed. The supported source route
does not synthesize library-duration pseudo-instructions.

The pipeline clock is shared. Overlapping instructions' individual residence
costs can differ from the global clock advance, which is why the ledger covers
both. `Q` is a conservative charge for this represented transfer, not a fixed
opcode duration and not an assertion that instruction durations add without
overlap.

The certificate supplies an arc bound `c_a`. The consumer recomputes the
coordinated transfer for each incoming alternative and checks `c_a >= Q_a`.
The ledger covers that generated model execution, including resource effects
of issued fetches later flushed. Its coverage of all represented executions
requires the stated coordinated timing-transformer correspondence. For machine
edge `e`, the consumer reconstructs

```text
C_e = max { c_a | checked arc a traverses e }.
```

If a permitted execution has transfer counts `n_e`, local timing coverage and
successor coverage imply

```text
time(execution) <= sum_e C_e*n_e.
```

The count certificate separately proves `0 <= n_e <= U_e`; source/CFG and
context checks give flow conservation. Exact LP dual feasibility then bounds
`sum_e C_e*n_e` by the certified objective. A matching feasible primal proves
optimality of that reconstructed LP but is not needed to change the meaning
of an execution count into a fractional count. Real execution counts remain
integers admitted by the continuous relaxation.

## Fixed-point induction and the consumer

For immutable supplied annotations `I`, the consumer checks initial inclusion,
every program-derived local successor obligation, and a supplied destination
reference whose annotation includes that successor. It never changes `I` to
make a check pass. The sufficient product inclusion preserves scheduling,
the must-cache representation and pending-task fields and permits only the
documented value widening. Every program-derived successor requires coverage;
evidence cannot omit an incoming path's coordinated continuation.

For the fixed-point statement, let `Q_arch` contain the source control location,
calling context, architectural words and concrete guard state at an instruction
boundary. Let `gamma_arch(a)` project coherent resource realizations to those
coordinates, and let `Post_arch : P(Q_arch) -> P(Q_arch)` lift the program's
admitted instruction/guard/control semantics. The local resource calculations
and checked coverage give

```text
Gamma_arch(I) = union { gamma_arch(a) | a in I },
Initial_arch subset Gamma_arch(I),
Post_arch(Gamma_arch(I)) subset Gamma_arch(I).
```

This is a projection used to state architectural reachability, not an analysis
that discards caches or pending tasks. The simultaneous
[coherent-witness induction](INVARIANT_DOMAIN_CONTRACT.md#inclusion-preserves-a-coherent-realization)
preserves an already-covered realization and its complete calculated
continuation through local transfer, numeric inclusion and normalization.
Fixed-point induction supplies architectural coverage; the scheduler/LR
calculation on those retained continuations separately supplies the
completion-time bound for those executions. Leastness of the supplied
invariant is unnecessary. The consumer does not repeat the
producer's convergence search; it performs each explicit local obligation
once. Normalization preserves relative timing, occurrence order and, only for
the optional comparator, TDM phase
as documented in the one-pass contract. Traversal counts are separate
instrumented-semantic evidence and never inferred from invariant stabilization.
Each complete alternative traversing a machine edge increments that edge's
counter once. Cache accesses and stage retries do not add CFG traversals.
Count constraints and cost maxima range over all checked arcs while retaining
the original instruction and CFG-edge interpretation of a traversal.

## Service and unavailable-fetch scope

The analyzed execution here is one core's program. The optional TDM service
still describes a shared-memory schedule from thesis §8.5 (p.176): its phase
is the existing `arrival mod frame`. With frame size two, this is clock parity.
It is not an extra pipeline mechanism or evidence of simultaneous program
analysis. A standalone core with exclusive memory access needs its own service
configuration; the two-core slot allocation is not intrinsic to that setting.

The LR-server abstraction accounts for shared-resource interference without
explicitly enumerating the other core's instruction interleavings. Model v21
accepts an exact rational service contract with unit blocking fetch requests.
The default calculation retains its three-cycle increment. The LR service
theorem supplies absolute completion envelopes; the local
[causal induction](LR_COMPOSITION_ARGUMENT.md) composes those envelopes through
this pipeline. General overlapping local requests remain unsupported.
The optional TDM mode and its phase calculation must not be used to redefine
the LR argument or to introduce other-core program states into this analysis.

The declared instruction-image model also needs its unavailable-fetch rule.
`fetchInstrAlternatives` returns one idle FI/Ready slot when a fetch-ahead word
is `BottomW` or cannot be decoded, discarding the tentative cache update and
starting no request. This is the current model rule, not the cost of fetching
arbitrary executable data. Source/CFG coverage prevents a selected instruction
from being such an unavailable word; a missing selected occurrence fails or
exhausts the local work budget. The coordinated calculation above covers
decoded instruction fetches. Extending the image model to execute or charge
unavailable words would require a different rule and argument.

## Status and limits of the argument

The generic containment composition, collecting lifting, common instruction
boundary, clock telescoping and subsequent fixed-point/duality reasoning above
are mathematical implications. They are not conclusions obtained from passing
benchmarks. Initial inclusion, scalar operations, memory effects and sufficient
invariant inclusion have the linked component calculations. The reservation
induction supplies numeric operand stability. Exact LR arithmetic supplies
finite calculated service and the integer time-translation rule; the joint
envelope induction supplies whole-history containment under its contract.
The TDM calculation supplies only its separate request/translation facts.

Model v20 withdraws the v19 claim that a may-residency extension and explicit
hit/miss exploration were necessary to close the timing argument. It restores
the must-only coordinated operation described in the thesis. The
[fetch-timing argument](FETCH_TIMING_ARGUMENT.md) now combines resource
containment, the scheduler recurrence, fixed issued prefixes, invariant
transport and the ledger into a whole-execution bound for the supported
phase-independent service. No one of those facts alone gives that bound.

The published local calculation is history-sensitive and described using
complete loop unrolling. The restored checker uses normalized fixed-point
annotations instead. Normalization preserves timing differences and issue
order and does not widen cache information. Numeric widening preserves the
exact scheduling structure, while resource joins preserve concrete cache
coverage at the same issued prefix. Those are the correspondence premises
used by the scheduler and LR composition calculations. The separate phase-dependent timing
obligation does not make loop unfolding necessary for invariant checking or
turn fixed-point iterations into traversal counts.

The scheduler argument distinguishes reachable coherent tasks from arbitrary
well-typed certificate records. Its reservation, age and progress inductions
start from the loader and use the transition protocol. Extra annotations need
not be reachable, but each must discharge its local obligations. Unsupported
operations or budget exhaustion produce Unknown.

The linked initialization, scalar, guard, memory, source/CFG, invariant, count
and exact LP contracts provide the other components of the conditional
end-to-end implication. The scheduler calculation and model-v21 joint LR
envelope induction close the identified timing link for the stated blocking
subset under its supplied service guarantee. They do not supply machine-checked
verification of the Haskell program or generalize to every timing mode. No
exact equality with architectural-interleaving analysis is asserted or needed.

Regression tests preserve concrete implementation witnesses and compare
grouped/separate execution, pipeline resource ownership, occurrence identity,
local certificate closure and exact LP checking. They support correspondence
with these calculations. They do not independently establish the universally
quantified stage obligations or the architecture premise.

`PipelineStateTests.controlFetchChecks` checks direct branches, calls, MOV/LDR
to PC, load-multiple returns, incorrect supplied targets, preservation of
already-issued accesses and the next transfer's fresh target fetch.
`PipelineCorrespondenceTests` compares complete retirement register files and
selected data words against a separate concrete Word32/map interpreter. Its
oracle does not call the abstract scalar transformers or pipeline stages. The
fixtures cover dependent and independent register updates, distinct bases
aliasing one memory word, register aliases, PC reads, signed-boundary words,
generated arithmetic sequences and cold/warm instruction caches. These are
finite correspondence witnesses, not substitutes for the stated calculation.
