# Admitted invariant states and sufficient inclusion

The local checker needs a precise implication: if `stateIncludedFor model a b` succeeds
for admitted states, every concrete realization represented by `a` is also
represented by `b`. It does not need that predicate to recognize every valid
inclusion, compute a least upper bound, or repair all the prototype's `Lattice`
instances. This document gives the component meanings and product argument for
that sufficient check.

The foundation is the thesis's word abstraction and nonrelational register
lifting, equations (6.10)–(6.15), pp.100–101. Instruction correspondence remains
the calculated-transformer obligation of equation (6.18). The collecting
construction and the separate traversal-count and timing obligations are
described in [the local certificate contract](ONE_PASS_CERTIFICATE_CONTRACT.md).
This document supplies the domain-inclusion component of the assembled
certificate argument; the linked transformer, count and timing contracts
supply its other components.

## Word meaning and positional bottom

Let `W = {0,...,2^32-1}` and let `signed : W -> [-2^31,2^31-1]` interpret a word
in two's complement. An admitted interval `(l,u)` satisfies
`signed(l) <= signed(u)`, and has meaning

```text
gammaInterval(l,u) = { w in W | signed(l) <= signed(w) <= signed(u) }.
```

The ordering is consistently signed, including intervals whose stored Word32
endpoints cross unsigned zero. This is the active word interpretation; unsigned
enumeration of the encoded endpoints is not its concretization. Arithmetic
still operates on words modulo `2^32`; signed interval ordering does not change
that concrete arithmetic.

The Haskell constructor `Bottom` occurs in different positions. Its meaning
must be determined before using an order or join:

| Position | Meaning | Consequence |
| --- | --- | --- |
| Numeric register or data-memory storage | An unspecified word: `gammaStorage(Bottom) = W`. The representation records that no supported initialized value has been supplied. | The container can represent reachable states. A read requiring an initialized numeric operand must produce Unknown when this representation is unsupported. |
| A numeric restriction in a saved guard projection | The empty set of words: `gammaGuard(Bottom) = {}`. | The restriction is impossible for that register, as for the interval bottom in thesis equation (6.12). |
| Collecting `Unreachable` | The empty set of complete states. | It is the identity of collecting union. |
| Empty instruction-cache must information | No guaranteed resident block. It includes the cold cache but does not prove concrete emptiness. | This is a reachable resource value, not the empty collecting state. |

There is no new concrete hardware word called “uninitialized.” The thesis's
concrete registers and data memory are total maps to `W` (p.97). Storage
`Bottom` represents lack of information about that word, while its retained
representation determines whether an implemented operation is admitted. Giving
it meaning `W` does not justify treating it as zero or silently continuing an
unsupported read.

`CPSR = Bottom` similarly records absent comparison metadata; it is not an
unreachable machine state or a fabricated hardware status value. The supported
conditional-branch transformer requires `CtrVal` metadata and reports Unknown
when that requirement is unmet. Its connection to concrete initial flags is an
initialization obligation, not a consequence of the storage-word definition.

`valueIncluded` accepts `Bottom` against `Bottom` only. This is sound in each
numeric position above, since both `W subset W` and `{} subset {}` hold. It
deliberately does not identify an unspecified slot with an initialized full-word
interval even though their word sets coincide. The same constructor's raw
`PartialOrd Value` or `Lattice Value` behavior is not a context-independent
order for all these positions.

## Tagged values and saved comparison environments

The interval-bearing tags `RegVal`, `BackVal`, `PtrVal`, `PcVal`, `LrVal`,
`SpVal`, `ConVal` and `MemVal` all have the word projection `gammaInterval`.
`StdVal w` and `CharVal w` project to `{w}`. Tags carry representation and
transfer-sensitive information; equal word projections do not establish that
all implemented operations treat two differently tagged values alike.

Accordingly, [the value inclusion predicate](../src/Arm/Register.hs) compares
matching interval tags only. For candidate `(l,u)` and upper `(l',u')`, it
requires

```text
signed(l') <= signed(l) <= signed(u) <= signed(u').
```

Every candidate word then belongs to the upper interval by transitivity.
Singleton tags require equal words. `MemVal` also requires its entire load-origin
list to agree, including order. Those origins are aligned byte addresses.
Admission does not use alignment alone as proof that a saved origin is current,
in bounds for a subsequent access, or semantically justified by a previous
load; checked accesses and transformer correspondence retain those obligations.
No provenance information is forgotten by inclusion.

`CtrVal Control` has a different meaning. As in thesis pp.109–113, it combines
comparison possibilities, analysis-routing information and saved backward
environments. It is not interpreted as a singleton numeric ARM CPSR word.
The active high bits are LT, EQ, GT, B, C, I, LO and HI; the low 24 bits are
outside the admitted representation. Signed LT/EQ/GT and unsigned LO/EQ/HI
encode possible comparison outcomes, B/C carry CFG-selection information, and
I denotes infeasibility of the selected route.

For a saved sparse projection `P`, define its constraint meaning by

```text
gammaProjection(P) =
  { rho | for every r in dom(P), rho(r) belongs to gammaGuard(P[r]) }.
```

An absent key imposes no constraint. Thus an empty map is unrestricted, whereas
a present `Bottom` restriction makes that map's constraint empty. The maps
`lower`, `lowersame`, `lessthan`, `equal`, `greaterthan`, `higher`, `highersame`
and `back` remain separate components; they must not be conjoined as if they
all described the same selected branch. Their relation/selection meanings are
given by the existing comparison and branch transformers, detailed in
[the guard contract](GUARD_PROJECTION_CONTRACT.md).

`controlIncluded` requires the same complete control word and the same key set
in each corresponding map. Each stored value may then widen by the same-tag
numeric rule above. For every such map,

```text
gammaProjection(Pcandidate) subset gammaProjection(Pupper).
```

To see this, take an environment satisfying every candidate restriction. Its
value at each unchanged key satisfies the corresponding upper restriction by
numeric inclusion. No new restriction or selected relation is introduced.
The fixed masks and routing flags preserve the interpretation that selects or
combines those components. This proves weakening of the saved environments;
it does not prove that an arbitrary control record arose from a valid `CMP`.
In particular, admission does not reinterpret a raw zero control word as an
empty reachable-state set. Initial comparison information and the correspondence
of every consumer of these records remain separate premises.

## Register, memory and pipeline products

For ordinary register slots the thesis's nonrelational product applies:

```text
gammaRegisters(R) =
  { rho | for every numeric register r, rho(r) belongs to gammaStorage(R[r]) }.
```

Comparison metadata at CPSR is interpreted by the preceding control contract.
Aliases have one canonical register identity. Both compared arrays must have
the architectural bounds `R0..CPSR`; a smaller array cannot omit a required
component. Pointwise inclusion therefore gives inclusion of the product.

[Memory inclusion](../src/Arm/Memory.hs) uses the same argument for data cells,
with equal array bounds and no `CtrVal` in word memory. Saved stack entries
must have exactly the same address sequence and order; only their values may
widen. This preserves the represented stack layout and excludes truncating a
comparison to the shorter list.

A complete pipeline alternative contains several register and shared-memory
snapshots: the core resources, pipeline resources, and each pending task's
resources. `stateIncludedFor` checks each such numeric product. It retains exact
identity for instruction memory and its caches, pipeline stages, scheduling
fields, hazards, operand buffers, instruction occurrences and targets, task
cost properties and other pending-task metadata, after normalization. Operand
buffers are therefore stricter than the register snapshots: even their numeric
entries must agree, rather than merely pass interval inclusion.

### Inclusion preserves a coherent realization

Separate a normalized alternative into its retained **calculated continuation
frame** `kappa` and its numeric restrictions `V`. The frame includes the exact
fields listed above, together with the value tags, comparison masks and map
shapes, load-origin lists and stack layout required by the component checks.
Only the permitted interval endpoints in the resource copies and saved
projections vary. In particular, a pending operand buffer belongs to the
retained frame, even when a register snapshot containing the same register is
widened.

Let `C_kappa` denote the resource realizations satisfying the existing
ownership and consistency conditions for that frame. These conditions concern
the actual words, saved operands and pending effects: a decoded operand has its
declared source, a reservation protects the corresponding numeric input, and
retirement retains current resources outside the instruction's actual writes.
Historical task snapshots need not equal the current architectural resources.
The conditions do not require equality of interval endpoints in different
copies. With `pi_j` selecting the resource or projection component `j`, the
resource restriction has the form

```text
C_kappa intersect intersection_j inverseImage(pi_j, gamma_j(V_j)).
```

This notation makes the component interpretation explicit; it does not define
execution-time containment by assuming that a calculated clock is an upper
bound. The frame is the **calculated** continuation. It does not require an
actual cache hit and a conservative calculated miss to have identical
internal stage labels. The instruction-completion interpretation and separate
timing calculation are specified in the
[calculational pipeline audit](CALCULATIONAL_PIPELINE_AUDIT.md).

Suppose `stateIncludedFor model a b` succeeds. The implementation retains the
same frame and establishes `gamma_j(V_a,j) subset gamma_j(V_b,j)` at every
component that may widen. Therefore every coherent realization satisfying the
candidate restrictions satisfies the upper restrictions, with the same
operand, pending-effect and resource-ownership witness. This is ordinary
monotonicity of intersection and inverse image; it does not require the upper
annotation to be an exact state previously generated by the producer.

The component calculations preserve the interpretation on those realizations:
DI imports current operands, reservations protect numeric inputs, EX calculates
the buffered effect, and MEM rebases on current resources and commits actual
writes. Selected conditional branches refresh comparison metadata before
commitment. These are the existing
[ownership and retirement rules](PIPELINE_TRANSFORMER_CONTRACT.md#ownership-of-pending-effects),
not consequences of representation admission. Initial coverage establishes
the first coherent realization; a local transfer, successor inclusion and
normalization preserve it in turn. Extra supplied annotations do not need a
producer-reachability proof, and their presence does not create additional
executions of the source program. Every annotation still has its local
obligations checked.

## Instruction-cache must-age promises, model v20

Let `K` be the declared L1 capacity. A concrete cache `k` has LRU ages in
`0..K-1`, with age `K` denoting absence. The must component `M` maps guaranteed
resident word addresses to upper age bounds:

```text
gammaCache(A) = { k | for every (x,j) in M(A), age_k(x) <= j < K }.
```

The instruction word at each address is fixed by the read-only image. There
is no possible-residency field in v20. Sufficient invariant inclusion requires
equality of the normalized cache representation; it does not infer an order
from miss penalties or compare different cache histories by elapsed cost.

Weakening a promise or removing one enlarges this concretization. The must
join retains common blocks at the maximum age bound, so every concrete cache
in either operand satisfies the result. This is the thesis's must join,
equation (6.25), p.124. It is independent of the legacy structural `Ord Memory`
instance, which the sufficient checker does not use as a semantic cache order.

On access to `x`, the update makes `x` age zero and increases retained other
upper ages by one, dropping promises outside the capacity. A concrete LRU
access introduces `x` as youngest and increases another age by at most one;
the resulting promises therefore contain the concrete update. The loader's
empty must state includes its declared cold cache. Empty must information
itself proves neither coldness nor unreachability; the outer empty collecting
set alone denotes no complete machine states.

Thesis pp.133–134 use the must classification directly inside the pipeline:
a guaranteed hit takes the fetched rule and other classifications take the
calculated miss treatment. Absence from `M` is not proof of a concrete miss.
The [pipeline contract](PIPELINE_TRANSFORMER_CONTRACT.md#coordinated-must-cache-fetch-model-v20)
distinguishes resource containment from the coordinated conservative timing
argument. Restoring this operation does not by itself establish exact concrete
clock containment, and that is not the intended timing interpretation.

## Admission and normalization

[`normalizeStateFor`](../src/Analyzer/InvariantState.hs) performs admission before
inclusion, including for supplied annotations that have no incoming coverage
arc. Its model-specific checks and the component validators in `Arm.Register`
and `Arm.Memory` establish the following representation restrictions:

- Register files have bounds `R0..CPSR`. CPSR contains `CtrVal` or `Bottom`;
  other register slots contain a numeric representation or `Bottom`. Sparse
  decoded-operand buffers obey the same typing, and aliases are canonicalized.
- Initialized numeric intervals are valid in signed order. Comparison records
  use only the high eight control bits. Their projection keys are canonical
  `R0..R14`, excluding PC and CPSR, and their values cannot contain nested
  comparison records. Load-origin addresses are word aligned.
- Data memory has the loader's fixed word-array bounds. Saved stack addresses
  are aligned byte addresses within that array, and memory values contain no
  comparison metadata.
- Instruction memory has the model's fixed bounds. Each cache has its declared
  capacity; cached word addresses lie within instruction memory, occur at most
  once within that cache, and carry the instruction word at that address.
  This last requirement uses the active source-loaded, read-only instruction
  model; it is not a contract for arbitrary uses of `writeMemInstrWord`.
- A local alternative has one sequential active core and one live pipeline
  state with three task slots. The target table has at most three distinct
  occurrences. An occurrence serial precedes `nextIssue`, and one serial cannot
  name different instruction addresses.
- Stored clocks are finite, integral and exactly representable under the
  normalization and materialization conversions.

These are necessary representation checks, not a claim that every admitted
record is reachable or that arbitrary cache contents satisfy the coordinated
machine interpretation. They admit resource domains and support sufficient
inclusion; they do not prove all relational consistency conditions between
pipeline slots, architectural snapshots and pending operations. Local initial
coverage and closure provide a separate inductive check, conditional on those
components' transformer correspondence; unsupported operations still produce
Unknown.

In model v21, `normalizeStateFor model` translates all absolute clocks by a
common integer shift for LR, or a common multiple of two for the optional TDM
comparator. `materializeStateFor model` chooses a nonnegative representative
using the same period. Production discovery, inclusion and checking pass the
selected model explicitly; the legacy wrappers without `For` retain the
stricter period-two quotient. Normalization also renames live occurrence
serials by their relative order. It preserves word values, instruction
addresses, durations, clock differences and occurrence equality/order, and
preserves the comparator's phase when applicable. Presentation
statistics and inactive discovery bookkeeping are projected away. Calling
contexts and all live transfer inputs remain represented. The operation-level
argument and its scope are in
[the normalization section](ONE_PASS_CERTIFICATE_CONTRACT.md#normalized-machine-alternatives).

Inclusion thus concerns the normalized relative-time machine model. Relating
its executions and accumulated charges to the original absolute-time model
requires the stated clock-translation and occurrence-renaming correspondence.
It does not mean that differently timed absolute machine states are literally
equal. New absolute-time predicates or new uses of issue-serial magnitudes
would require revisiting the quotient.

For admitted states, combine numeric interval inclusion, fixed-shape control
inclusion and the finite product argument. Retain exact equality for every
other semantic component. Subject to the stated normalization and component
interpretations, this establishes the sufficient implication

```text
stateIncludedFor(model,a,b)  implies  gammaState(a) subset gammaState(b).
```

The local checker separately requires equal compiled control locations and
source labels; `stateIncludedFor` also preserves calling contexts. Those are part
of a complete contextual annotation's concretization. This theorem does not
require the sufficient predicate to be complete: for example, two differently
tagged numeric states can have equal word sets and still fail the check.

## Collecting union and fixed-point induction

Let `S` be the set of admitted normalized contextual alternatives. The
underlying collecting domain is the complete powerset lattice `P(S)`, ordered
by subset, with union as join. [`InvariantDomain`](../src/Analyzer/InvariantDomain.hs)
represents finite elements using complete canonical keys. Its union neither
joins comparison masks nor selects the pipeline with greatest elapsed cost.
`Unreachable` represents the empty set. A reachable array containing unspecified
storage slots remains an alternative, not that empty set.

Producer discovery uses exact union of alternative names. Its finite data
structure does not make the set of finite subsets a complete lattice or imply
that discovery terminates. A supplied upper annotation may instead widen
numeric values, so the consumer does not claim literal subset closure of the
producer's abstract state names. Here `gammaState` is the coordinated resource
meaning `Gamma_res` in the audit. For the global fixed-point equation, use its
architectural projection `gamma_arch`: source location, calling context,
architectural register/data words and concrete guard state at an instruction
boundary. Let `Post_arch` lift the program's concrete instruction, guard and
control operations on that carrier. Define

```text
Gamma_arch(I) = union { gamma_arch(a) | a in I }.
```

The local calculated-transformer premise for every annotation `a` is

```text
Post_arch(gamma_arch(a)) subset union { gamma_arch(s) | s in successors(a) }.
```

The consumer recomputes every required successor and checks that one supplied
annotation covers it. By sufficient inclusion, each successor concretization
projects into `Gamma_arch(I)`. With independently checked initial coverage, this
gives

```text
Initial_arch subset Gamma_arch(I),
Post_arch(Gamma_arch(I)) subset Gamma_arch(I).
```

Fixed-point induction in the concrete architectural powerset yields
`lfp(X -> Initial_arch union Post_arch(X)) subset Gamma_arch(I)`. The invariant
need not be least. The simultaneous coherent-witness induction retains the
full calculated pipeline, cache and pending effects; this projection is not
a change of analyzer domain. The scheduler/LR calculations on those
continuations establish the separate completion-time observations. This is
the thesis's abstract-interpretation soundness argument composed with local
containment; benchmarking is not a premise.

Successors include the coordinated completion of every incoming alternative
and every program-derived control-flow alternative. An invalid or unsupported
branch cannot be removed to make closure pass. The consumer performs local
bounded completion, not program-loop unfolding or another convergence search.
No compact-certificate guarantee is assumed. Extending architectural coverage
to the WCET theorem also requires the coordinated timing calculation; matching
an abstract state's cache representation does not independently prove it.

## Remaining obligations

The sufficient component-inclusion argument above is narrower than a proof
that all legacy component operations form complete lattices. In particular,
storage `Bottom`, sparse comparison environments, routing metadata and
chronological concrete-register summaries cannot be interchanged with the
interval-domain bottom and joins without their own derivations. The collecting
route does not make those raw operations universally valid.

The [entry contract](INITIALIZATION_CONTRACT.md) derives loading coverage at the
admitted `Program` boundary; [source correspondence](SOURCE_CORRESPONDENCE_CONTRACT.md)
connects source layout and the checked CFG; and the
[instruction contract](INSTRUCTION_TRANSFORMER_CONTRACT.md) connects supported
local calculations and retirement effects. The
[pipeline contract](PIPELINE_TRANSFORMER_CONTRACT.md) supplies resource
coordination, the restored must-cache fetch rule, finite configured service
and timing accounting. The coordinated timing-transformer correspondence
remains explicit there. Those component calculations are dependencies of this
inclusion argument. Sharing implementation between producer and consumer is
not their proof. Extending the admitted instruction/flag subset, source
directives, request service or component joins requires extending the relevant
calculation; unsupported operations currently produce Unknown.

Finally, an inductive invariant is not a traversal bound. Independent count
and charge certificates are required to derive a finite WCET. Stabilization
alone supplies neither termination nor iteration counts, and local numerical
inclusion alone supplies no timing bound. The count, flow and timing arguments
remain separate components of the complete certificate contract.
