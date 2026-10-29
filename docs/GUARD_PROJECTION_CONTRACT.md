# Comparison projections and branch selection

Model v12 audits the path `CMP → saved backward projections → branch selection`
against thesis §§6.6.4.2–3, pp.105–113. The foundation is the existing calculated
backward abstract interpretation. This audit does not replace that construction
with another proof framework or infer soundness from benchmarking.

The audit supports the initialized comparison calculation and identifies a
narrow correspondence defect when a branch combines sparse saved restrictions.
It does not establish an accepted unsafe WCET bound from the active frontier.
The [manuscript review](MANUSCRIPT_REVIEW.md#m9-correct-two-steps-in-the-guard-presentation)
records two local presentation corrections separately from this code repair.

## Representation invariant

`CtrVal Control` contains analyzer comparison metadata. Its LT/EQ/GT and
LO/EQ/HI bits say which signed and unsigned relations may hold. They are not a
complete representation of a concrete ARM status register. The B/C bits route
the selected CFG alternative; I marks an infeasible selected path.

For a supported `CMP`, the decoded stub contains the current numeric operands,
plus CPSR and the instruction-local PC. The projection calculation removes
CPSR and PC; PC comparisons are explicitly unsupported. Constants are initialized
word singletons. Numeric register operands must denote valid, nonempty signed
intervals. Missing or uninitialized operands are outside that calculation and
cannot be silently read as zero.

The saved relation map describes restrictions on the compared registers. For a
sparse map `P`, its constraint meaning is

```text
Gamma(P) = {rho | for each r in dom(P), rho(r) belongs to gamma(P[r])}.
```

An absent key imposes no restriction. In particular, an empty map imposes none.
An explicit `Bottom` restriction denotes an empty numeric set. A relation whose
may-bit is zero has no represented executions, independently of its saved map.
A relation whose may-bit is one can have an empty map after writes or a join;
that map does not make the relation infeasible.

At fresh comparison, `backwards''` derives relation bits from the calculated
operand projections. With exactly the initialized compared-register keys, its
test distinguishes a feasible projection from an impossible one. Supplying
additional unrelated initialized keys directly to this internal function can
make it report a spurious feasible relation: the implementation tests whether
all stored values are bottom. This is an overapproximation, not a witness that a
feasible relation disappears. The decoded-operand invariant is part of the
correspondence argument; arbitrary hand-built maps are not interchangeable with
valid decoder output.

Subsequent non-flag-setting writes retain the earlier comparison possibilities
and remove the written registers from all saved restrictions. This weakens the
restrictions to account for the new values. Feasibility must not subsequently
be reconstructed from map emptiness. Likewise, a manually supplied
`CtrVal bottom` does not demonstrate that a valid initialized comparison can
lose both complementary successors.

## Calculated operand filters

Let initialized signed operands denote `A=[a,b]` and `B=[c,d]`. The component
projections of their feasible pairs for `<` are

```text
left  = [a, min(b,d-1)]
right = [max(c,a+1), d],
```

with bottom when the feasible-pair set is empty. The `>` case is symmetric;
equality uses `A intersect B` for both operands. Bounds are calculated in
mathematical integers before encoding them as words. The current function named
`widening` retains these already calculated projections; it is not a widening
operator used to establish fixed-point termination.

Every feasible concrete operand pair is contained in the product of its two
projected intervals. The product may contain additional pairs: independent
intervals forget correlations. For example, projecting `[0,2] < [0,2]` gives
`[0,1]` and `[1,2]`, whose product also contains `(1,1)`.

For unsigned order, a signed interval crossing zero is split into two unsigned
segments. Projection is performed on each segment pair and the results are
joined by signed hull. This contains all feasible unsigned pairs, even if the
hull adds values. Strict comparisons of the same canonical register are
infeasible; equality preserves that register, including through an alias.

The backward register transformer meets the previous operand interval with the
calculated restriction. The constant transformer checks membership. Combining
the two resulting maps meets the same original register keys. Hence every
concrete environment satisfying the selected elementary relation survives in
its saved restriction. Signed trichotomy and its unsigned counterpart ensure
that a valid initialized comparison admits at least one relation in each family.

This is a local containment argument for the supported comparison forms. It
does not establish arbitrary initialization, other flag-setting instructions,
every ISA operand form, or the complete `Control` lattice laws.

## Disjunction of sparse restrictions

A compound guard such as signed `>=` denotes the union of its feasible equality
and greater-than cases. Select the components whose may-bits are set. For two
such sparse maps, their abstract union is

```text
P union# Q = Map.intersectionWith numericJoin P Q.
```

For each key present in both maps, the numeric hull contains both sets of
values. A key absent from either map must be absent from the result, since that
alternative imposes no restriction on it. Consequently

```text
Gamma(P) union Gamma(Q) subset Gamma(P union# Q).
```

Apply this operation to the nonempty list of feasible component maps. With one
component, retain its map. With no feasible components, the selected route is
infeasible by its relation bits. A feasible empty map remains unrestricted.
The ordinary `Stubs` union operation has other uses and is not changed globally.
`joinFeasibleProjections` implements this selection and sparse union in
[`ARM5StagePipeline`](../src/Analyzer/ARM5StagePipeline.hs); the existing branch
feasibility tests remain in place. No new meaning is assigned to an arbitrary
raw zero comparison mask.

The previous branch combination used `Map.unionWith join`, which can retain a
constraint missing from another feasible case. A witness uses only controls
derived from initialized comparisons:

1. With `R0=0`, `CMP R0,#0` gives equality `{R0 ↦ [0,0]}` and empty strict maps.
2. With `R0=2, R1=1`, `CMP R0,R1` gives bottom restrictions for equality and
   greater-than `{R0 ↦ [2,2], R1 ↦ [1,1]}`.
3. Joining those controls gives equality `{R0 ↦ [0,0]}`, an empty greater-than
   map, and both EQ and GT possibility bits. The joined register value is
   `R0=[0,2]`.
4. The old `BGE` combination saved `back={R0 ↦ [0,0]}`, excluding the feasible
   greater-than case with `R0=2`. The sparse union now saves an unrestricted map,
   which includes that case.

Write invalidation is checked separately: overwriting a compared register
forgets its saved restriction while retaining the earlier comparison bits.
This can also leave a feasible relation with an unrestricted map.

The repair applies the domain operation to the feasible disjuncts selected by
the existing branch definitions. It preserves the backward projection
calculation and the complementary-route protocol; it introduces no new concrete
flag semantics. A conditional branch without comparison metadata reports an
explicit `Unknown`, including when pipeline overlap reaches its execute
stage before the selected transfer boundary. The previous partial pattern
exception did not supply initial-flag semantics either.
The diagnostic is `SEMANTICS UNKNOWN: conditional branch requires comparison flags`.
Each supported branch handler obtains its control through `branchComparison`;
the decoded stub already contains CPSR, which must hold a `CtrVal`.

## Scope of the finding

`back` records the selected projection; the active branch transformer does not
assign that projection to the architectural register file. This can retain
additional values and reduce analysis precision. The active bounded collector
also keeps live alternatives separate and does not resume joined invariant
history. The witness therefore establishes a saved-projection correspondence
failure, not an observed lost live execution or accepted WCET underbound.

The repair remains relevant to the domain contract and any future use of joined
control states or the published stabilization mechanism. A complete ordered
domain for `Control`, including bottom/top, arbitrary joins, meet and monotonicity
of every transformer, remains an obligation before restoring the published
fixed-point algorithm. The containment statements here do not silently establish
those complete-lattice properties. They also do not prove complete source/CFG
correspondence, pipeline timing or physical hardware soundness. LR work remains
deferred.

## Validation and evidence version

The full model-v12 regression suite passes, including certificate
generation/replay and v11 incompatibility. `cabal check` and whitespace checks
pass. [GuardProjectionTests](../tests/GuardProjectionTests.hs) exercises 127
initialized comparisons through production operand import, decode, execute and
retirement, checking elementary projections and both selections of each
supported branch transformer, including internal BHI. It also checks aliased
write invalidation and sparse unions of real comparison results in both join
orders. [ControlFlowTests](../tests/ControlFlowTests.hs) exercises 56 source
diamonds across the seven admitted predicates and both graph modes, plus
explicit Unknown for a missing preceding comparison. This does not add BHI to
the source frontend or establish every structured CFG composition.

The separate before/after BGE witness records `{R0 ↦ [0,0]}` before the repair
and an unrestricted map afterward; both joined concrete alternatives survive
the latter. Tests check implementation correspondence and preserve witnesses;
the mathematical containment argument is the calculation above.

This iteration used `wcetac-reference-v12:guard-projections1:` followed by the
retained v11 model markers. No task/state fields or binary tags are added. V11
and earlier certificates require regeneration; historical validation archives
continue to identify their own source and model versions.
The active v13 model retains this guard contract and adds
[exact CFG continuation factoring](ANALYZER_SOUNDNESS.md#exact-cfg-continuations-model-v13);
v12 certificates now also require regeneration.
