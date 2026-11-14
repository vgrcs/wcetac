# Constructive Word32 interval adjunction

`WordIntervalDomain.v` supplies the interval abstraction interface.
`AssemblyIntervalDomain.v` connects it to the existing executable operations.
These modules change no producer, checker, certificate format or ISA semantics.

## Concrete universe and abstraction

Concrete sets are predicates `S : Z -> Prop` satisfying `word_set S`: every
member lies between the signed Word32 minimum and maximum. This premise is
essential; arbitrary mathematical integers are not the concrete universe.

The hull is defined as the intersection of all endpoint intervals covering S:

```
interval_hull S x :=
  x is a signed Word32 value /\
  forall interval a, (S is contained in gamma(a)) -> gamma(a)(x).
```

A semantic interval is a Word32-bounded predicate closed under this hull.
Its concretization is its membership predicate; its order is set inclusion.
Equality is pointwise equivalence, not equality of predicate functions or proof
records. This is the Moore-family presentation of intervals. It avoids adding
classical choice, excluded middle, propositional extensionality or functional
extensionality to the project's assumption policy.

`word_interval_alpha S` is this hull. For every Word32 set S and semantic
interval I, `word_interval_adjunction` proves

```
alpha(S) <= I  <->  forall x, S(x) -> gamma(I)(x).
```

The development additionally proves soundness, best approximation, monotonicity
of the underlying hull, insertion up to pointwise equivalence, and arbitrary
suprema/infima with their upper/lower and least/greatest properties. The order
is reflexive and transitive, and antisymmetric up to that equivalence. Empty
sets map to bottom, whose concretization is false.

This general alpha is a proof-level function on arbitrary predicates. It is
not an executable procedure for deciding arbitrary predicates or enumerating
all 2^32 words. No claim is made that an endpoint pair can be constructively
computed from an arbitrary undecidable predicate. The semantic presentation
and the executable endpoint representation are explicitly separated.

## Endpoint representation and operation adapters

`word_interval_lift` embeds `None` as bottom and `Some a` through the existing
`interval_gamma a`. Normalized nonempty endpoint intervals satisfy
`interval_well_formed`. Their endpoint order agrees with semantic inclusion
(`word_interval_embed_order`). Well-formed lifted endpoint representations are
unique when their concretizations agree (`word_interval_endpoint_unique`).
Raw malformed or out-of-word endpoint records are not assumed canonical.
`assembly_interval_normalize` clips them to the Word32 range, returns bottom
when empty, preserves their existing concretization exactly, and establishes
well-formedness whenever it returns an interval.

The following bridges are proved:

- **Finite hull:** `word_interval_finite_hull` folds over an explicitly supplied
  list, starting from bottom. `word_interval_finite_adjunction` proves its
  equivalence to semantic alpha on the list's membership set, provided every
  supplied value is a Word32 value. The function does not validate that premise
  itself and is not introduced as an unchecked input route in the consumer.
- **Join:** for well-formed operands, existing `interval_join` is exactly the
  abstraction of the union of their concretizations.
- **Backward restriction:** `assembly_interval_clip_adjunction` identifies
  existing `value_clip` with alpha of the incoming interval intersected with
  the requested range. It reuses `backward_interval_exact`, rather than
  introducing a different guard transformer. Existing register-preimage
  exactness then explains its use inside environment restriction.
- **Modular shift:** `assembly_interval_shift_sound` proves that alpha of the
  concrete wrapped image is below the existing `value_shift` result. This is
  explicitly a soundness statement, not a blanket bestness claim.

`word_interval_transform_best` gives the generic calculated transformer
interface: for a concrete set transformer f preserving the Word32 universe,
`alpha(f(gamma(a)))` is the least semantic interval covering that image.
A particular implementation still needs its own correspondence proof; the
adjunction alone does not establish that every implementation equals it.

## Validation and limits

`WordIntervalDomainTests.v` contains nine regression witnesses for empty and
nonconvex finite hulls, reordered/duplicate values, empty/out-of-range
normalization, Word32 clipping, empty restrictions and modular overflow.
The new theorems are independently kernel-checked and their assumptions
inspected. General-alpha and endpoint-uniqueness proofs introduce no project
or classical axioms. Existing executable extraction/runtime boundaries remain
unchanged because these new modules are not added to the consumer extraction.

This completes the previously missing interval-adjunction interface and the
stated operation adapters. It does not prove optimality of the whole value
analysis, improve unknown-flag branch precision, broaden the ISA, or connect
the standalone loop-bound checker to cache/pipeline timing. The deferred
arithmetic/normalization bit-complexity work remains deferred.
