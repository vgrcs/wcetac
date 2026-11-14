# Assembly value/count/progress review

Review date: 2026-11-11. The missing adjunction identified below has since
been implemented; see `INTERVAL_ADJUNCTION.md` and the status update at the end.
Scope: the supported standalone assembly loop-bound
profile, including the polynomial dense consumer. No timing, cache, pipeline,
LR-service or physical-machine correspondence claim is made here.

## Representation and concretization

The **only numerical value domain is signed Word32 intervals**. The complete
abstract state is not just one interval domain. It combines a register product,
finite saved flag information and a disjunctive collection of environments.
The numerical domain and these structural constructions must be distinguished.

| Component | Representation and meaning | Implementation |
|---|---|---|
| Register values | Fifteen intervals; `interval_gamma` intersects the endpoint bounds with signed Word32 values. Aliases use canonical register identity. | `Word32.v`, `AssemblyValues.v` |
| Program point | Exact PC in each row. It indexes where a represented state is located; it is not an interval estimate of the PC. | `value_state`, `value_gamma` |
| Zero result | Exact Boolean per row. Both initial values are represented by separate alternatives by default. | `value_zero`, `loop_zero` |
| Signed/unsigned comparison results | Each is `Some false`, `Some true` or `None` (both possibilities). These summarize saved results, not current register predicates. | `order_flag_gamma`, `order_gamma` |
| Multiple rows | Existential union: a concrete state is covered if some row represents it. Rows can retain different comparison segments at the same PC. | `orders_gamma` |
| Potential and rank evidence | Exact symbolic functions and local proof witnesses, checked using the value invariant. They do not replace the register value domain. | `relational_certificate`, `order_progress_check` |

There is no separate stale comparison-projection map in this profile. There
is, however, an explicit abstraction of saved Boolean comparison results. The
three representations above have no local empty element; empty coverage is
represented by an empty row collection. An empty backward interval restriction
returns `None`, which denotes no represented states **in that option type**.
In contrast, `None` in `option bool` means unknown/both, not bottom. The outer
`None` of a successor computation means failure/unsupported computation, not a
proof that the state is unreachable. The checker distinguishes it from `Some []`.
Raw interval records can also have empty concretization (for example reversed
endpoints); they are not a canonical bottom representation.

Lists of successors are the finite representation of alternatives produced by a
transformer. They introduce no new numerical abstraction. Nevertheless, keeping
several environments instead of joining their register intervals is a
meaningful disjunctive construction, not merely a change of container. The
powerset semantics of concrete states supplies the complete lattice used for
reachability induction. No theorem says that the raw certificate-list syntax
itself is a canonical complete lattice.

The supported concrete model stores zero, signed-less and unsigned-less
comparison results. It is not a formalization of every architectural status
bit or every flag-setting instruction. The supported non-flag-setting ADD/SUB
preserve these results. This explains why a comparison cannot simply be
re-evaluated against the current registers at a later branch.

## Backward calculation and precision

`AssemblyBackward.v` proves:

- `backward_interval_exact`: clipping denotes exactly the intersection with
  the requested interval.
- `backward_register_exact`: restricting a regular register denotes exactly
  the operand preimage intersected with the incoming environment.
- `backward_condition_exact`: the register/immediate `<`, `=` and `>` segments
  denote their exact concrete restrictions, including Word32 endpoints.
- `backward_operand_adjunction`: direct image and inverse image of register
  evaluation form the stated powerset adjunction.
- `backward_instruction_successors_correct`: the calculated comparison
  implementation agrees with the value transformer used by this profile.

The local `*_best` theorems use exactness to establish minimality under
concretization inclusion. They do not establish completeness of the whole
analyzer, or bestness of every instruction transformer.

Comparison restrictions are calculated **at CMP**. The implementation keeps
whole restricted environments and then classifies their saved outcomes.
Signed-word sign partitioning supports unsigned classification. At a branch,
known outcomes select the corresponding successor; unknown saved results are
enumerated conservatively. Intermediate writes transform the environments but
preserve saved comparison outcomes. The existing regression
`backward_write_does_not_restore_old_operand` demonstrates why this matters:
a branch can select values 13..14 after a comparison of earlier values 3..4
with 5 and a subsequent addition of 10.

A specific precision limitation remains: `order_branch_value` selects a PC
using an enumerated Boolean outcome but retains the original optional flags.
Thus an unknown signed-less flag can remain unknown even in the taken branch
row. Unknown signed/unsigned flags can also produce duplicate target rows.
`AssemblyDomainReviewTests.v` records both behaviors and proves exactness of
Boolean enumeration. This is conservative, not an unsound restriction. The
existing `order_successors_sound` theorem covers all represented input states,
not just producer-reachable rows. No branch-level best-transformer claim is
justified by the current implementation. Refining the saved outcome in each
successor is a possible later precision improvement, not required for the
current soundness result.

## What is, and is not, formalized as an adjunction

The reviewed implementation provides interval concretization, sound inclusion,
least endpoint hull joins, exact elementary backward restrictions and the
operand image/preimage adjunction. It does **not** package a general interval
abstraction function over arbitrary concrete sets together with its full
Galois-connection theorem. That familiar mathematical construction must not be
reported as an already mechanized repository theorem. Nor does the operand
image/preimage adjunction substitute for it: they have different domains.

The existing acceptance proof is founded on the explicit concretizations,
initial containment, transformer containment and fixed-point induction. It
remains valid without a newly packaged interval adjunction. If the next goal
is a uniform calculational presentation, the appropriate additional proof
work is to define a canonical bottom-lifted Word32 interval domain, prove its
hull adjunction, and connect its operations to the current representation.
This would expose the mathematical interface; it would not authorize changing
Word32 arithmetic to unbounded mathematical-integer arithmetic. Arithmetic
substitution in potential checking still requires the proved nonwrap premises.

## Three separately checked guarantees

1. **Values:** initial inclusion and every kernel-derived successor's coverage
   establish an inductive overapproximation of all reachable states. Supplied
   invariants need not be least or producer-generated. Threshold extrapolation
   in the producer may lose precision. The current executable iterates until
   its value proposal passes checking, with no user iteration-round argument;
   older fuelled proof APIs remain separate. Neither yields a traversal bound.
2. **Counts:** a nonnegative potential, an initial upper bound and the local
   decrease inequalities bound selected instruction visits on every finite
   prefix. An uncounted infinite loop is compatible with this result.
3. **Termination:** separately checked bounded progress ranks decrease on
   uncounted transitions. Combined with the potential argument and supported
   transition progress, they exclude infinite executions and establish the
   declared exit for maximal finite executions.

`relational_source_count_sound` and `relational_source_total_sound` express the
second and third guarantees over independently parsed source semantics. The
dense checker refines those checks for arbitrary accepted evidence. Its theorem
does not assume correctness of inference or of the optimizer. Failure to infer
a certificate does not demonstrate nontermination or an unbounded count.

## Boundary and next step

The certificate text codec, CLI binding of independent inputs, extraction and
runtime bindings remain documented executable trust boundaries. The exact
source grammar and supported instruction subset constrain the theorem. The
full bit-complexity proof remains deferred; the structural indexing result
must not be advertised as linear time in certificate bytes regardless of
arithmetic and normalization costs.

No semantic defect requiring a repair was identified by this review. Two
statements require qualification: “intervals are the only domain” describes
only numerical values, and “the backward transformer is best” applies to the
proved elementary restrictions, not every composed branch/analysis step.

Recommended next work, before expanding the ISA or adding memory, is the
canonical interval-domain/adjunction adapter above. It directly addresses the
requested calculational interface while retaining the existing checker and
its separately proved count/progress results. The branch precision improvement
can follow with its own refinement proof. Neither has been implemented in
this review.

## Status after interval-interface implementation

The proposed interval interface and adapters are now implemented in
`WordIntervalDomain.v` and `AssemblyIntervalDomain.v`. The general adjunction
uses a constructive hull-closed semantic representation; a separate bottom-
lifted endpoint representation has proved normalization, order, uniqueness,
finite-hull, join and backward-restriction adapters. See `INTERVAL_ADJUNCTION.md`
for the exact statements and constructive representation boundary. The earlier
absence finding above records the pre-implementation review, not the current
state. Branch precision, timing integration and deferred bit costs are unchanged.
