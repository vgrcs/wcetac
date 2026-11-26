# Input-dependent nested bounds and polynomial potentials

This milestone establishes two separate results. It does not conflate a
numeric bound calculated for an input box with a symbolic assembly certificate.

## Executable assembly result

`examples/assembly-counts/nested-input.s` resets r1 from r2 using ADD immediate
zero. It decrements r1 in the inner loop, then r0 in the outer loop. The initial
inner value is unknown. With r0 in [1,3] and r2 in [1,5], the producer finds and
the independent consumer checks an upper bound of 15 visits to address 4.
Both initial zero flags are covered. With both upper limits 10^6, the checked
bound is 10^12; arbitrary-precision certificate arithmetic does not wrap.
Instruction values and arithmetic remain Word32.

Coefficient proposals now include endpoints of the independently checked
interval of a cross-register assignment's source. These endpoints are hints,
not assumed loop counts. The resulting potential uses the numeric inner upper
limit as a coefficient, and every local inequality is still checked. There is
no consumer search, changed value domain, or new evidence format. The existing
candidate budget remains explicit; this is not complete nested-loop inference.

`AssemblyInputProductTests.v` supplies the input-box certificate directly and
instantiates the existing source termination theorem. It rejects bound 14 and
an initial inner-limit interval changed to [1,6]. Runtime tests additionally
cover limits 1, 5, 17 and 10^6, evidence export/replay and altered assumptions.

## Symbolic polynomial result

`NestedProduct.v` defines an independent reset-loop counting model, with outer
counter n, inner counter i, fixed input limit m and a phase indicating whether
execution is inside the inner loop. Its potential is

- Outside the inner loop: n*m.
- Inside: (n-1)*m+i.

Reset sets i=m and preserves the potential. An inner decrement consumes one
unit. Finishing the inner loop decrements n and preserves the potential.
All three identities are proved symbolically over integers. The invariant
requires n>=0, m>=1 and, inside the loop, n>=1 and 0<=i<=m. The incoming inner
value outside the loop is arbitrary and is discarded by reset.

A separate progress rank handles reset and outer-finish transitions; it does
not derive counts from invariant convergence. Composition with `PotentialCount`
and `CountProgress` proves prefix bound n*m, existence of a terminating path,
exclusion of infinite executions, and exactly n*m visits on every maximal
finite execution. The source assumptions and terminal cases are explicit.
Tests instantiate zero outer count and a trillion visits without unfolding.

This is a genuine bilinear potential but not an implementation of a general
polynomial abstract domain or a polynomial assembly evidence checker. No new
axiom or producer-correctness premise is used in these proofs.

## Assembly refinement and executable symbolic profile

`AssemblyProductBridge.v` now proves the assembly-to-model connection for the
seven instructions in `nested-input.s`. Reset, inner decrement and outer
finish project to model transitions. Comparison and branch steps preserve the
projection and decrease a separate instruction-position rank. The preserved
machine invariant justifies the saved comparisons, unchanged limit register
and nonwrapping Word32 arithmetic. It allows arbitrary initial r1 and flags.

`AssemblyProductSource.product_checked_source_bound` connects verified source
loading and executable input checks to all-prefix bounds, termination and
exactly initial(r0)*initial(r2) visits to address 4 on every maximal execution.
Both input registers must be positive signed Word32 values. The model's n=0
case does not apply to this assembly's do-while shape. Other registers are
unconstrained; entry PC is 0 and the drained source exit is 28.

The specialized extracted checker is available from the checkout root:

```sh
./wcetac-assembly-product-bound examples/assembly-counts/nested-input.s 1 3 1 5
python3 examples/assembly-counts/check-product.py
```

Arguments are source, outer lower/upper bounds, inner-limit lower/upper bounds,
and an optional proposed traversal bound. The default proposal is the product
of the upper endpoints; the extracted checker validates it. Product arithmetic
is exact and arbitrary precision. It accepts the entire positive signed Word32
input range without enumerating executions. The accepted count is not time.

This route recognizes the parsed instruction sequence, permitting label and
comment changes, then instantiates a proved symbolic theorem. It does not
consume the affine v1/v2 evidence formats, perform invariant convergence, infer
coefficients or search polynomial expressions. A different instruction sequence
returns Unknown; invalid intervals or an understated bound return InvalidEvidence.
The OCaml I/O/argument wrapper and extraction/runtime bindings remain explicit
runtime assumptions; source loading and semantic checks are extracted.

The generic model remains independent of assembly. Existing numeric affine
production/checking is retained. General polynomial evidence, automatic degree
selection, variable increments, changing limits and deeper nesting remain open.

## General supplied polynomial evidence: first checker

`AssemblyPolynomial.v` defines arbitrary finite polynomial expressions with
integer constants, canonical register reads, addition and multiplication. It
proves interval evaluation sound and register substitution correct. These are
potential expressions, not a new abstract value domain. Registers retain the
existing interval concretization and Word32 instruction semantics.

`AssemblyPolynomialPotential.v` checks location-indexed expressions for any
supported instruction map. It validates the supplied value invariant, initial
upper bound, nonnegativity and each kernel-generated successor. The initial
local inequality rule compares the predecessor potential's interval lower bound
with the successor potential's interval upper bound plus the selected charge.
This is sound but deliberately incomplete: it loses cross-state correlation.
It does not assume nonwrapping integer instruction arithmetic.

`AssemblyPolynomialTermination.v` reuses the independent progress checker.
`AssemblyPolynomialSource.v` proves source-facing arbitrary-program,
arbitrary-evidence count and termination theorems. The count-only entry point
ignores progress fields; termination requires them. No recognized program,
register assignment, producer result or convergence argument is a premise.

The extracted OCaml library exposes `polynomial_source_count_check` and
`polynomial_source_total_check`. Build and run its independent fixtures with
the pinned environment and a populated external proof build:

```sh
python3 formal/test_assembly_polynomial.py /tmp/wcetac-loop-build
```

This is a checked library interface, not yet a standalone polynomial certificate
file format or inference CLI. Existing affine executables remain unchanged.

Regression evidence uses the product r3*r4 over an interval box and checks
rejection of omitted successors, wrong bounds, unsupported PC expressions and
an invalid nonwrapping assumption. Count-only acceptance with invalid progress
and total-check rejection make the separation explicit.

**Still open:** relational polynomial inequality checking. The first interval
rule cannot generally prove product-potential conservation across a nested
reset loop. The already proved substitution lemma must be connected to justified
Word32 instruction effects, followed by checked algebraic normalization and
inequality witnesses. Only then should automatic polynomial evidence generation
and a serialized evidence format be added. The specialized product profile
remains the route for the previously proved symbolic nested-loop result.

## Reuse audit and relational rewrite adapter

The relevant reuse target is **Pastis, Automated Resource Analysis with Coq
Proof Objects (CAV 2017)**, particularly sections 5 and 8. The earlier
Compositional Certified Resource Bounds/C4B archive defines a quantitative logic
for resource-aware C; Pastis's parameterized CFG and rewrite certificates are a
closer fit for this assembly extension. The existing `reuse.json` already
recorded adaptation of `CFG.PA_VC / ia_sound`. The prior claim that only the
high-level mathematical idea had been reused understated that existing work.

Inspected sources:

- Paper: https://www.cs.cmu.edu/~janh/papers/CarbonneauxHRS17.pdf
- Artifact: https://github.com/academic-archive/cav17-pastis/tree/caf9914e9eee59e8294d6b81c100ac4122e52381/source/coq
- C4B proof archive: https://www.cs.yale.edu/homes/qcar/aaa/data/proofs.zip

The pinned artifact's `RewriteF.v` interprets a rewrite DSL into hypotheses and
an inequality. `rewrite_ast_semantics` proves the inequality from those
hypotheses. Its product rule multiplies an inequality by a proved nonnegative
quantity. `Tactics.v` separates rewrite assumptions from conclusions and uses
`ring` for algebraic identities. This is proof-object certification by Coq,
not an extracted Boolean checker for arbitrary polynomial identities.
`rewrite_ast` also has max0 and binomial-related rules; we have not ported them.
The inspected sources use the older Omega tactic and project utility lemmas;
no compatibility with our pinned stack is assumed. File hashes are in
`reuse.json`. No upstream implementation was imported or relicensed.

`AssemblyPolynomialRewrite.v` adapts a small subset independently:

| Existing mechanism | Project adapter | Check or proof required |
| --- | --- | --- |
| Nonnegative rewrite functions | `polynomial_rewrite_sound` | Interval leaves, nonnegative weights, products and sums |
| Weakening by nonnegative remainder | `polynomial_weakening_sound` | Kernel-checked identity before = after + charge + remainder |
| Assignment substitution | `polynomial_nonwrap_substitution` | Existing `affine_nonwrap` and interval concretization justify Word32 identity |
| Local instruction obligation | `polynomial_add_step_weakening`, `polynomial_sub_step_weakening` | Actual declared instruction transition, not a supplied successor |
| Algebraic equality proof | Rocq's existing `ring` | Produces a proof term checked by the kernel |

The interval-only executable rule remains unchanged. Extraction additionally
exposes rewrite-side-condition checking; **it does not validate the algebraic
identity**. Passing a rewrite check alone cannot certify a traversal bound.
No identity proof is replaced by an axiom or an untrusted Boolean.

A regression proves the actual `sub r3,r3,#1` step over the broad input box
r3,r4 in [1,10^6] with potential r3*r4 and charge 1. The identity leaves remainder
r4-1, which is nonnegative. The old independent endpoint rule rejects that box.
Further tests prove the reset and inner-tick identities of the nested product
potential, reject negative multipliers and unjustified nonwrapping subtraction,
and prove that a false two-tick identity cannot hold.

The local Word32 adapter is now connected to the proof-object source route
described below. For executable evidence exchange, reuse a verified algebraic
normalizer/reflection checker (or retain kernel-checked proof objects explicitly);
do not assume an arbitrary polynomial equality because its generator says so.
Automatic polynomial inference, rational coefficients, max0/binomial rules and
new serialized certificates remain separate subsequent work. Value analysis
continues to use the existing interval abstraction and backward guard filtering.

## Complete relational source certificates (proof-object route)

`AssemblyPolynomialCertificate.relational_certificate` packages separately:

1. Successful immutable value-invariant checking on the supplied original program.
2. Valid polynomial forms, nonnegativity on all annotated states, and an initial
   numeric upper bound obtained from the existing interval interpretation.
3. A Rocq proof of the potential inequality for **every** state represented by
   **every** supplied row and **every** actual successor from that state.

No reachability or producer-origin premise restricts the local obligation.
An annotation cannot omit an inconvenient successor: the value checker must
cover it and the universally quantified local proof must cover its transition.
This record is in Prop; it is a kernel-checked certificate, not executable data
whose proof fields can be erased and then treated as accepted.

`AssemblyPolynomialRelationalSource` uses the existing independently verified
source loader and layout correspondence. Its theorems quantify over arbitrary
source text, value annotations, polynomial expressions and selected addresses:

- `relational_source_count_sound` proves the numeric all-prefix traversal bound.
- `relational_source_symbolic_count_sound` proves count <= Phi(initial state),
  retaining symbolic input dependence instead of only the box-wide number.
- `relational_source_total_sound` additionally checks the existing independent
  progress evidence and proves terminating execution, exclusion of infinite
  executions and correct exits for maximal finite executions.

The count-only certificate ignores the progress fields. General source/count
composition reuses `PotentialCount` and the progress composition reuses
`CountProgress`; no polynomial-specific convergence or execution unfolding is
introduced. No new extracted-checker complexity claim is made for kernel proof
checking or for generated algebraic proof terms.

`AssemblyPolynomialRelationalTests.v` supplies a complete certificate for:

```asm
loop:
  sub r3,r3,#1
  cmp r3,#0
  bne loop
```

Both initial zero flags and unknown stored signed/unsigned comparison outcomes
are covered. r3 and r4 range independently over [1,10^6]; other registers are
top. The supplied potential is r3*r4 and the selected count site is address 0.
The source theorem proves the symbolic upper bound initial(r3)*initial(r4),
the box-wide bound 10^12 and termination. This deliberately loose polynomial
bound exercises relational certification; the loop itself only decrements r3,
so this example is not a claim that a product is its tight count. It is not a
new recognized-program special case: the theorem accepts any supported source
with discharged obligations. No step sequence is enumerated over the input box.

The local decrement invokes `polynomial_word_update_weakening` with the checked
remainder r4-1. Comparison and branch transitions preserve the potential.
The old independent-endpoint polynomial checker rejects the same evidence.
Regressions reject omitted rows and an understated initial bound, and show that
invalid progress prevents total certification while leaving count certification
available.

**Remaining:** reflection/normalization for independently serialized algebraic
identity witnesses, or a deliberate user-facing Rocq proof-object workflow;
automatic polynomial inference; general nested-loop evidence generation. These
proof-object source certificates have not been promoted into the extracted
Boolean checker or the existing root executables.

## Executable reflected identity and source checking

The earlier proof-object route now has an executable counterpart.
`AssemblyPolynomialIdentity.v` **directly imports** the pinned Stdlib
`EnvRing.norm_aux`, `norm_aux_spec`, `Peq` and `Peq_ok`; it does not implement a
new polynomial normalizer. The adapter reifies register expressions with their
canonical identities and proves evaluation correspondence. Constants and
coefficients use exact integers. Stdlib's existing LGPL-2.1 boundary and notices
are retained; no library source is copied into the BSD project modules.

`polynomial_identity_check_sound` connects a Boolean result to equality of
our expression evaluations for every register file. Consequently
`polynomial_rewrite_identity_check_sound` produces the previously required
rewrite identity from executable evidence checking. Register aliases,
commutativity, distributivity, negative coefficients and arbitrary finite
polynomial degree are supported by this equality check. This is equality
checking, not a complete decision procedure for polynomial inequalities.

`AssemblyPolynomialReflected.v` computes the pre-expression of each potential
from the actual instruction. ADD/SUB substitution requires the existing checked
nonwrap condition. Comparison and branch instructions preserve registers.
Kernel-generated value successors determine every outgoing obligation. A
supplied (source PC, target PC) rewrite witness must be found and pass both its
nonnegativity check and reflected identity check. Missing witnesses fail; the
producer cannot supply trusted successor states or trusted equality answers.

`reflected_potential_sound` converts successful Boolean checking into the
already proved `relational_certificate`. `AssemblyPolynomialReflectedSource`
then exposes pure extracted functions:

- `reflected_source_count_check source initial sites evidence witnesses`
- `reflected_source_total_check source initial sites evidence witnesses`

Their soundness compositions reuse the earlier count, symbolic-count and
termination theorems. Total checking adds the independent progress check.
No producer correctness, solver invocation, value convergence or loop unfolding
is a premise of either consumer.

The extracted tests independently supply two complete certificates: the broad
countdown with product potential and the nested reset loop. The nested case
accepts r0 in [1,3], r2 in [1,5], unknown initial r1, and both initial zero flags;
it proves count <= initial(r0)*initial(r2) and numeric bound 15, with termination.
It uses the general checker, not `product_source_admit` or a recognized-program
theorem. The number 15 is an upper bound on visits to address 4, not timing.
False identities, missing branch witnesses, omitted invariants, changed source,
negative rewrite weights, understated bounds and unproved nonwrap substitutions
are rejected. The original interval-only consumer remains available.

Run the extraction regression suite in the pinned environment with a populated
external proof build:

```sh
python3 formal/test_assembly_polynomial.py /tmp/wcetac-loop-build
```

**Interface limits:** this is an extracted OCaml library over typed evidence.
A serialized certificate codec and a standalone file-checking CLI are still
pending; the root affine executables are unchanged. Automatic polynomial
inference is also pending. Normalization can expand expressions substantially;
no linear bound in input-expression size or enforced checking budget is claimed
for this route. Unsupported wrapping substitutions fail conservatively. The
count and value analyses remain separate, and no new abstract value domain is
introduced.

## Restricted automatic product-template inference

`../ocaml/producer/assembly_polynomial_search.ml` now constructs potentials and rewrite
witnesses automatically from the source and independently checked value rows.
It does not inspect labels, recognize an instruction sequence, or receive
potential expressions. The interface is a producer library with a solver
callback; a fixture executable exercises the complete inference/checking route.
It is not yet integrated into the root command-line programs or a serialized
polynomial evidence format. Value invariant production remains a separate stage.

This is a restricted adaptation of Pastis section 6: at each program point,
choose a basis and solve linear coefficient identities for each derived edge.
For this producer the bases are `1`, `r-lower`, and products of two distinct
shifted registers. Lower endpoints cover all supplied rows at that point.
Completely unconstrained registers are omitted. Coefficients are nonnegative
integers in this shifted basis; expanded polynomials may have negative terms.
The optional GLPK helper searches coefficients 0 through 2. Affine bases are
tried first, then pairwise products. Squares, higher degrees, rational
coefficients and arbitrary rewrite rules are not searched. These are producer
limits, not restrictions on the verified checker or soundness theorem.

The instruction pre-expression is computed by the existing extracted operation,
including its nonwrap tests. Each edge constrains source potential minus the
substituted target potential minus its charge to a nonnegative linear
combination of source basis expressions. The producer builds those combinations
as existing rewrite witnesses. All coefficients and reconstructed expressions
are passed to the unchanged reflected source checker. Its result alone permits
`Inferred`; solver failure, failed checking or unsupported templates return
`Unknown`. Progress ranks are inferred separately by finite difference
constraints and checked by the existing progress checker when totality is
requested. Count-only inference does not require those ranks.

`../ocaml/producer/polynomial_template_solver.py` uses the installed GLPK shared library
through Python ctypes; neither Python nor GLPK enters the proof dependency chain.
Floating solver output is rounded into integer proposals, first checked against
exact coefficient equations, then independently checked semantically by the
extracted consumer. The helper has a ten-second process alarm. Producer variable
and equation budgets are explicit (the test adapter uses 4096 and 16384).
These budgets do not constrain value fixed-point convergence or execution counts.
No claim of completeness or polynomial-time inference is made.

The extraction suite now includes automatic discovery of the nested-loop entry
potential `r0*r2`, numeric bound 15, both zero flags, and unknown initial r1.
Renaming the registers to r7/r8/r9 and changing labels still succeeds. Countdown,
invalid invariants, false solver proposals, exhausted budgets and an uncounted
control cycle are also covered. Fixtures supply value rows only, not potentials,
rewrite witnesses or progress ranks. Run the same `test_assembly_polynomial.py`
command above with GLPK available. No change to any Rocq theorem is required:
this is an untrusted evidence producer for the already kernel-checked interface.

## Source command-line integration

The separate `wcetac-assembly-polynomial-counts` executable now runs the restricted
producer on assembly files. No supplied value rows or polynomial fixtures are
needed. `ExtractAssemblyPolynomialValues.v` extracts the existing value
operations into a separate module; the untrusted driver iterates the threshold
value transformer until invariant checking succeeds or stabilization fails.
There is no round argument. Field-by-field conversion passes exact intervals,
flags and PCs into the polynomial checker, which independently rechecks them.
No unsafe cast or value-producer correctness premise is used.

Each requested initial flag is processed independently. Success is published
only after all alternatives pass, and their numeric bounds are combined by
maximum. Registers default to all Word32 values; PC defaults to zero. Source
loading, local successor obligations, polynomial identities, count checking and
optional progress checking remain the existing extracted operations. The
separate value/solver modules do not enter the pure checker extraction.

Twelve file-based regression cases cover inferred nested invariants and product
potentials, register renaming, countdown, unknown initial registers, separate
prefix/termination verdicts, malformed intervals/sites, unsupported memory,
wrapping arithmetic, solver failure and template budgets. The whole polynomial
suite comprises 59 checks. See `examples/assembly-counts/README.md` for commands.
A serialized polynomial evidence format and standalone evidence-file verifier
remain pending. No additional Rocq theorem or semantic admission is introduced.

## Exchangeable polynomial evidence

`--export FILE` now saves `WCETAC-POLYNOMIAL-EVIDENCE-1`, with fixed semantic
profile `word32-ordering-polynomial-v1`. The transport includes source bytes,
count sites, initial interval assumptions, requested count/termination mode,
and one certificate for each admitted initial zero flag. Exact polynomial
constructors and rewrite trees are preserved; there is no executable payload
or OCaml Marshal decoding.

`wcetac-assembly-polynomial-verify` is a separately linked consumer containing
only `assembly_polynomial`, `assembly_polynomial_evidence`, runtime libraries
and its input wrapper. It requires independent source, sites and initialization
arguments and rejects mismatches or missing alternatives. It invokes the existing
reflected source checker on every reconstructed certificate before publishing
the maximum bound. It does not link the value producer, search module, solver
adapter or Python helper. Its count-only route does not require progress; total
checking retains the independent progress obligation.

The text decoder enforces a 32 MiB file limit, 10,000-character integers,
100,000-element lists, 100,000 total expression/rewrite nodes and depth 64.
Malformed syntax, unsupported format/profile identifiers, invalid register
indices or intervals, trailing data and failed semantic evidence are invalid.
Explicit decoder budgets produce `Unknown`. These are transport limits, not a
claim of linear-time polynomial normalization or a timeout on all kernel work.
The codec, independent-input wrapper, extraction and arithmetic runtime remain
explicit trust assumptions; byte-decoder correctness has not been mechanized.
The existing theorem applies to the typed inputs passed to the extracted checker.

The 24 transport tests cover independent replay without subprocess lookup,
roundtrip reconstruction, changed source/initial assumptions/mode/flags,
malformed and oversized data, omitted invariants/forms/witnesses/progress,
false identities, negative witness weights, missing alternatives and understated
bounds. Together with the earlier extraction, inference and source CLI checks,
the targeted suite contains 83 tests. The root producer and verifier can be
rebuilt by `formal/test_assembly_polynomial.py`; examples are in the example
README. No new semantic theorem or trusted solver premise is introduced.

## Indexed coverage for the current templates

The default export is now `WCETAC-POLYNOMIAL-EVIDENCE-2`. For each initial
alternative it adds an entry-row index and one coverage-index list per supplied
invariant row. Each list must match the kernel-derived successor list exactly.
The producer may search for indices; the consumer does not. Missing, extra,
negative, out-of-range, false-infeasibility and native-index-wraparound references
cannot establish coverage.

`AssemblyOrderIndexed.v` instantiates the existing `InvariantArray` checker.
It uses checked primitive-array allocation/access, not list indexing disguised
as a function. `order_indexed_refines` proves that accepted indexed evidence
implies the previous `order_check` result, without executing the old search.
`order_indexed_work_exact` reuses the generic work theorem: for successful
coverage checking the counters are exactly N annotation visits and E successor
reference visits. The initial inclusion check is additional constant work.
The existing primitive-array/native-index specification assumptions remain
explicit; no project semantic axiom or producer correctness assumption is added.

`AssemblyPolynomialIndexed.v` composes this result with the unchanged local
polynomial and progress checks. Its refinement and source-certificate theorems
preserve prefix bounds and termination for arbitrary supplied evidence. The
indexed profile admits syntactic polynomial degree at most two, including
all current affine/pairwise-product producer templates; it does not require
producer origin or least value annotations. For 15 registers the expanded
quadratic basis has at most 136 monomials (including possible squares after
instruction substitution). Coefficient bit lengths still matter. General
higher-degree evidence uses the retained reference route.

The verifier prints `COVERAGE_MODE`, `COVERAGE_ROW_VISITS` and
`COVERAGE_EDGE_VISITS`. `--reference` runs the previous checker for comparison;
version-1 files automatically use that route. A tenfold duplication of valid
nonleast annotations causes exactly tenfold indexed row/edge visits. This
instrumentation counts the invariant coverage component, not every operation
of the complete verifier. Indexed evidence above degree two returns `Unknown`.

**Complexity boundary:** this iteration removes the E*N annotation-coverage
search. With successor derivation and domain operations accounted separately,
coverage allocation/validation is O(N+E), with O(N+E) storage. The mathematical
visit bound is proved; primitive-array constant-time access and extraction are
runtime assumptions. The remaining program, potential, witness, site and rank
association-list lookups still cost linear time per lookup. Whole checking is
therefore not yet linear: its structural estimate remains
F(source)+decode+O((N+E)*(P+F+W+K+R))+A, where F/W/K/R are the respective
potential/witness/site/rank table lengths and A is local algebra and arithmetic.
The next repair is validated indexing of these tables. A tight operation/bit
bound for the reused normalizer is also not claimed. The bounded-degree gate
prevents applying this profile's analysis to unrestricted polynomial evidence.

### Dense semantic lookups (current)

`AssemblyPolynomialDense.v` completes the structural indexing repair. The
version-2 verifier now uses it by default and prints `LOOKUP_MODE=dense`.
`--reference` and legacy version-1 replay remain available. The wire fields and
count/termination interpretation are unchanged.

The kernel builds five tables, with `4 * instruction_count + 1` slots each,
from the independently parsed program and the supplied potential, count-site,
rank and rewrite lists. `DenseLookup.dense_build_spec` proves pointwise agreement
with list lookup. Construction folds from the right, preserving first-match
semantics for duplicate potential/rank keys. Every key is checked before native
index conversion; negative, out-of-range and huge keys cannot wrap. Absent
entries retain the reference defaults. Rewrite records are indexed by source
PC, with their target identities preserved. A checked bucket has at most two
records, so its target search is constant-sized; this is proved by
`polynomial_tables_bucket_bound`. This replaces the earlier proposed per-edge
attachment without changing the wire format. Oversized buckets and keys outside
the program/exit table are invalid evidence for this dense representation; the
reference route retains its more permissive list representation.

`polynomial_dense_source_refines` proves that dense acceptance implies the
previous source checker result. The composed count and total soundness theorems
therefore apply to arbitrary accepted evidence. The proof uses pointwise lookup
agreement, without adding functional extensionality or a producer-origin premise.
The existing primitive-array assumptions remain explicit. The coverage work
bound is also proved for the dense entry point. No slow reference check runs
inside that entry point: the extraction test audits its reachable call graph.
The CLI's separate count-site membership validation now also uses a dense
program table, avoiding a remaining K-by-P scan outside the kernel.

For P instructions, N annotation rows, E derived successor/reference slots,
and F/K/R/W potential/site/rank/witness records, structural processing is

```
F_frontend(source) + decode(C) + O(P + N + E + F + K + R + W) + A_local
```

under the existing primitive-array model. Table initialization takes O(P),
each input list is folded once, and the witness-capacity scan takes O(P).
Coverage, potential and progress are distinct constant-number passes over
rows/derived successors. There is no convergence, optimizer invocation or
loop-count unfolding in checking. Memory for the indices and coverage is
O(P + N + E + W), in addition to the input evidence and algebraic temporaries.

`A_local` includes interval operations, substitution, expression traversal,
reflected polynomial normalization and exact arithmetic. It includes repeated
use of a shared expression at different local obligations. Equivalently one
can write `O(S_local)` only if S_local explicitly includes those local costs;
it must not silently mean certificate byte length. The degree-two/15-register
restriction bounds the canonical monomial support by 136, but does not bound
input AST size or coefficient bit lengths. This iteration does **not** claim a
mechanized tight operation/bit bound for the Stdlib normalizer or the decoder.
The generic visit theorem and table/bucket refinements are mechanized; the
above aggregate structural estimate is the documented cost argument for the
implementation. The producer remains a bounded combinatorial search.

### Agreed stopping point (2026-11-11)

Further bit-complexity proof work is deferred at the user's request. Preserve
the distinction between the documented structural bound and the unproved tight
bit-cost bound for normalization, arithmetic and decoding. This limitation is
about performance guarantees; it does not add a premise to the existing
acceptance soundness theorem. The executable's codec/runtime trust boundaries
remain separate and must continue to be stated.

Before broadening the supported assembly subset, the proposed next review is
the previously deferred interval/flag/control representation review: identify
each concretization, distinguish abstract values from program-point indexing
and collecting successor lists, and check the backward guard calculation.
This is a proposed next step, not work started by recording this stopping point.

The representation review is now recorded in `ASSEMBLY_DOMAIN_REVIEW.md`.
It preserves the deferred bit-cost boundary, identifies the precise elementary
backward exactness results, and separates the unformalized general interval
adjunction from the already proved acceptance theorem. Its regression witnesses
are in `AssemblyDomainReviewTests.v`; no checker behavior was changed.
