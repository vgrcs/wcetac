Manuscript correction register — 25–26 October 2026
==============================================

This review examines the mathematical statements and printed definitions in the
thesis and the 2015 article, then separates them from correspondence with the
current executable. It is a targeted review, not a completed formal verification
of either manuscript. Existing calculational derivations are reused. If an
operation is derived as `alpha . F . gamma`, or by justified overapproximation of
that construction, its soundness follows from the derivation; an unrelated
after-the-fact proof is unnecessary.

The thesis is the supplied `24557.pdf`; the article is *Certifying execution time
in multicores*, Science of Computer Programming 111 (2015), pp.505–534,
DOI `10.1016/j.scico.2015.06.006`. Page references below are printed page numbers.
The equations and code relevant to the confirmed findings were checked against
rendered PDF pages, not just text extraction. No changes have been made to those
source documents, and these notes are not an author-approved erratum.

| ID | Finding | Evidence status | Consequence |
| --- | --- | --- | --- |
| M1 | LP verification omits multiplier signs | Confirmed; exact counterexample | The listed acceptance conditions are insufficient. |
| M2 | TU proposition quantifies over all solutions | Confirmed; elementary counterexample | Correct the theorem statement and its proof sketch; retain the justified network relaxation. |
| M3 | Best abstraction is treated as complete | Confirmed; finite counterexample | Correct a local equality inference; the following sound approximation theorem survives. |
| M4 | Signed interval operations conflict with printed Word32 concretization | Confirmed; explicit values | Repair the representation and modular arithmetic correspondence. |
| M5 | Fixpoint checking is described as proving leastness | Confirmed; finite counterexample | State the inductive-invariant guarantee, or supply an additional leastness witness. |
| M6 | Loop-count extraction from value stabilization | Manuscript correspondence theorem open; executable undercounts reproduced | Establish correspondence to concrete traversal counts, not only invariant closure. |
| M7 | Recursive checker reduction discards body transitions | Open preservation obligation | Show how every cost and bound used by the LP remains validated. |
| M8 | LR abstraction mixes numerical and set orders | Confirmed formalization ambiguity; no unsafe LR example established | Specify consistent domains, context and transformer correspondence. |
| M9 | Guard calculation misjustifies an intersection step and overstates pairwise projection | Confirmed on rendered thesis p.111; elementary interval example | Replace the generic equality justification with a sound inequality and state feasible-pair containment. The backward interpretation method remains valid. |

The companion [proof-to-code map](PROOF_CODE_MAP.md) identifies executable
functions, including recovery changes. The [LP argument](LP_CERTIFICATE_ARGUMENT.md)
and [loop-bound investigation](LOOP_BOUND_AUDIT.md) develop the two priority items.

The finite witnesses for M1–M5 can be checked independently of the analyzer:

```sh
python3 scripts/check_manuscript_witnesses.py
python3 scripts/check_manuscript_witnesses.py --json
```

The script uses exact integer/rational calculations. It validates selected
counterexamples and, for M3, all adjunction pairs in a small finite domain. It is
not a proof assistant, does not validate the complete analyzer, and does not
claim that every affected manuscript statement leads to a wrong benchmark value.

## M1: correct the LP acceptance conditions

Locations: thesis §7.2.4, pp.151–152; article §5.2.2, pp.522–523.

The prose initially invokes feasible primal and dual solutions, which is a valid
premise for strong duality. The displayed verification checklist and the thesis's
printed `checker`, however, do not check the multiplier signs needed to establish
dual feasibility for a received witness.

Consider `max 2p+q`, with `p+q=1`, `p<=1` and `q<=1`. These constraints also imply
`p,q>=0`. In row order (equality, first capacity, second capacity), take primal
`(0,1)`, multipliers `(2,0,-1)` and claimed objective `1`. The primal is feasible,
`yA=c=(2,1)`, and `cx=yb=1`. Yet `(1,0)` has objective `2`. The negative multiplier
belongs to the upper bound on `q`; it is invalid. Equality-row multipliers are
unrestricted, so imposing nonnegativity on every multiplier is not the repair.

The executable's actual free-column model needs the following formulation. For
equality rows `E x=e` and upper-bound rows `U x<=u`, a dual witness must satisfy
`E^T lambda + U^T mu = c` and `mu>=0`; `lambda` is unrestricted. Then for every
feasible `z`, `c^T z <= lambda^T e + mu^T u`. A feasible primal with the same
objective establishes optimality. The detailed argument and code mapping are in
[LP_CERTIFICATE_ARGUMENT.md](LP_CERTIFICATE_ARGUMENT.md).

Suggested manuscript correction: state all variable domains and row types,
include their dual feasibility conditions in the checklist, and justify the
arithmetic used to evaluate them. The prior recovery's exact checker addresses
these conditions; this iteration adds a direct regression for the small
counterexample above. That does not prove the generated costs or capacities sound.

## M2: qualify integrality and repair the TU argument

Locations: article §5.2.3, Proposition 1, pp.523–524; related wording in thesis
p.148 and article p.522.

`0<=x<=1` is a TU system with integer right-hand side, but `x=1/2` is feasible.
The appropriate conclusion is that vertices are integral when the right-hand
side is integral. For the intended network model this permits an integral
optimal basic solution; it does not require every feasible or optimal point to
be integral. Fractional points do not refute the relaxation.

The article's cofactor proof sketch also needs repair: opposite signs of terms
in a determinant expansion do not imply cancellation unless the corresponding
minors have equal magnitudes. The intended conservation structure instead admits
the usual incidence-matrix argument, followed by addition of independent capacity
rows. The companion LP argument supplies that route and explains its scope.

Suggested manuscript correction: replace the universal solution claim with the
vertex theorem, explicitly require integer capacities, and separate algebraic
integrality from the numerical accuracy of floating-point simplex. No statement
here extends TU automatically to arbitrary coupled loop constraints.

## M3: distinguish soundness from completeness

Location: thesis §3.6, p.38, induction step 2. Section 3.7 on the same page gives
the correct approximation inequality.

For monotone `F`, the best transformer `F# = alpha . F . gamma` gives
`alpha . F <= F# . alpha`; equality requires an additional commutation or
completeness property. Extensivity of `gamma . alpha` alone cannot supply it.

A finite counterexample uses the concrete powerset of `{0,1,2,3,4}`, interval-hull
abstraction, and `F(S)={0,2} union ({4} if 1 belongs to S, otherwise empty)`.
The concrete least fixpoint is `{0,2}`, whose hull is `[0,2]`. Best abstract
iteration is `bottom, [0,2], [0,4], [0,4]`. The abstract result is sound but strictly
less precise than abstraction of the concrete result. This example has no
infinite-chain or termination complication.

Suggested manuscript correction: qualify the equality-based argument with the
required completeness assumption, or use the inequality argument already stated
in §3.7. No change to the general sound calculational construction is required.

## M4: reconcile signed intervals with their representation

Locations: thesis pp.98–100 and the printed addition on p.104.

The join on p.99 interprets endpoints in signed order. The `conc` function on
p.100 instead uses `[l..u]` with `Word32` endpoints. Joining the singleton values
`-1` and `0` produces the encoded pair `(4294967295,0)`. Both singleton
concretizations are nonempty, but the displayed concretization of their join is
empty. Thus those printed definitions cannot simultaneously implement the stated
interval abstraction.

The addition printed on p.104 separately wraps mathematical endpoints. For
`[2147483646,2147483647] + [1,1]`, the signed result endpoints become
`[2147483647,-2147483648]`, outside the stated ordered-interval domain. Endpoint
conversion alone is not a sound implementation of the intended signed interval
arithmetic across the discontinuity.

Suggested manuscript correction: define a single signed interpretation of words
for the order, hull and concretization; define concrete arithmetic modulo `2^32`;
derive an abstract image that handles wrap explicitly, using a disjunction or a
conservative enclosing interval. Preserve explicit bottom for empty intersections.
The recovery changed some corresponding operations, but their complete
correspondence audit, including ordering and register joins, remains open.

## M5: state exactly what invariant checking establishes

Locations: article §1.1, p.507, and leastness wording on pp.509 and 520. Thesis
§7.2.5, p.154, correctly describes a post-fixed-point check.

For `F(S)=S union {0}` on subsets of `{0,1}`, both `{0}` and `{0,1}` satisfy
`F(S)=S`, but only `{0}` is least. A single equality or closure check therefore
does not establish leastness. A validated derivation from bottom, or a separate
minimality argument, would be needed for that stronger claim.

Suggested manuscript correction: describe acceptance as proving an inductive
overapproximation containing the initial states. With sound derived transformers,
that is enough for reachability safety. A valid LP certificate establishes
optimality of its particular LP instance; leastness of the abstract invariant is
not required for that statement. Precision is a separate issue.

## M6: establish a traversal-count correspondence theorem

Locations: thesis §6.4, pp.82–86, especially p.85; §6.6.5, pp.117–119; article
p.517.

The manuscript uses the number of iterations before value stabilization as a
loop bound. An invariant theorem alone cannot justify this. For example, the
ordinary interval header equation for `x in [0,N]; while (x>0) x--;` is already
stable at `[0,N]`, although an execution beginning with `x=N` takes `N` body
iterations.

This is a counterexample to the generic inference, not yet to the manuscript's
specialized unrolling algorithm. The latter can propagate a changing frontier
through pipeline states, and its `segments` are register environments rather
than just the compared operands. Those details must be respected when assessing
the argument. Equality of projected register information also needs justification
when data memory can affect later behavior.

Required result: under explicit hypotheses, every concrete trace admitted by the
initial state has each edge traversal count bounded by the corresponding emitted
capacity. Define the concrete meaning of the count component and show that the
instrumented transformations and stopping rule preserve this property. If the
analysis can instead establish only invariant closure, it must not present the
iteration count as a certified execution bound without further evidence.

The current executable investigation and its exact limitations are recorded in
[LOOP_BOUND_AUDIT.md](LOOP_BOUND_AUDIT.md). It found two terminating five-iteration
examples with reported pre-LP body counts of one and exit counts of zero. The
current CLI rejects their LPs as infeasible and emits no WCET. This establishes
a count-correspondence failure in the executable, not an accepted unsafe WCET
or, without further correspondence work, a counterexample to the manuscript's
intended full-environment semantics. Benchmark agreement cannot discharge this
obligation.

## M7: account for evidence removed by recursive reduction

Locations: thesis §7.1, pp.144–145; article §5.1, pp.520–521, Fig.7, and p.525.

Sequential functional composition is not objectionable. The question concerns
removing recursive body transitions while still trusting their costs and bounds.
Head stabilization after a valid body evaluation does not by itself show that
received body evidence is valid when that evaluation is omitted.

Required result: each original transition and each timing/count bound used by
the LP is either checked directly, reconstructed soundly, or covered by a checked
summary. The current reference replay avoids relying on the historical reduced
checker, but is not a proof that the historical reduction satisfies this contract.
No forged accepted certificate against the manuscript's full intended checker is
claimed here.

## M8: make the LR domains and state dependence explicit

Locations: thesis §8.4, pp.175–176, equations (8.4)–(8.6); article §6.2, p.529,
equations (23)–(27).

The presentation alternates between numerical bounds, singleton sets and
powersets ordered by inclusion. A union of represented bounds and its numerical
maximum need distinct definitions. However, with supplied LR bounds as the
representation inputs, singleton embedding and powerset inclusion are valid;
`{4} not-subseteq {7}` is not by itself an objection to that construction.
The LR calculation needs arrival, previous envelope, request size and server
parameters. Representation of its already supplied result does not need those
inputs again. The earlier review conflated these two stages.

These are formalization problems, not a demonstrated unsafe LR bound. After
repairing types, the union-based abstraction and inverse-image-style
concretization can form a valid Galois connection. Its relationship to the intended
numerical upper bound must then be specified. The article separately supplies the
LR service premise and recurrence in §6.1; it would be incorrect to say that it
ignores service assumptions or timing anomalies. Thesis pp.137–139 and article
p.519 address retaining hybrid states and the architectural restrictions.

The [reassessment](LR_ABSTRACTION_REASSESSMENT.md) now uses the representation
construction already given in thesis §3.4, p.36: `beta:B->A` on supplied LR
bounds, `alpha(X)=join {beta(b) | b in X}` and
`gamma(a)={b | beta(b)<=a}`. Its adjunction is exact. Numerical service
containment and local pipeline composition are separate derivation steps.
The user agreed on 2026-10-30 that the milestone requires soundness, not
completeness: `alpha . F . gamma <= F#` is the required transformer condition.
The manuscript's equality of maximum LR-abstract timing between architectural
and local control flows is a stronger claim to justify separately or explicitly
qualify. It is not equality with concrete WCET, and it is not an implementation
acceptance condition for this milestone. The review has not completed or
refuted that exact derivation. Its arrival-history example compares different
supplied inputs and does not refute the same-input claim. The
[agreed milestone](LR_ABSTRACTION_REASSESSMENT.md#agreed-milestone-soundness)
records the obligations to revisit.

The intended architecture is independent per-core analysis under an LR service
contract. Specialized TDM is an experimental comparator, not an obligation of
that analysis. The current blocking service rule is already a restricted LR
instantiation; arbitrary overlapping requests and parameterization remain
implementation work. The executable correspondence is tracked separately in
the proof-to-code map.

## M9: correct two steps in the guard presentation

Location: thesis §6.6.4.3, p.111; surrounding operand and comparison calculation
in §§6.6.4.2–3, pp.105–113. Both points were checked against the rendered page.

The displayed calculation moves abstraction through an intersection and labels
the equality with the assertion that the abstraction is a complete join
morphism. A left adjoint preserves joins; that fact does not establish
preservation of meets. For arbitrary concrete sets `A,B`, monotonicity instead
gives the sound direction

```text
alpha(A intersect B) <= alpha(A) meet alpha(B).
```

For interval-hull abstraction, `A={0,2}` and `B={1}` give bottom on the left
and `[1,1]` on the right, so equality does not hold in general. The particular
sets in a specialized register calculation might admit equality under an
additional argument; the printed join-morphism justification does not supply
one. Replacing that equality with the displayed inequality retains the required
overapproximation direction of the calculation. It does not refute the backward
abstract interpretation construction or require a different soundness method.

The same page describes the projected intervals for less-than as though every
value in the first interval were less than every value in the second. Independent
component projections do not retain that correlation. For `[0,2] < [0,2]`, the
projections are `[0,1]` and `[1,2]`; their product contains `(1,1)` as well as every
feasible pair. The correct statement is

```text
{(x,y) in A times B | x < y} subset gamma2(projectLessThan(A,B)).
```

This is precisely the containment needed by the abstraction of pairs in
equations (6.21)–(6.23). Suggested correction: use the inequality for the
abstraction/intersection step unless a stronger specialized result is proved,
and replace the universal pairwise wording with feasible-pair containment.
No conclusion about the correctness of published WCET values follows from
either presentation issue alone.

The separate [guard contract](GUARD_PROJECTION_CONTRACT.md) checks the current
initialized comparison calculation and repairs sparse saved-projection unions.
That code correspondence issue should not be conflated with these manuscript
corrections. The finite witness script above covers M1–M5; it does not claim to
check M9 or the complete branch calculation.

## Review boundary and next decisions

M1–M5 have explicit witnesses to the stated problems. They do not show that all
published benchmark values are wrong. M6–M7 need the specialized construction to
be analyzed rather than replaced with an ordinary interval algorithm in an
argument. M8 needs a consistent formal statement under the stated timing model.
M9 needs two local corrections that retain the sound calculational argument.
Recovery changes must be justified against these same obligations; matching a
published value is not a substitute for correspondence with a derivation.
