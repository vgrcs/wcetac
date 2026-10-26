# Argument for the LP certificate checker

This document gives a mathematical argument for the acceptance rule in
[`Analyzer.LPChecker`](../src/Analyzer/LPChecker.hs), and records how that rule
corresponds to the current code. It is a reviewed argument, not a mechanized
proof of the Haskell implementation, the model generator, or the complete WCET
analyzer. The claim is **optimality for the particular generated continuous LP**.
A WCET guarantee also needs a sound connection from program executions and
hardware behavior to that LP.

## Model and acceptance conditions

The model maximizes `c^T x` over free continuous columns `x`, with two kinds of
rows:

```text
E x = e          equality rows
U x <= u        upper-bound rows
x in R^n        no implicit nonnegativity restriction
```

The active v6 transfer model encodes `d_e >= 0` explicitly as rows
`-d_e <= 0`, alongside capacity rows and dynamic flow conservation. Its columns
are still free at this checking interface, so the dual equations below apply
unchanged. See the [timing composition contract](TIMING_COMPOSITION_CONTRACT.md)
for the represented-execution-to-objective argument.

The current model coefficients and right-hand sides are integers. Write `a` for
the multipliers of equality rows and `b` for those of upper-bound rows. The
corresponding dual minimizes `e^T a + u^T b`, subject to:

```text
E^T a + U^T b = c
b >= 0
a unrestricted
```

The dual column condition is an **equality** because the primal columns are
free. Equality-row multipliers may be negative. Applying nonnegativity to all
dual values would reject valid certificates. Conversely, replacing the column
equality with `>= c` is not sufficient for this free-column model.

For a supplied objective `w`, primal `x*`, and dual `(a*, b*)`, the checker
requires:

1. Positive row and column dimensions; complete, exactly indexed objective,
   primal, dual, and row maps; and no unknown column in a sparse row.
2. Finite objective and witness entries. NaN and infinities are rejected.
3. `E x* = e` and `U x* <= u`.
4. `b* >= 0` and `E^T a* + U^T b* = c`.
5. `w = c^T x* = e^T a* + u^T b*`.

## Why acceptance proves LP optimality

Let `z` be any feasible primal point. Condition 4 and primal feasibility give:

```text
c^T z = a*^T E z + b*^T U z
      = a*^T e   + b*^T U z
     <= a*^T e   + b*^T u
      = w.
```

The inequality is valid because every entry of `b*` is nonnegative. No sign
restriction is needed on `a*`, since its rows hold with equality. Conditions 3
and 5 exhibit a feasible point `x*` attaining `w`, so `w` is the maximum.
The same weak-duality argument shows that the supplied dual is optimal.

This argument does not require a solver result, total unimodularity, an
integrality assertion about the witness, or a numerical tolerance. It works for
any finite integer matrix with the supported row and column domains. Strong
duality explains the existence of certificates for suitable LPs; checking a
particular certificate only needs the inequality above.

## What was incomplete in the manuscript conditions

The thesis, Section 7.2.4, printed pp. 151–152, and the 2015 article,
Section 5.2.2, journal pp. 522–523 (PDF pages 18–19), describe objective agreement,
`Ax <= b`, and `yA >= c`. The thesis prints a checker over `Double` values on
p. 152. Those displayed checks do not include the sign constraints on
upper-bound multipliers. The surrounding discussion invokes *feasible* primal
and dual solutions; that standard duality premise is correct, but the listed
checks alone do not establish full feasibility. Equality rows must also retain
their meaning, either directly or as paired inequalities, and the column domain
must determine whether the dual column test is an equality or inequality.

A small unit-flow split demonstrates the missing sign condition without
fractional arithmetic or nonintegral capacities:

```text
maximize 2p + q
subject to p + q = 1, p <= 1, q <= 1
```

These equations describe two alternative branch flows after eliminating node
count equalities. They imply `0 <= p,q <= 1` even when columns are free. The
true optimum is 2 at `(p,q) = (1,0)`.

Take instead `(p,q) = (0,1)`, claimed objective 1, and row multipliers
`(2,0,-1)` in the displayed row order. The primal satisfies all constraints,
the weighted row coefficients equal `(2,1)`, and the weighted right-hand sides
equal `2 + 0 - 1 = 1`, exactly the primal objective. Thus all three displayed
numerical tests pass. The multiplier `-1` belongs to `q <= 1` and is forbidden.
The repaired checker rejects it for that reason.

Encoding the equality as two inequalities does not remove the counterexample:

```text
A = [ 1  1 ]      rhs = [ 1 ]      y = [ 2 ]
    [-1 -1 ]            [-1 ]          [ 0 ]
    [ 1  0 ]            [ 1 ]          [ 0 ]
    [ 0  1 ]            [ 1 ]          [-1 ]
```

Again `Ax <= rhs`, `y^T A = (2,1)`, and both objectives are 1. Every square
minor of this matrix is 0, 1, or -1. The example therefore survives total
unimodularity, integer capacities, nonnegative integer primal values, and
correct preservation of the flow equality. It challenges the incomplete
checking conditions, not LP duality or the validity of the intended relaxation.

[`LPCheckerTests`](../tests/LPCheckerTests.hs) checks both encodings against the
production checker, requires the specific negative-capacity-multiplier rejection,
and supplies valid alternatives attaining 2. A further equal-cost version
accepts the fractional optimal point `(1/2,1/2)`.

## Corrected total-unimodularity argument and scope

The active v6 matrix is directly a directed incidence matrix with positive and
negative unit rows for edge bounds. It satisfies the same induction argument
below, including self-edges whose incidence columns are zero. The following
node-variable formulation explains the manuscript and historical prototype.

The intended model has, for each node `v`, incoming and outgoing flow equations
of the form:

```text
x_v - sum(d_e : e enters v) = 0
x_v - sum(d_e : e leaves v) = 0
```

Assume each edge has a unique source and target, appears once in the appropriate
incoming and outgoing lists, and uses a single edge variable. Boundary nodes
may have only one of these rows. Multiply every outgoing row by -1. A node
column then has at most one `+1` and one `-1`; an edge column likewise has at
most one `+1` and one `-1`. Such a matrix is a directed node-edge incidence
matrix, possibly with a ground row removed, and is totally unimodular (TU).

One can prove the needed incidence-matrix fact directly by induction on the
size of a square submatrix. If a column has no nonzero entry, its determinant
is zero. If it has one, cofactor expansion reduces to a smaller submatrix with
a multiplier of `+1` or `-1`. Otherwise every column has two opposite entries,
so the sum of the rows is zero and the determinant is zero. Every square minor
is therefore in `{0,1,-1}`. Row sign changes preserve that property.

Independent capacities `d_e <= B_e` and fixed-entry constraints add unit rows.
Appending a unit row preserves TU: any minor using that row either has
determinant zero or expands to a smaller minor. Replacing an equality by its
two opposite inequalities also preserves TU; a minor containing both opposite
rows has determinant zero. Thus the complete described matrix is TU.

With **integer right-hand sides**, its vertices are integral. For a vertex,
choose a nonsingular square set of active constraints: its determinant is
`+1` or `-1`, so its inverse and the resulting solution have integer entries.
Finite upper bounds on every edge, with every node count determined by edge
counts, rule out lineality: a line feasible in both directions would have to
leave every bounded edge unchanged, and hence every node count unchanged.
Thus this flow polyhedron is pointed. Whenever it is feasible and has a finite
optimum, an optimal vertex exists, so the LP and integer optimization problems
have the same optimal value. This does not require the entire free-column
feasible region to be bounded below.

This does not make every feasible or optimal point integral. For example,
`p + q = 1`, `p,q <= 1` has integral vertices but contains `(1/2,1/2)`; that
point is optimal if both branch costs are 1. The thesis p. 148 and article
p. 522 should qualify their statements about always assigning integers in
terms of exact basic solutions. Article Proposition 1, p. 523, needs both the
integer-right-hand-side assumption and the restriction to vertices. The
cofactor-cancellation step in its proof sketch on p. 524 is insufficient:
opposite cofactor signs do not imply equal magnitudes. The incidence argument
above supplies a replacement proof for the stated model.

This scope excludes new coupled constraints that express one loop bound in
terms of another; arbitrary extra rows need a new integrality argument. The
article already states this limitation in Section 2.3, journal p. 509/PDF5.
The exact checker itself remains sound for supported matrices that are not TU;
what would no longer follow automatically is equality of LP and integer optima.
These are separate obligations from whether the extracted capacities soundly
bound executions.

## Exact arithmetic and the solver boundary

`checkCertificate` rejects nonfinite `Double` values before converting each
finite value with `toRational`. All subsequent activities, comparisons, and
objective calculations use arbitrary-precision rational/integer arithmetic.
The interpretation is the exact rational value of the supplied binary
floating-point number, not an intended decimal value. Consumer acceptance
never rounds and never invokes GLPK.

Total unimodularity does not establish numerical exactness of floating-point
simplex. The supplier requires successful solver termination and an optimal
solution status, then passes the result through `certifySolverResult`. That
function first tries exact validation. If necessary, it proposes rounded
integer values and validates that candidate with the same exact checker.
Rounding is only a way to propose a witness; it is not evidence of correctness.
A result is published only after exact validation.

This is a soundness argument, not a completeness guarantee. The `Double`
transport cannot represent every rational witness or every integer, and a
correct solver result can be rejected when neither the original values nor
the proposed reconstruction pass. Integer optima alone do not make the
floating-point representation exact.

## Code correspondence and remaining obligations

| Obligation | Current correspondence and evidence |
| --- | --- |
| Model domain and integer coefficients | `Analyzer.ILP.checkerProblem` accepts maximization with free continuous columns and equality/upper-bound rows. It converts the already constructed integer LP directly, without a solver. Unsupported domains are rejected. |
| Variable and row numbering | The adapter uses ascending variable-map order and constraint-list order, matching `GLPK.Internal.writeProblem`. The native ten-column regression exercises lexical names such as `x1`, `x10`, `x2`. |
| Complete inputs and exact acceptance | `Analyzer.LPChecker.checkCertificate` performs the dimension/key/finite-value checks followed by the five mathematical obligations above. Tests cover missing/extra keys, nonfinite values, false optima, wrong domains, changed coefficients and capacities, and valid witnesses. |
| Native solver status | `GLPK.Solver.doGLP` exposes simplex values only for successful termination and `SolutionOptimal`. A native regression distinguishes ordinary termination from an infeasible solution status. |
| Consumer execution | `Analyzer.ILP.verify` evaluates the pure acceptance result inside its IO action. `Analyzer.LPModel.verifyModel` delegates to the same exact checker through the shared adapter. Neither verification path optimizes the LP. |
| Trustworthy model input | The current CLI regenerates semantic evidence through reference replay before constructing the LP. This trusts the analyzer and its model construction; it is not a small independently proved semantic checker. |

The audit found the stated free-column dual equality, mixed-row signs, key
checks, and exact arithmetic consistently implemented. It did not establish a
mechanized correspondence theorem for these functions. Tests exercise selected
cases; they do not quantify over all accepted inputs.

In particular, the generic adapter does not check that a generated matrix has
the network structure used in the TU proof. Nor does exact LP checking prove
that flow equations, execution costs, or iteration bounds were extracted
soundly. Values converted from `Int` are exact at the adapter boundary, but
that does not prove the absence of overflow in earlier model construction.
Instruction semantics, abstract-state coverage, reduction correctness, and
hardware-model fidelity remain separate proof obligations. See
[`REPRODUCIBILITY.md`](REPRODUCIBILITY.md) for the recovery boundary and tests.

## Manuscript references

- *Thesis*, Section 7.2.3, pp. 148–150, equations (7.3)–(7.6): flow/capacity
  formulation and relaxation; Section 7.2.4, pp. 151–152: verification conditions
  and printed checker. Printed and PDF page numbers agree in the supplied copy
  `24557.pdf`.
- V. Rodrigues et al., *Certifying execution time in multicores*, Science of
  Computer Programming 111 (2015), 505–534: Section 2.3, p. 509/PDF5, scope;
  Section 5.2.1, p. 522/PDF18, equations (15)–(18); Section 5.2.2, pp. 522–523,
  checker; Section 5.2.3, pp. 523–524/PDF19–20, Proposition 1 and proof sketch.

The cited verification and proof passages were checked against rendered pages,
not only extracted text. Corrections to their wording or checking conditions
do not by themselves establish that any published benchmark value is wrong.
