# LR abstraction reassessment

Review initiated: 2026-10-29. Milestone target agreed: 2026-10-30.
Baseline reviewed: `049434c`, model v20.
The review below records the agreed target. Model v21 implements the blocking
LR milestone; see the implementation status and linked argument below.

The intended architecture is one local analysis per core, parameterized by an
LR service contract. It does not require enumerating other cores' instruction
interleavings or implementing their arbiter. A specialized TDM controller is
an experimental comparator. The earlier review gave its separate phase and
composition obligations too much weight in the main LR objective.

## Primary-source basis

The supplied article, *Certifying execution time in multicores*,
[DOI 10.1016/j.scico.2015.06.006](https://doi.org/10.1016/j.scico.2015.06.006),
states the LR service premise and recurrence in §6.1, pp.527–528; instruments
the single-core pipeline and eliminates architectural interleavings in §6.2,
pp.528–529; and compares against specialized TDM in §6.3, pp.529–531.
The supplied thesis gives the recurrence in §8.1, pp.167–168, the abstraction
in §8.4, pp.175–176, and both implementations in §8.5, pp.176–177.

This use of a latency/rate contract follows
[Stiliadis and Varma, 1998](https://www.cse.iitb.ac.in/~cs680/resources/lr_server.pdf),
whose LR definition bounds service over a requestor's busy periods.
[Akesson, Hansson and Goossens, 2009](https://www.akesson.nl/files/pdf/frontend-akesson.pdf)
also distinguishes a general LR interface from a particular arbiter. Its
stronger composable front end can enforce response timing; its discussion
separately identifies the performance-monotonicity requirement when analyzing
with worst-case responses but allowing actual responses to finish earlier.
The present thesis-based route uses its stated timing-composition premise and
the local derivation in [FETCH_TIMING_ARGUMENT.md](FETCH_TIMING_ARGUMENT.md).
It does not assume an enforced-response front end.

The independently requested Consensus report is preserved verbatim in
[the research artifact](../audit/2026-10-29/lr-reassessment/consensus-review.md).
Its target-article access was abstract-only. The equation-level findings below
come from reading the supplied full article/thesis and the implementation;
the external report is not a substitute for that examination.

## What the local analysis needs

For core/requestor `c`, retain the contract parameters `Theta_c`, `rho_c`,
the meaning of request size, and the local request history needed by

\[
\widehat f_k
=\max(a_k+\Theta_c,\widehat f_{k-1})+s_k/\rho_c.
\]

The LR service theorem supplies `f_k <= fhat_k` for the permitted competing
traffic, under its service and request-order assumptions. Other-core control
flow is not an input to this recurrence. Policies with the same valid contract
can use the same local timing calculation. TDM, suitable round-robin schemes,
and other eligible policies are examples; arbitrary unconstrained arbitration
does not automatically supply a finite contract.

Thus the required timing analysis is the local value/cache/pipeline analysis
under the service contract. An isolated execution's final WCET number alone
does not describe the arrivals and request sizes needed for general LR timing.
Once each core has been analyzed under its contract, its bound does not require
joint instruction-interleaving analysis. This is the paper's scalability gain.

Local control alternatives and pipeline configurations still matter. The LR
contract does not replace must-cache reasoning or the collecting pipeline
domain. The article's private-data/value-independence and shared-resource
assumptions remain explicit: §6.3 assumes private data memory. Synchronization
and shared-data-dependent control flow would need their own semantics; they
are not supplied by a bus service guarantee.

## Formalization findings that remain

These findings concern article equations (23)–(27) and thesis §8.4, not the
validity of the independently stated LR service bound.

The intended representation input is an upper bound already supplied by the
LR calculation. The earlier review conflated two stages:

\[
(a,v,s,\Theta,\rho)\xrightarrow{\mathrm{LR}}b
\xrightarrow{\beta}\beta(b).
\]

The first calculation needs request context. The second does not require that
context again merely to represent `b`. This withdraws the earlier objection
that the representation function itself must take a complete request history.
The printed notation combines the two stages; it needs explicit types and
context conventions, not necessarily new semantic state or implementation
fields.

The [mechanized embedding](../formal/LR_EMBEDDING.md) now exposes that
separation directly: `lr_bound_beta` represents a supplied rational bound,
while `lr_context_beta` composes the LR calculation with it. Both adjunctions
and their factorization are proved. The separate state-level theorem derives
transformer containment from service premises and composes it by fixed-point
induction; it has no certificate-checker premise.

Thesis §3.4, p.36, equations (3.23)–(3.24), already gives the standard
representation construction, citing Nielson, Nielson and Hankin,
*Principles of Program Analysis* (1999), §4.3. Let `B` contain supplied LR
bounds and `A` be the chosen complete lattice. Then

\[
\beta:B\to A,\qquad
\alpha(X)=\bigsqcup_{b\in X}\beta(b),\qquad
\gamma(a)=\{b\in B\mid\beta(b)\sqsubseteq a\}.
\]

The adjunction follows exactly:

\[
\alpha(X)\sqsubseteq a
\iff (\forall b\in X:\beta(b)\sqsubseteq a)
\iff X\subseteq\gamma(a).
\]

This proves closure and bestness, including `alpha({b}) = beta(b)` and exact
join preservation. In the powerset instance `beta(b)={b}`, join is union;
in the numerical upper-bound instance, join is supremum. These are different
representations. The fact that `{4}` is not a subset of `{7}` does not refute
the former construction: its elements are supplied bounds, not all the actual
completion times described by a bound. Numerical interpretation uses the
already established LR inequality `actualFinish <= b`.

## Agreed milestone: soundness

On 2026-10-30 the user fixed the target to **soundness**. Completeness and
exact equality between architectural-flow and local-flow abstract timing
results are optional stronger results, not milestone acceptance conditions.
This target supersedes the earlier recommendation to require those equalities.
The blocking LR milestone is implemented in v21. Its
[composition argument](LR_COMPOSITION_ARGUMENT.md) gives the missing joint
completion-envelope and accumulated-clock induction. The implementation status
below distinguishes this achieved scope from asynchronous extensions.

Preserve calculational abstract interpretation, the declared concretizations,
the representation/Galois construction, domain joins and orders, fixed-point
induction, one-pass certificate checking and LP duality. For each admitted
transformer the required calculated containment is

\[
\alpha\circ F\circ\gamma\sqsubseteq F^\#.
\]

Every approximation must be justified under the declared order and
concretization. Exact best transformers remain useful where available;
soundness permits a justified larger transformer, as thesis §3.7 explains.
Do not substitute benchmarking for the semantic argument.

The milestone has the following obligations:

1. Specify the LR service contract and distinguish its calculation of a bound
   from representation of that supplied bound. Keep the supported blocking
   subset first, with explicit parameters and request interpretation.
2. Establish local causal composition of absolute LR completion bounds through
   the pipeline, covering all admitted local alternatives. Retain sufficient
   local configurations with their bounds, or use a proved sound join.
   Selecting one configuration by its current cost is not a justified join.
3. Connect initialization, transformer containment and local invariant closure
   to execution coverage, then compose checked counts, timing charges and
   dual evidence to obtain the certified WCET upper bound. Preserve the
   one-pass consumer architecture.
4. Remove unnecessary TDM slot/phase dependencies from the LR route and bind
   the LR contract to certificate identity. No scheduler implementation,
   cross-core instruction-interleaving analysis or new hardware objective is
   required for the declared contract.
5. Record the semantic argument and implementation correspondence, with
   appropriate regression and certificate validation evidence. Tests support
   correspondence; they are not the soundness foundation.

The paper's p.529 equality is still a stronger manuscript claim requiring its
own justification or an explicit qualification to a conservative inequality.
It compares maximum LR-abstract timing properties, not concrete WCET. The
review has neither completed nor refuted that exact derivation; the milestone
does not depend on resolving completeness.

## Why the calculated transformer is best

For fixed domains and a Galois connection, define
`F_best#(a) = alpha(F(gamma(a)))`. This transformer is sound by the closure
inequality `x <= gamma(alpha(x))`. Any other sound transformer `G#` satisfies

\[
F(\gamma(a))\sqsubseteq\gamma(G^\#(a))
\iff
\alpha(F(\gamma(a)))\sqsubseteq G^\#(a).
\]

Thus `F_best#` is pointwise below every sound alternative: it is the most
precise sound transformer available for those domains and that concretization.
Equality `F# = alpha . F . gamma` means that this best transformer has been
calculated exactly. It does not recover distinctions already lost by the
domain or imply completeness of the whole fixed-point analysis.

## Separate numerical service-bound calculation

The following service-side calculation concerns actual times and upper bounds;
it is not a replacement for the supplied-bound representation just defined.
An explicit scalar presentation uses

\[
U=\{\bot\}\cup\mathbb R_{\ge0}\cup\{\infty\},\quad
\alpha(X)=\sup X,\quad \gamma(u)=\{t\in\mathbb R_{\ge0}\mid t\le u\},
\]

with `alpha(empty) = bottom` and `gamma(bottom) = empty`. Then
`alpha(X) <= u` iff `X subseteq gamma(u)`. The complete lattice is the semantic
carrier; rational bounds or integer bounds rounded outward are executable
representations. Lift the construction within retained local contexts rather
than discarding correlations between unrelated pipeline alternatives.

Let `v` be the previous LR finish envelope, retained as history in the
instrumented semantics, and define

\[
\Phi(a,v,s)=\max(a+\Theta,v)+s/\rho,
\qquad \Theta\ge0,\quad \rho>0,\quad s\ge0.
\]

`Phi` is monotone in each argument. For supplied upper bounds `A,V,S`,

\[
f_k\le\Phi(a_k,v_{k-1},s_k)
\le\Phi(A_k,V_{k-1},S_k).
\]

This calculates service-side transformer containment, expressible as
`alpha . F . gamma <= F_LR#` on the instrumented request state. To lift it to
the whole program, local causal induction must connect prior completion bounds
to later arrival bounds and propagate absolute finish envelopes through the
pipeline. The existing fixed-service derivation supplies the scheduler baseline. The
[LR composition argument](LR_COMPOSITION_ARGUMENT.md) now supplies that
extension for the declared blocking model. Fixed-point induction, immutable
local closure checks, checked counts/charges and the LP dual witness then
provide the remaining certificate argument. Neither producer nor consumer needs a TDM
controller for this construction.

This is a scoped semantic calculation. It does not assert that the present
code implements arbitrary asynchronous requests or every parameter choice.

## Equality and response-time cautions

Here is a witness against inferring general equality between two different
arrival-history constructions. Suppose actual unit service always takes one
cycle and also satisfies the loose contract `Theta=1, rho=1/2`. Issue a first
request at time zero and a second one local cycle after its completion.
The concrete arrivals are `0,2`. Applying the recurrence to that arrival
history gives envelopes `3,5`. Executing the local calculation with the first
upper completion instead gives second arrival bound `4` and finish bound `7`.
Both are safe, but they are unequal. The example compares different supplied
arrival/bound constructions. It is not a counterexample to the representation
adjunction or to the intended same-input abstract-flow equality. Its role is
to prevent silently choosing different LR-bound semantics on the two sides
of the proposed equality.

Absolute finish and elapsed response must also be distinguished:

\[
R(a,v,s)=\Phi(a,v,s)-a=\max(\Theta,v-a)+s/\rho.
\]

Although `Phi` is monotone, `R` is nonincreasing in `a`. Substituting an upper
arrival and subtracting it does not derive an independently safe response-time
bound. The busy-case increment `s/rho` is not the complete queued response
unless the waiting up to the preceding finish is accounted for elsewhere.
General overlapping requests require that accounting. The existing
whole-trace argument already avoids requiring monotone per-edge increments.

## Current blocking implementation

[PipelineModel.hs](../src/Analyzer/PipelineModel.hs) admits unit requests and
requires `previousFinish <= arrival` in the calculated state. Consequently,

\[
\Phi(A,V,1)=A+\Theta+1/\rho
\quad\text{when }V\le A.
\]

With the configured `Theta=1, rho=1/2`, the service-event upper bound is three
cycles. This is an LR specialization. It is neither an opcode cost nor an
assertion that every physical request takes exactly three cycles.
The [fetch-timing derivation](FETCH_TIMING_ARGUMENT.md) explicitly allows
the corresponding reference service to finish earlier than its per-event
bound. A general LR contract supplies absolute finish envelopes; it does not
automatically supply this stronger per-event response bound.

The crucial premise concerns the **calculated envelope and arrival**. Concrete
blocking `f_(k-1) <= a_k` alone does not imply
`fhat_(k-1) <= a_k`. The current calculated clock progression and explicit gate
establish the premise needed by this calculated specialization. The [joint envelope/clock induction](LR_COMPOSITION_ARGUMENT.md) connects it
to every permitted LR response history in the supported blocking model,
including histories whose actual arrivals precede their previous envelopes. This is a local
timing-composition obligation, not a need to model the arbiter. A general
extension must not drop history on the strength of concrete blocking alone.

The required service step is straightforward once its premises are supplied:
if actual arrival `a_k <= A_j` and the actual stream's preceding LR envelope
`v_(k-1) <= V_(j-1)`, monotonicity gives
`f_k <= Phi(a_k,v_(k-1),1) <= Phi(A_j,V_(j-1),1) = A_j+3`.
The joint induction must establish those premises through local pipeline event
order, also accounting for conservative extra misses in the abstract stream.
That was the precise remaining composition obligation at v20. Model v21
discharges it through a proof-only clock on the reference stream, followed by
the independently derived scheduler/cache-prefix comparison. It does not
assume a one-to-one correspondence between actual and extra abstract misses.

The historical busy branch stored `14` where the displayed recurrence gives
`12` for arrival `0`, prior envelope `10`, and the current parameters. That was
a formula-correspondence defect outside the blocking experimental subset. A
larger stored finish by itself did not establish an unsafe certified WCET.
The present code returns Unknown for unsupported overlapping requests.

## Dependencies identified in the v20 baseline

The review identified unnecessary TDM dependencies in the LR route:

- `checkedTimingCpu` validates against the TDM frame/slot count even in LR mode.
- `InvariantState` retains parity by translating clocks only by even amounts.
  LR max/add is equivariant under any common integer shift:
  `Phi(a+delta,v+delta,s) = Phi(a,v,s)+delta`. Keeping parity is safe but can
  retain redundant local states.
- `Theta`, `rho` and unit request size are hardcoded next to TDM globals, and
  the certificate model identifier combines both configurations.

## Implemented blocking milestone, model v21

`Analyzer.LRService` makes latency and rate validated exact rationals, with
unit instruction-fetch requests and outward integer rounding. `lrCompletion`
calculates the absolute recurrence; `lrBlockingCompletion` applies the checked
calculated-envelope gate. `PipelineModel.sharedAccess` uses that bound and
checks executable clock representability. Unsupported overlapping calculated
requests still produce Unknown.

`Analyzer.TimingModel` distinguishes the LR contract from the optional TDM
comparator. LR requestor identities are positive integers independent of TDM
slots. `InvariantState` receives an explicit model: all common integer shifts
are quotiented in LR, while the comparator retains its two-cycle phase.
`OnePass` snapshots that configuration for its pure inclusion operations.

Both certificate kinds carry the exact canonical contract and request units.
The consumer compares it with independently supplied CLI parameters before
checking evidence; it does not obtain its service assumption from the packet.
Contracts with the same rounded increment remain distinct. The model identifier
advances to v21, requiring regeneration of v20 and earlier certificates.

The [composition derivation](LR_COMPOSITION_ARGUMENT.md) maintains both the
actual clock and preceding LR envelope below a proof-only clock. It then uses
the established access-prefix and logical-round recurrence to account for extra
abstract misses, retained service history across controls, and collecting
alternatives. This supplies the required sound inequality for complete elapsed
time without claiming an independent fixed bound on every actual response.
The existing initialization, local closure, count and dual arguments compose
with it; the consumer still performs one pass over supplied local obligations.

Regressions exercise nonintegral parameters, envelope lag, actual responses
larger than the calculated increment, conservative misses, control boundaries,
clock translation, contract mismatch and old-version incompatibility. The
quantified argument is the induction; these checks preserve its implementation
correspondence. Validation results are recorded separately in the iteration
manifest.

General overlapping requests can be a later extension with explicit finish
envelope and waiting semantics. The current local fixed-point, one-pass
checking, collecting alternatives, count and dual architecture remains the
foundation. No scheduler implementation or new hardware-correspondence
objective is introduced by this reassessment.
