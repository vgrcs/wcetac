# Collecting invariants and local traversal-count certificates

This iteration separates invariant discovery, local closure checking and
traversal-count certification. In
[`OnePass`](../src/Analyzer/OnePass.hs), `produceInvariantEvidence` discovers
collecting invariant evidence, and `checkInvariantEvidence` checks its local
obligations independently of count inference or optimization.
`produceLocalCertificate` adds the separate affine counter certificate and
flow layout; `checkLocalCertificate` composes local closure with count checking.
Invariant stabilization never supplies a traversal count.

Introduced in v14, this route remains opt-in in v21 through `--one-pass`. It uses
the original structured CFG and a distinct local certificate payload. The
existing frontier/reference-replay route remains available; its historical
validation records are not evidence that the new local checker has been run.

The mathematical foundation remains the thesis's calculated abstract
transformers and fixed-point theory. The construction below explains the
implemented representation and composition. It is conditional on the existing
initialization, source/CFG and machine-transformer correspondence obligations;
the v20 pipeline contract restores the thesis's coordinated must-cache fetch
rule. The [scheduler argument](FETCH_TIMING_ARGUMENT.md) and
[LR envelope induction](LR_COMPOSITION_ARGUMENT.md) supply the whole-execution
link for the supported blocking pipeline under the supplied LR contract;
the optional TDM mode retains a separate composition obligation.
This is not a claim that every end-to-end premise is discharged or a
machine-checked verification of the implementation.

## Domain and fixed-point meaning

A control location identifies an instruction transfer, a two-way guard split,
or completion in the compiled structured graph. An annotation contains that
location, the current source label, calling contexts and a complete abstract
machine alternative. Distinct live pipeline configurations remain distinct.
Elapsed cost is not an ordering used to choose one configuration.

Let `S` be the normalized abstract machine alternatives, including their
continuations. The semantic collecting domain is the powerset lattice
`P(S)`, ordered by inclusion, with empty set as bottom and union as join.
Annotations have finite representations, but the set of all finite subsets is
not being claimed to be a complete lattice. Fixed-point theory applies to the
underlying powerset; successful finite closure supplies a representable
post-fixed point. A finite representation or a work budget does not by itself
guarantee convergence.

The producer starts with the independently loaded initial alternative. Its
worklist applies every required local transition to each newly added
alternative, joins new alternatives by set union, and stops when no alternative
is new. A complete canonical representation supplies identity; the prototype's
coarse `CPU` equality and maximum-cost selection do not. With complete local
transitions, this is Kleene discovery for the collecting transformer on the
normalized states. Budget exhaustion produces Unknown, not a partial invariant
advertised as closed.

The consumer may accept a numerically wider alternative than the exact
successor name computed by the transformer. Such a certificate need not be a
literal post-fixed point in `P(S)` ordered by inclusion of abstract state names.
Its resource/continuation meaning instead uses concretization:

```text
Gamma_res(I) = union { gamma_res(a) | a is an alternative in I }.
```

Calling locations, contexts and resource ownership are included in
`gamma_res(a)`. `stateIncludedFor model next upper` implies
`gamma_res(next) subset gamma_res(upper)`. To state the global fixed-point
claim precisely, project these coherent realizations to `Q_arch`, the source
location, calling context, architectural words and concrete guard state at an
instruction boundary. Write `gamma_arch` for that projection and `Post_arch`
for the powerset lifting of the program's admitted instruction/guard/control
semantics. Local resource containment and every checked successor inclusion
then give `Initial_arch subset Gamma_arch(I)` and
`Post_arch(Gamma_arch(I)) subset Gamma_arch(I)`, where `Gamma_arch` takes the
union of the projected meanings. Fixed-point induction establishes
architectural coverage. The simultaneous ownership/continuation induction
retains each covering calculated pipeline; the projection does not discard
anything from the analyzer's state. Leastness of `I` is unnecessary. Exact
producer union and semantic coverage checking are distinct, compatible
operations; accepting a wider annotation does not assert equality of the
producer's abstract state names.

The [typed pipeline interface](CALCULATIONAL_PIPELINE_AUDIT.md)
distinguishes this local resource meaning from actual timed-machine rounds.
Ownership, retained scheduling structure and inclusion preserve a coherent
calculated continuation for every covered execution. The scheduler and LR
recurrences then prove its cumulative completion-time bound. The local
containment equation does not require physical and calculated stages or clocks
to agree after each internal update, and scalar time bounds alone are not
sufficient continuation states.

`stateIncludedFor` supplies a sufficient product-inclusion check: supported value
intervals may widen,
while cache state, scheduling, occurrence identities, provenance, comparison
possibility masks and projection shapes remain constrained by its checked
representation. Calling contexts and control locations must agree. The checker
does not infer whole-state inclusion from a scalar cost comparison.

Model v15 first validates the admitted carrier for every annotation, including
unreferenced terminal alternatives. The [invariant-domain contract](INVARIANT_DOMAIN_CONTRACT.md)
gives the positional value meanings and the sufficient inclusion argument.
Register, memory, cache and operand checks traverse all saved resource copies;
exact encoding alone is not a domain-membership check. This adds local work
proportional to the explicit resource representations under the documented
domain-operation model, with no fixed-point search or count-dependent unfolding.

[`InvariantDomain`](../src/Analyzer/InvariantDomain.hs) makes finite collecting
union and sufficient alternative inclusion explicit. Unreachable has no
alternatives. A reachable initialized register or memory container containing
uninitialized slots is not that union identity. The legacy componentwise
`Control.join` is not used as the collecting union operation.

## Normalized machine alternatives

[`InvariantState`](../src/Analyzer/InvariantState.hs) removes two unbounded
bookkeeping names while retaining the state needed for future execution.

For a pipeline clock `t`, normalization translates every absolute clock by

```text
delta = -period * floor(t / period),
period = 1 for LR, 2 for the optional TDM comparator.
```

The translated fields are the pipeline clock, previous busy/request completion
clock, and every stored task arrival and finish. Durations and stage costs are
unchanged. The common translation preserves time differences, ordering,
addition of durations and maxima. LR's absolute finish recurrence commutes
with every common integer translation, including its outward rounding. Only
the optional comparator preserves a two-slot TDM phase. `OnePass` snapshots
the independently supplied `TimingModel` and passes it to
`normalizeStateFor`, `materializeStateFor` and `stateIncludedFor` throughout
discovery and checking; pure inclusion does not read mutable configuration.

Normalized old arrival/finish clocks may be negative relative to the current
epoch. Before executing a local transformer, `materializeStateFor` translates
all clocks by a common nonnegative multiple of the selected period large enough to give a
nonnegative representative. Negative relative ages never enter the existing
machine transformer as negative absolute clocks. Conversions must be integral
and exact in the implementation's `Int`/`Double` representation; unsupported
values produce Unknown.

These transformations require the admitted timing rules to depend on relative
clock relationships and, only for TDM, the preserved phase, rather than an
unrecorded absolute epoch. The blocking LR transition uses comparisons,
additions, maxima and exact outward rounding. Extending arbitration or
adding an absolute-time predicate would require revisiting this argument.
The loader's `Cost.start` uses the absolute origin zero before normalization;
it is not called by the admitted sequential resume path. Moving initialization
into a resumed transfer would require extending the quotient argument.
The retirement charge is the maximum of the clock advance and the retained
task-cost observation; a transfer sums those charges. Clock differences and
duration observations are both unchanged by the common translation, so the
conservative charge is unchanged too.

Live instruction occurrences are renamed by the rank of their issue serials.
Addresses remain unchanged; equality, issue order and target references are
preserved. The next issue receives the first unused rank. The supported
scheduler uses occurrence identity and relative order, not the numerical
distance between serials. Every retained task and target participates in the
renaming. Malformed identities, such as one serial denoting different
instruction addresses, are inadmissible.
The target table is restricted to at most three distinct occurrences, matching
the three live pipeline slots. Together with those slots, this bounds the
number of names inspected by renaming independently of execution length.
It does not make the rest of state normalization constant-size: values,
contexts and resource representations still contribute their actual sizes.

`busyPeriods` is presentation/statistical state, not a timing input, and is
projected away. Legacy fixed-point flags and accumulated redirect history are
also excluded from the live semantic input used by this path. Calling contexts,
architectural resources, pending tasks, pipeline slots, instruction buffers and
resource state remain represented. This is a quotient of the existing state
representation, not a new hardware PC convention or an abstraction that keeps
only the greatest elapsed cost.

The distinction between these erased fields and semantic flags matters.
`transfFrontierAlternativesBounded` explicitly supplies `stable = False` before resource
import sets the live pipeline's stability input; it never uses invariant
stabilization to suppress an instruction. Calls and returns use the retained
`contexts`, not accumulated `redirect` history. Architectural comparison and
infeasibility flags, hazard bits, pending task stages/stubs, cache fields and
task cost properties are retained. `busyPeriods` can affect its own diagnostic
overflow in the reference implementation, but does not feed clock or cost
calculation; removing that statistic does not supply a timing or count bound.

The clock-operation correspondence here concerns the admitted production
rules. `reset`, `update` and `flushed` copy translated clocks; `sharedAccess`
uses preserved ordering/phase and adds a duration; `timeToContext` uses maxima
and a unit increment. The literal initial finish clock in `start` belongs to
loading, before quotienting, and is not reintroduced during local execution.
Occurrence consumers compare names, order them or allocate a fresh next name.
These observations support the local quotient argument; they do not establish
all instruction or hardware correspondence premises.

Normalization does not guarantee a finite reachable set. Relative ages,
architectural values or distinct configurations may still prevent convergence.
Such cases retain Unknown as an outcome.

## Independent local closure obligations

The checker reconstructs the supported structured control graph from the
supplied source. It does not trust a certificate to choose the source program,
its entry, its local transformer or the number of successors.

For each supplied annotation it checks the following obligations:

1. The annotation has a valid compiled location and canonical normalized
   state. The independently loaded initial state is covered by the designated
   entry annotation.
2. Every successor required at that location is computed once. A guard split
   has both the ordinary and complementary obligations. A machine relation
   uses the existing instruction/pipeline transformer with the supplied state.
3. Every feasible successor has a supplied target at the correct location and
   label, with matching calling continuation and a state containing the
   computed successor. A missing successor is accepted only when the checker
   itself computes that obligation as infeasible.
4. Every machine successor has the matching actual source/destination counter
   identity and a nonnegative charge at least as large as the locally computed
   elapsed charge. A control-only successor has no traversal increment and
   charge zero.
5. A completion location has the actual terminal label and an empty calling
   context. An unfinished continuation cannot be declared complete by omitting
   its outgoing obligations.

Coverage references are supplied evidence, not trusted shortcuts. The local
inclusion check establishes their validity. All supplied annotations are
checked, including additional ones not needed by the entry's reachable paths.
The consumer performs neither a discovery worklist nor count-bound production.
Producer and consumer still share the machine transformers; sharing correct
local operators is compatible with local checking, but shared semantic defects
remain part of the outstanding correspondence audit.

The mechanized target is acceptance soundness for arbitrary certificates. It
does not assume that the producer's fixed-point search, LR analysis or optimizer
is correct. Soundness of the consumer's local operations and of the rules
connecting checked evidence to executions must be established once. Each run
then checks their certificate-specific premises. This follows the separation
between untrusted fixed-point solving and certified checking in
[Besson, Jensen and Pichardie (2006), sections 2–3.1](https://davidpichardie.github.io/papers/tcs06.pdf).
The producer is not added to the trusted code base when the consumer calls a
shared local operation; that operation is part of the consumer being verified.

`InvariantEvidence` contains the entry, contextual annotations, coverage arcs,
local charges and machine-edge identities. It contains no counter-bound table
or LP solution. `invariantEvidence` extracts this component from a full local
certificate without interpreting its count witness. `checkInvariantEvidence`
returns the locally validated `CountGraph` and local work statistics with zero
counter-inequality and LP work. Its result can therefore establish invariant
coverage even when no finite traversal bound is available. It does not claim
termination or a finite WCET. The full check subsequently validates a supplied
counter witness against that graph, then the separately supplied LP evidence.

## Coordinated local transfers, models v20–v21

The instruction-memory domain contains the thesis's must-residency and age
guarantees. All saved copies are admitted and normalized; sufficient state
inclusion preserves their representation. Fetch classifies against the current
local cache and applies the coordinated hit or conservative miss treatment.
Each complete incoming state has one result; different incoming control-flow
and pipeline alternatives remain separate in the collecting domain.

The [retirement/import argument](PIPELINE_TRANSFORMER_CONTRACT.md#retirement-and-import-resource-containment-model-v20)
establishes cache-resource containment over a common immutable instruction
image. The loader establishes that image in every copy, admitted transitions
preserve it, and exact instruction-memory comparisons in `stateIncludedFor`
propagate it through initial and successor coverage. Shape admission alone
does not assert image coherence for arbitrary disconnected annotations. Nor
does the checker require identical cache age records in the exported core
and its saved endpoint: retirement can deliberately weaken the former before
the next import. No additional convergence or reachability search is required
to use this inductive premise.

The consumer calls `transfFrontierAlternativesBounded` once per machine
annotation. Its supplied coverage row must match the program-derived result,
including infeasible obligations; every feasible result needs a valid
containing target and sufficient charge. It also checks all graph branches.
Neither an omitted path nor an unjustified charge can be hidden by another
covered path. `checkedTransfers` counts machine input annotations, while
`checkedObligations` counts all derived successors. Stage retries do not
increment mathematical traversal counters.

The local completion budget counts stage evaluations and exhaustion gives
Unknown for the obligation. Work inside a local transformer, normalization
and each inclusion check belongs to `S_local` in the complexity bound below.
This removes v19's systematic hit/miss splitting, but it does not guarantee a
constant number of incoming alternatives, compact evidence or convergence.

The cache resource interpretation does not identify an absent must guarantee
with a definite concrete miss. The [fetch-timing calculation](FETCH_TIMING_ARGUMENT.md)
establishes whole-execution domination for the phase-independent blocking
service: the three-slot scheduling recurrence fixes issued access prefixes,
must containment makes fetch choices conservative, and maxima/addition
preserve the timing bound. For the supplied LR contract, the
[joint envelope/clock induction](LR_COMPOSITION_ARGUMENT.md) supplies the
service premise without asserting a fixed bound on each actual response.
Exact scheduling coverage and normalization carry
this coherent history through supplied annotations. Checking local closure
uses these established transformer premises; it does not prove them afresh
on every certificate run. The optional phase-dependent TDM mode remains
outside that whole-pipeline timing calculation.

## Affine traversal counters

[`CountCertificate`](../src/Analyzer/CountCertificate.hs) uses dense node, edge
and counter identifiers. Each counter identifies an actual machine transfer
pair; multiple obligation-graph edges may increment the same counter. A
control-only edge increments none. The ghost counter `c_i` counts occurrences
of transfer `i`, starting at zero.

A witness supplies a nonnegative integer vector `B(v)` at every obligation
node and a global vector `U`. Its assertions are affine:

```text
c_i <= B_i(v).
```

For every entry `a`, every graph edge `u --j--> v`, and every dimension `i`,
the consumer checks exactly:

```text
0 <= B_i(a)
B_i(u) + increment(j, i) <= B_i(v)
0 <= B_i(v) <= U_i,

where increment(j, i) = 1 if j counts i, and 0 otherwise.
```

The last inequality is checked at every node, not just exits. Induction on a
represented execution prefix gives `c_i <= B_i(v) <= U_i`. Multiple entries,
exits, alternative paths and repeated occurrences of the same machine transfer
are therefore covered. Componentwise maxima need not be realized together by
one execution; the resulting loss of correlation can overestimate safely.

All counter arithmetic uses arbitrary-precision `Integer`. Conversion to the
existing LP interface is separately checked for representability; it may not
wrap a large capacity into a smaller one. The checker accepts nonleast bounds:
minimality and reproduction of the producer's exact answer are unnecessary.

The initial producer uses topological longest-path propagation on an acyclic
obligation graph. It returns Unknown on cycles, including zero-increment
cycles. Thus the currently supported affine shape is restricted: it is a
constant upper vector at each state partition, not an arbitrary affine
relation between traversal counts and machine-register values. Source loops
can be represented by successive state partitions and repeated counter labels.
This can amount to loop unfolding and can produce large certificates. A
compact ranking or general affine counter domain is not claimed.

The local counter checker itself can validate a zero-increment cycle, since
such a cycle does not increase any counter. Count bounds alone therefore do
not prove termination. In the integrated source checker, the compiled grammar
supplies a separate progress fact: its only nodes without a machine transfer
are guard forks and completion. A recursive body's back connection returns to
a fork whose continuing arm must pass through its guard transfer. A choice's
continuing guarded arm likewise starts with a transfer. More explicitly, every
`Fork -> Fork` edge strictly decreases the compiled location identifier:
ordinary choices are emitted after their arms, and a recursive fork's
non-transfer continuation already has a smaller identifier when that fork is
reserved. Its continuing arm is a newly emitted `Transfer`, not another fork.
The identifiers therefore rank every consecutive sequence of forks. Removing
outgoing machine-transfer edges leaves no directed cycle of forks. The checker binds
every coverage edge to these compiled locations, so a certificate cannot invent
an infinite sequence of control-only actions.

Consequently an infinite covered execution would contain infinitely many
counted transfers. There are finitely many counter dimensions, and every one
has a finite all-prefix bound; this is impossible. This termination conclusion
also requires that a single admitted machine transfer does not hide concrete
divergence. Unsupported recursive procedures and concurrent graph forms remain
outside this compiled grammar.

## Work performed by the checker

Let `V` be the number of supplied annotations, `E` the number of feasible
coverage arcs and `K` the number of traversal counters. The counter witness
contains `V*K + K` integers. The checker visits every graph edge and checks its
`K` scalar inequalities once. Including shape validation, the bound is
`O((V+E)*(K+1))` local operations; exact integer arithmetic additionally depends
on bit lengths. It is not generally `O(V*K)` on an arbitrary dense graph.

The compiled source graph has at most two successor obligations per annotation,
so `E <= 2*V`. In this setting the counter checks are linear in the explicit
table size plus graph size. `CountCheckStats` reports the scalar inequality
count. `LocalCheckStats` separately records annotation, successor and machine
transfer work; the consumer performs zero discovery iterations.

Each local machine instruction is evaluated with a budget of 256 pipeline
microsteps by `transfFrontierAlternativesBounded`. Exhausting this budget produces Unknown;
it cannot discharge the obligation as infeasible. This keeps one submitted
annotation from asking the checker to run an unbounded scheduler computation.
The budget is an implementation admission limit, not a semantic upper bound on
the instruction's elapsed time and not a loop bound.

Local machine evaluation, normalization, representation comparison and state
inclusion have their own costs. A transfer may contain more than one
instruction, and state representations may be large. "One pass" means one
check of each explicitly supplied local obligation, not constant runtime per
annotation or independence from certificate size. Transport decoding and source
parsing also remain work. This iteration does not reproduce the publication's
benchmark checking-time or compressed-certificate claims merely by using a
local checker.

In the requested combined notation, structural and exact-arithmetic checking
has the operation bound

```text
O(S_local + nnz(A) + m + n).
```

Here `S_local` is the explicit local-evidence/expanded-obligation size:
contextual machine annotations, local successor obligations (including their
instruction lists), coverage references and the full node/counter table.
`m` and `n` are the number of network-LP rows and columns, and `nnz(A)` counts
its nonzero matrix entries. For this network representation,
`m = V_flow + 2*E_flow`, `n = E_flow` and
`nnz(A) = 2*E_flow + 2*numberOfNonSelfEdges`. The direct checker does not need to
allocate that matrix. Bounded outdegree makes the expanded counter obligations
linear in the supplied node/counter table; the bound does not promise linear
work in an arbitrarily compressed representation of that table or shared
instruction sequences.

This operation count separates three further costs: frontend reconstruction
`F(source)`, certificate transport/decoding, and the bit/domain costs of the
primitive checks. The structured-CFG-to-control-array compiler constructs its
dense array directly from reserved identifiers in linear time in the structured
graph size, without sorting. `F(source)` still includes parsing, loading and
construction of that structured graph; those frontend operations are not
asserted to be linear in source length. The local route bounds construction by
10,000 `mop` entries using `defaultCFGBounded`; exhaustion yields
`CONTROL FLOW UNKNOWN` without a partial graph. This catches recursive call
expansion and unconditional cycles before invariant checking. It is a frontend
admission limit, independent of program traversal counters. Exact arithmetic,
normalization, memory/cache operations, representation comparisons and domain
inclusion are charged at their actual operand/state sizes. The bounded local
scheduler prevents unbounded microstep iteration; it does not make those
primitive domain operations unit-cost. No producer fixed-point, count-bound
inference or LP optimization is hidden in these consumer terms.

## Composition with timing and the LP certificate

After local checking, `localSummary` reconstructs capacities from `U` and the
cost of each machine transfer from the maximum checked charge over its arcs.
A separately supplied summary is not authoritative. For a represented complete
execution with transfer vector `d`, the count argument gives `d <= U`; local
charge composition and telescoping give `elapsed <= costs^T d`.

For the phase-independent service subset, the
[scheduler argument](FETCH_TIMING_ARGUMENT.md) additionally gives
`time(concrete execution) <= elapsed(coherent abstract execution)`. This is
a whole-execution comparison. Individual differences of concrete and abstract
retirement clocks need not be ordered. The local charges telescope within
one transported abstract history, and their checked edge bounds multiply
the corresponding traversal counts. This bridge adds no certificate fields,
convergence iterations or optimizer invocation to the consumer.

The existing dynamic-entry/return flow equations must admit that execution
vector. The local route checks the resulting network certificate directly with
[`FlowCertificate.checkFlowCertificate`](../src/Analyzer/FlowCertificate.hs),
without constructing a generic LP matrix or calling an optimizer in the
consumer.

`FlowLayout` supplies sorted vertex labels, dense source/target vertex indices
for each checked machine edge, and a permutation mapping edge dimensions to
primal columns. The consumer validates every endpoint against its actual edge
identity and validates the column bijection; supplied indexing never chooses
new constraints. `makeFlowLayout` is a producer helper and may sort or use maps.
Its lexical solver-column ordering is not repeated by the consumer. Any
consistently checked permutation describes the same network problem.

For each edge `e = (u,v)`, let `x_e` be the primal value, `U_e` its checked
capacity and `t_e` its checked maximum charge. Vertex multipliers `lambda_v`
are unrestricted; lower/upper-bound multipliers `mu_e^-` and `mu_e^+` must
both be nonnegative. The consumer checks:

```text
outflow(v) - inflow(v) = 1 at entry, -1 at terminal, and 0 elsewhere
0 <= x_e <= U_e
lambda_u - lambda_v - mu_e^- + mu_e^+ = t_e

sum_e t_e*x_e
  = lambda_entry - lambda_terminal + sum_e U_e*mu_e^+
  = claimed bound.
```

Self-loop vertex contributions cancel. These are exactly primal feasibility,
dual feasibility for free columns with explicit lower/upper rows, and equal
objectives. Weak duality bounds every feasible execution vector; a matching
primal additionally establishes optimality for this generated network LP.
Finite serialized `Double` witness entries are interpreted as their exact
rational values. The consumer applies neither rounding nor tolerance.

Direct array indexing, one edge scan and vertex accumulation establish these
conditions in `O(V_flow + E_flow)` arithmetic operations plus linear witness-key
traversal; rational bit costs are additional. The layout cannot omit an edge,
invent unused vertices or map two dimensions to the same solver column. These
checks avoid generic matrix construction and per-coefficient map searches;
they do not prove that source execution generated the right capacities or
charges. The semantic and affine checks supply those separate obligations.

The end-to-end argument has these premises:

```text
initial-state coverage and source/CFG correspondence
  + sound admitted machine transformers and normalization
  + checked local invariant closure and control progress
  + checked affine count preservation
  + checked local charges and flow/timing composition
  + exact LP upper-bound certificate
      => every permitted execution is covered by the accepted time bound.
```

This restores a separation between finding invariants and checking their
inductiveness. It also gives the count component an explicit meaning that does
not rely on the number of fixed-point iterations. The linked initialization,
instruction, source/CFG, coordinated cache/pipeline and LR arguments establish
the semantic chain for their declared admitted subset, conditional on the
supplied service guarantee. Model v21 binds its exact parameters and unit
request interpretation in `certificateService`; a changed contract requires
matching independently supplied consumer inputs. General overlapping requests,
optional TDM timing composition and broader instruction/entry conventions are
outside that result. The current scope is recorded in
[ANALYZER_SOUNDNESS.md](ANALYZER_SOUNDNESS.md). Tests check implementation
correspondence and preserve counterexamples; they do not replace the
mathematical arguments or constitute machine-checked source verification.
