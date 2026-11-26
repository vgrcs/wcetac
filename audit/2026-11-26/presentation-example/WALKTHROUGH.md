# CFG, annotations, timing graph and checking: a measured example

26 November 2026. This document explains actual data produced from the current
register/control assembly profile. It is not a fictional certificate and is
not a proof of hardware correspondence. The complete packet, decoded data,
recomputed labels, source and replay logs accompany it.

## 1. Three structures, not one

The architectural CFG has program addresses as vertices. Value annotations
cover architectural register/flag states there. Separately, the timing producer
maintains annotation entries pairing architectural abstractions with normalized
cache/pipeline configurations. Several entries can have the same architectural
PC. Their union gives coverage at that PC. Each timing entry also has its own
successor-closure obligation; the consumer does not merely check one aggregate
row per program point.

The timing graph uses supplied projections of annotation IDs as its vertices.
The current producer gives each nonterminal entry its own vertex and maps every
terminal entry to a common sink. Timing edges are completed pipeline rounds,
not whole instructions. Architectural PC can stay unchanged across an edge.
When a retirement occurs, the architectural projection takes a CFG edge.
Projection is therefore a stuttering execution projection, not an edge-for-edge
CFG graph homomorphism.

The graph is built over the pipeline annotation table produced by stabilization.
It is not obtained by forgetting everything except cache delays, and the
pipeline table is not simply the separate value-analysis table expanded once.

## 2. Independent inputs

Source `example/countdown.s`:

```asm
loop:
sub r0, r0, #1
cmp r0, #0
bgt loop
```

Verified loading places the instructions at 0, 4 and 8; declared exit is 12.
Initial r0 is exactly 3; the supplied region sets the other register intervals
to zero and supplies initial flags. The concrete initial pipeline is drained
and its instruction cache is cold. Cache capacity is 3. The independently
supplied LR model has Theta=1/2 and rho=1; the supported machine bridge fixes
request size s=1. Units are the model's service units and time units, not an
unproved physical bus interpretation. Data accesses are not part of this example.

![Architectural CFG](figures/cfg.svg)

Reproduction: producer with `--assembly --lr countdown.s lr.model 0 lr.cert
cfg_glpk.py`. Here `0` selects the architectural instruction site whose visits
are counted; it is not an initial register argument or a fixpoint iteration bound.

## 3. Producer phase, in order

### 3.1 Architectural value invariant

The value worklist stabilizes using abstract successors and coverage. The
resulting five rows have these projections (full flags/registers are in JSON):

| PC | r0 interval | Role |
|---|---|---|
| 0 | [1,3] | Loop head |
| 4 | [0,2] | After subtraction |
| 8 | [1,2] | Positive comparison outcome |
| 8 | [0,0] | Zero comparison outcome |
| 12 | [0,0] | Exit |

Even this table has two rows at PC 8. It is a family of covering alternatives,
not necessarily a single interval row per address. Unknown flags and interval
values are interpreted through their declared concretization.

### 3.2 Separate count and progress evidence

The inferred potential is Phi=r0; all location offsets are zero. The counted
site is PC 0, and the upper bound is 3. Every SUB reduces Phi by one and counts
one visit. Other instructions preserve it. Nonnegativity follows from the
value rows. For uncounted transitions, the produced ranks are 2 at PC 4 and 1
at PC 8; PC 0 and exit have rank 0. Rank cap is 2. Returning from PC 8 to PC 0
reduces the rank; the counted SUB is allowed to reset it.

The current generic round-capacity formula gives

    K = 5 * ((rank_cap + 1) * upper + rank_cap) + 4
      = 5 * ((2 + 1) * 3 + 2) + 4 = 59.

This is a conservative bound on timing rounds, assigned to every graph edge
by this producer. It is not the loop iteration count and is not instruction
latency. Neither upper=3 nor K=59 controls pipeline worklist iteration.

### 3.3 Pipeline/cache worklist

Insert the initial paired annotation. Repeatedly take a pending entry, compute
its normalized abstract round successors, and look for an existing entry that
includes each successor. Reuse its ID if found; otherwise insert and enqueue
a new entry. Record the covering IDs. Stop when the queue is empty.

For this run there are 125 entries: 49 at PC 0, 36 at PC 4, 36 at PC 8 and
4 at PC 12. This is a fixpoint/post-fixpoint construction, not count-bounded
unfolding. It can nevertheless distinguish iterations through retained values
and configurations; independence from count bounds does not imply small evidence.
The producer does not promise a least invariant or compact certificates.

An empty must-cache means no guaranteed residency, not definite absence. Thus
entry A0, which covers the cold initial machine, also admits warmer caches in
its concretization. Its abstract successor list has both hit and miss cases.
The hit is an overapproximation here, not a concrete cold-cache hit. The checker
must cover all represented states, not only the initial state's reachable ones.

### 3.4 Actual rows and timing edges

Each slot below is one task-storage slot, not a pipeline stage. DI/EX/MEM are
phases of its task; MissFI is the extra miss-fetch phase. Retired reusable slots
and initially Ready slots remain distinct.

| Entry | Architectural PC | r0 | Fetch PC | Slot 0 | Slot 1 | Slot 2 |
|---|---|---|---|---|---|---|
| A0 | 0 | 3 | 0 | Ready | Ready | Ready |
| A1 | 0 | 3 | 4 | 0:DI | Ready | Ready |
| A2 | 0 | 3 | 4 | 0:MissFI | Ready | Ready |
| A6 | 0 | 3 | 8 | 0:DI | 4:MissFI | Ready |
| A14 | 0 | 3 | 12 | 0:EX | 4:DI | 8:MissFI |
| A19 | 0 | 3 | 12 | 0:MEM | 4:DI | 8:DI |
| A23 | 4 | 2 | 12 | OldDone | 4:DI | 8:DI |

A0 has empty cache facts, A1/A2 have address 0 at age 0. The complete snapshots,
operands, buffered results and counters are in `decoded.json`; abbreviated rows
are explanatory projections, not sufficient certificates by themselves.

![Actual timing fragment](figures/timing-fragment.svg)

The concrete certificate contains e1: A0->A2 (miss, cost 2), e5: A2->A6
(miss, cost 2), e13: A6->A14 (miss, cost 2), e21: A14->A19 (no access,
cost 1), and e26: A19->A23 (no access, cost 1). These five rounds project
onto one architectural SUB retirement, PC 0->4. Meanwhile they have already
fetched CMP and BGT. There is no draining boundary between instructions.

The hit alternative e0: A0->A1 has cost 1. Every label in the figures was
recomputed with the extracted `cfg_local_timing_successors`, not inferred
solely from a stored numeric edge cost. These labels are not serialized as
trusted evidence.

### 3.5 Graph and optimization

There are 126 declared graph vertices and 128 edges. Nonterminal annotation IDs
map to equal-numbered vertices; the four terminal annotations map to vertex
125. Their original numeric vertex IDs are unused isolated graph vertices;
they are not extra reachable terminal states. The full diagram shows those
unused IDs as isolated rows for completeness.

Each edge stores endpoints, integer capacity and integer cost. Its label charge
is 1 for hit/no-access and max(1,Theta+s/rho)=3/2 for a miss. The producer rounds
this upward to integer cost 2. It calls GLPK on the incidence-and-independent-
bounds network LP and serializes primal and dual witnesses. GLPK is untrusted.
The exact producer-side validation passes before publication; the independent
consumer repeats validation on the supplied packet.

GLPK returns objective 34/1. The nonzero primal flow in this example is one
31-edge path: three cost-2 miss edges and 28 cost-1 edges. Its sum is 34.
`selected-lp-path.json` lists every edge and accumulated cost. This is an
abstract optimization witness, not a claim that an actual resource execution
attains exactly 34 or that the concrete WCET equals the graph optimum.

## 4. A compact certificate view

The following is a readable excerpt, not an alternative wire format:

```text
model (independently supplied): cache=3, Theta=1/2, rho=1, s=1
entry annotation: A0
annotations: A0, A1, A2, ... (full paired states)
A0 coverage refs: [A1, A2]
A0 edge refs:     [e0, e1]
projection: A0->0, A1->1, A2->2, ... terminals->125
edge e0: source=0, target=1, capacity=59, cost=1
edge e1: source=0, target=2, capacity=59, cost=2
value rows: five rows above, with full register/flag information
count potential: r0; selected site=0; upper=3
progress ranks: 0->0, 4->2, 8->1, 12->0; cap=2
LP witness: exact primal, potentials, lower/upper multipliers, claim=34/1
```

Full source/model binding, all annotation rows, references and rational witnesses
are in `lr.cert`. The certificate does not supply authoritative successor states,
timing labels, or a busy-period history. Its proposed rows/references are checked.

## 5. Consumer phase, without producer search

1. Decode source, independent model and packet; validate shape, supported input
   and binding. The packet cannot substitute another program or model.
2. Check initial inclusion and annotation admission. Compute successors from
   every immutable supplied annotation, including both cache outcomes where
   required; check inclusion in each referenced covering annotation.
3. For each computed labelled successor, use its supplied edge reference to
   check endpoints against the annotation-to-vertex projection and check that
   the stored cost is at least the independently calculated label charge.
   Also bind initial and terminal annotations to graph entry and exit.
4. Independently validate value closure, potential decrease/nonnegativity and
   initial bound, and the progress ranks. Check the capacity rule derived from
   that evidence and the architectural-retirement/round progress proof.
5. Check exact sparse primal feasibility, dual feasibility/signs and objective
   agreement. Accept only if all required components succeed.

This is logical organization, not a claim that runtime executes these bullets
in exactly this order or computes no component twice. No convergence search,
loop unfolding or optimizer call occurs in the independent consumer.

For A0 the recomputation returns (S_hit,Hit), (S_miss,Miss). The actual
`recomputed-transitions.tsv` records S_hit included in A1 and S_miss included
in A2, both true. e0/e1 have the required endpoints and costs 1>=1, 2>=3/2.
Every generated successor must have a covering reference and a matching edge
reference. Dropping one does not remove the obligation. Larger covering states
and conservative costs can be accepted; exact equality is not required.

Fresh negative replays all returned InvalidEvidence: miss cost changed to 1;
omitted second A0 successor reference; e1 endpoint changed to vertex 1;
A0's miss coverage changed to A1; claimed bound changed to 33; e1 capacity
changed to zero. The CLI does not identify the first failed component; these
are whole-consumer rejections, not independent proofs that only one check fails.

## 6. Why LR charges compose without a graph-wide envelope

The resource history is path-specific. Let t be its current completed-round
clock, v its derived completion envelope, and C the sum of graph costs on that
path. Maintain t<=C and v<=C. Initially t=v=C=0. For a request of size s:

    f <= v' = max(t+Theta,v)+s/rho <= C+Theta+s/rho
    t' = max(t+1,f) <= C+max(1,Theta+s/rho).

The same new charge bounds v'. An idle/hit round increments t by 1 and preserves
v. By induction both are bounded by the new accumulated cost. Replacing the
rational charge 3/2 by the integer edge cost 2 preserves these inequalities.
This is the zero-residual normalization proof; C is not stored as a mutable
whole-graph envelope. Different paths may reach the same annotation with
different clocks, histories and accumulated costs. No bound on every actual
individual response by 3/2 is assumed. The generic LR service theorem establishes
f<=v'; the residual theorem proves how to account for it in the graph.

## 7. Exact LP example and the final logical chain

Use incidence +1 at each edge source and -1 at its target, entry balance +1,
exit balance -1. Check Ax=b and 0<=x<=u. For dual vertex potentials p and
nonnegative lower/upper multipliers l,y, check

    p_source - p_target - l_e + y_e = cost_e.

The dual objective is p_entry-p_exit+sum(u_e*y_e). In this packet both objectives
are exactly 34. `lp-arithmetic.json` also records an independent Python rational
recalculation, which is explanatory evidence, not the trusted checker.

A finite completed execution is covered by an abstract graph path. Its traversal
vector obeys the independently proved capacities and entry-to-exit flow balance;
its elapsed time is bounded by graph cost, which dual feasibility bounds by 34.
Progress/count/local service results separately give termination and constructive
existence under their profile-specific premises. A finite prefix alone does not
have the fixed exit balance. TU proves a separate integral-optimum result; it
is not required to justify this upper-bound implication.

## 8. Provenance and limits

Fresh producer and independent consumer replay: Accepted, 34/1. Consumer ran
with PATH=/nonexistent, so the replay could not call a solver executable.
Producer was compiled from current runtime sources using existing extracted
kernel sources from the audited blocking-final runtime. The inspection helper
links those definitions and recomputes all 128 labelled transitions/inclusions.
No new proof extraction or kernel checking was performed for this walkthrough;
see the included 25 November audit for earlier independent kernel validation.
No proof, production source, consumer source or manuscript was modified.

Do not compare this number to the older 37/1 example without comparing model
bytes: this run uses Theta=1/2 and rho=1. It is also not the same evidence as the
local-service result even if the displayed numeric bound happens to coincide.

Structural work statistics in consumer.log are not elapsed seconds or a complete
bit-cost measure. Model implementation and declared profiles delimit the claims;
no physical-hardware or exact-WCET claim follows from this example.
