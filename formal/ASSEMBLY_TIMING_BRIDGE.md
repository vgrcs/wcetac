# Assembly value/count evidence and collecting timing

The first joint instance supports ADD/SUB with immediate operands, regular
registers R0--R14 (including aliases), and signed Word32 immediates. Other
instructions or out-of-range immediate encodings return Unknown in this route.
The source loader, model admission and timing profile retain their existing
restrictions. In particular, branches and loops are not yet timed here.

## What the connection proves

`AssemblyTimingBridge.v` derives an architectural program from the independent
numeric program. Every sequential retirement prefix has a corresponding path in
the assembly value/count semantics, with the same R0--R14 values. Pipeline PC
publication is handled separately from the architectural source cursor. Each
selected instruction address contributes one traversal at retirement, not one
per round, issued fetch, or cache access. Arithmetic uses Word32 wrapping.

`AssemblyTimingCertificate.v` derives initial value intervals from the independent
timing input and checks supplied value/count rows and polynomial potentials.
It then invokes the existing collecting timing checker. The joint acceptance
theorem supplies the existing termination/timing guarantee and value coverage
and selected-instruction bounds for the same maximal execution. No producer
schedule, convergence correctness, optimizer correctness or inferred count is a
premise. Counts and fixed-point invariant checking remain separate obligations.

`assembly_timing_source_sound` additionally connects this result to the existing
verified assembly parser and loader. Count evidence is still supplied as typed
Rocq/OCaml data; this is not a new independently exchangeable byte format.
The initial flag labels are false because this common profile neither reads nor
writes comparison flags; no general flag correspondence is claimed.

## Original joint route and derived-capacity route

The original `assembly_timing_check` retains the graph-count witness checks.
The new `assembly_capacity_check` instead reconstructs capacities from assembly
counts and does not check or trust those old graph-counter rows.

For the current straight-line profile, all source addresses must be among the
selected count sites. Duplicate sites do not multiply the charge. The architectural
bound then gives N <= U, where N is the number of source instructions. The existing
machine progress rank starts at 5N and strictly decreases on every completed
round. Thus every completed execution has at most 5U completed rounds, and every
individual timing-graph edge has at most 5U traversals. The kernel replaces every
supplied flow capacity with 5U before checking the exact LP witness.

`CountTraversalBound.v` proves the generic edge-count/length and flow-bound bridge.
`AssemblyRoundCapacity.v` connects total architectural visits to machine progress.
`AssemblyCapacityConsumer.v` checks initialization, all timing successors, graph
projection and the LP witness, and proves the execution bound, exclusion of infinite
runs and existence of a terminal execution. It reuses the verified source loader.

Five is a logical-stage progress coefficient, not an instruction latency. Rational
round charges still come from the cache/pipeline model. The uniform capacity is
conservative and can be weaker than edge-specific bounds. The proof applies to
execution from the declared empty initial pipeline of this finite profile. It
must not be reused for arbitrary loop CFGs or nonempty entry pipelines without
new accounting proofs. A refined mapping can later account for individual
retirements, in-flight work and control boundaries.

The example's traversal bound 1 and timing bound 6 are different quantities.
The timing bound is obtained by the existing cache/pipeline and LP checks; it
is not a constant assigned to ADD. The regression timing annotations include
both permitted first-fetch classifications and nonleast value intervals.

General assembly control flow, memory, LR service, compact loop certificates,
full bit complexity, public CLI migration and a count-evidence byte codec are
outside this first bridge. Existing executables and certificate formats remain
unchanged. The existing primitive-array/runtime assumptions still apply to the
timing consumer; the architectural bridge adds no axioms.

## Reproduction

After the normal pinned proof build (which discovers the new theories/tests):

```sh
OPAMROOT=/tmp/wcetac-formal-opam opam exec --switch=wcetac -- \
  python3 formal/test_assembly_timing.py BUILD_DIRECTORY --report /tmp/assembly-timing.json
```

The extraction harness checks accepted evidence and malformed count/value/timing
variants, and checks that fixture generation and inference have not entered the
extracted consumer. Rocq regressions also cover assembly input, rejected branches,
aliases, PC operands, nonleast intervals, two selected retirements and wrapping.

## Validation of this iteration

The three new proof/test modules compile and pass independent `rocq check`;
24 statements pass assumption auditing
and the transitive dependency audit. The architectural bridge has no axiom
dependencies; composed timing acceptance retains the documented array and
native-index assumptions. The extracted joint consumer passes eight checks;
the existing collecting consumer passes its 31 checks. Package and whitespace
checks pass. These are targeted checks, not a rerun of the entire repository's
regression suite or a public-profile promotion.

## Derived-capacity extraction

```sh
OPAMROOT=/tmp/wcetac-formal-opam opam exec --switch=wcetac -- \
  python3 formal/test_assembly_capacity.py BUILD_DIRECTORY --report /tmp/assembly-capacity.json
```

This is a separate typed reference route, not a public CLI migration. It reuses
the finite timing certificate container for compatibility, but discards its
old count witness and supplied flow capacities. The executable constructs the
new capacities itself. Its extraction audit excludes the old graph-counter
checker as well as producer search. Costs, graph endpoints, coverage and exact
LP witnesses remain checked. No constant-time indexed refinement or new linear
complexity claim is made for these list-based adapters.

The derived-capacity iteration compiles and passes independent kernel checking.
Its 18 proved statements have no axiom dependencies under `Print Assumptions`;
the list-based route does not use the indexed consumer's primitive arrays.
Nine extracted capacity checks pass, including removal of the old count rows,
reconstruction despite unusable supplied capacities, and rejection of incomplete
site coverage, understated bounds, missing coverage and wrong graph endpoints.
The extracted code contains neither the old count-row checker nor inference.
