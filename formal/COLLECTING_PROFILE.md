# Minimal collecting numeric checker

`CollectingByteConsumer.collecting_bytes_accepted_sound` connects independent
program/model files and arbitrary format-3 certificate bytes to the complete
machine instance of the certificate argument. Acceptance establishes:

- Every finite maximal execution from an admitted initial state has a drained
  terminal endpoint and final clock at most the returned rational bound.
- No infinite sequence of admitted logical rounds starts from that initial
  state.
- From each admitted initial state, a finite terminal execution exists.
  Thus a run cannot evade the bound by ending at a nonterminal deadlock.

This theorem concerns independently supplied **typed straight-line numeric
programs**, interval initial registers, a cold instruction cache, initial clock
zero and the existing three-slot pipeline. Intermediate annotations may contain
live pipeline work. Instructions, operands, hazards, effects and terminal tests
are computed from the independent program. No producer correctness, leastness,
optimization algorithm, integrality theorem or LR service hypothesis is assumed.

The extracted byte consumer is exposed explicitly as `--profile collecting-numeric`.
It validates format-3 evidence using checked array indices, exact arithmetic
and bounded input/structural work. Its theorem composes the existing typed
reference theorem with verified parsing and the indexed semantic checker.
The Haskell dispatcher has been retired. Standalone extraction and replay are
exercised by [test_collecting_consumer.py](test_collecting_consumer.py).

The same theorem is also instantiated through a verified restricted assembly
frontend as `--profile collecting-assembly`. Its lexer, Menhir parser, full
consumption check and loader execute inside the extracted consumer. See
[test_assembly_consumer.py](test_assembly_consumer.py) for standalone assembly
replay and `CollectingAssemblyConsumer.v` for the frontend definitions.
This frontend preserves the machine and timing contract below.

`CollectingJoint.collecting_bytes_accepted_joint_sound` and
`collecting_assembly_bytes_accepted_joint_sound` strengthen this boundary with
one joint result for the **same maximal completed-round execution**:
architectural agreement with the decoded/loaded program, containment by a
supplied terminal annotation (registers, cache and drained slots), and final
clock at most `B`. They retain the existing no-infinite-run and terminal-run
existence conclusions. `LocalMachineSequential` adapts architectural prefix
preservation directly to local completed rounds; no LR service assumption or
second execution is introduced. For empty code, the covering result is the
initial annotation interpreted semantically, without requiring a certificate
row. No executable checker or certificate format changes are needed.

## Machine and timing contract

The structural machine retains `MachineRoundCore`'s scheduling, incoming-state
arbitration, instruction capture, buffered execution, simultaneous updates,
cache publication and retirement. A retiring instruction does not make its
slot available for a fresh issue in the same round. Capture uses its immutable
occurrence address plus four for PC operands. Numeric instructions cannot write
PC. Source addresses are dense and source-index occurrence identities remain
absolute; this profile does not need normalization or a loop fixed-point search
in the consumer.

The reference core type still contains an old service field. The local model
initializes it to `lr_service_initial 0` and preserves it as inert padding.
It cannot affect arbitration, cache classification, instruction effects or
the separate actual clock. No LR recurrence is evaluated by this checker.

The independent local-memory parameter is a nonnegative rational delay `D`.
One logical round without a miss advances the actual clock by one. A miss
arriving at clock `a` completes at an actual `f` satisfying
`a <= f <= a + D`, and advances the clock to `max(a + 1, f)`. Its conservative
round charge is `max(1,D)`. Thus overlap is accounted for at the round boundary;
these are not constant costs assigned to instruction opcodes.

`LocalRoundTiming` states a separate pending-service contract that requires a
departure witness while a request is pending. `LocalMachineProgram` proves
that such a witness produces a completed miss round. The final certificate
theorem quantifies over the **completed-round semantics**. It does not yet
quantify over a separate public arrival/wait/departure transition system.
In particular, a bound on already completed departures alone must not be
presented as excluding infinite external waiting. This local contract is not
inferred from a uniform per-request LR response bound.

## Direct containment and checking

The concrete cache has exact LRU contents. A must-cache annotation contains
promises about residency and age, so lack of a promise permits both a hit and
a miss. `CollectingCache` generates `[true]` for a guaranteed hit and
`[true; false]` otherwise. `CollectingRound` derives both complete successor
configurations and proves that the actual round has a corresponding collected
successor. It does not compare a concrete hit schedule with a forced-miss
schedule. No timing-anomaly hypothesis is needed for this same-case argument.

| Module | Established connection |
|---|---|
| `CollectingCache`, `CollectingSlots`, `CollectingRound` | Must-cache containment, instruction and hazard operations, complete three-slot publication and retirement. |
| `LocalRoundTiming`, `CollectingTimedRound` | Actual completion intervals, matching cache outcomes, clock coverage and telescoping charges. |
| `CollectingCacheFinite`, `CollectingFinite`, `CollectingReification` | Executable finite annotations, sufficient inclusion and conservative reification of functional registers/caches. |
| `CollectingProgram`, `CollectingInvariant` | Program-derived cursor and drained exit, initialization, every-successor containment, and the existing prefixed-point theorem. |
| `LocalMachineProgram` | Preserved concrete well-formedness, decreasing source/phase rank, progress and maximal termination. |
| `CollectingGraph` | Positional binding of every derived alternative to a checked coverage reference, count edge and sufficient timing charge. |
| `CollectingExecution` | Execution-to-counter induction and timing accounting, reusing `CountFlow` and exact `Flow` checking. |
| `CollectingCertificate` | Arbitrary-certificate maximal-execution bound, no infinite execution and terminal execution existence. |
| `CollectingFiniteCertificate` | Finite list-table input, checked table shapes and the same acceptance theorem without supplied lookup callbacks. |
| `CollectingIndexed` | Combined semantic/count/charge pass with array lookups, indexed count/projection checks and exact sparse LP checking. |
| `CollectingInputWire`, `CollectingCertificateWire` | Independent typed program/local model decoding; full format-3 parsing, literal field preservation and token roundtrips. |
| `CollectingBudget`, `CollectingEmpty`, `CollectingByteConsumer` | Pre-parse byte limits, pre-allocation structural limits, empty-program zero rule, input binding and the byte-level acceptance theorem. |

Concretization does not require an annotation to be reachable or produced by
the analyzer. Local containment and sufficient inclusion quantify over every
represented state. Executable admission checks representation consistency;
concrete initialization and transition preservation independently establish
the well-formed machine universe used in the termination proof. The complete
lattice for invariant reasoning is the powerset of concrete states, not a
claim that the finite certificate representation is itself a complete lattice.

The combined checker computes each annotation's successor list once. Its
graph-row check implies the existing invariant-row check; it does not run
both successor computations. Supplied references only select an annotation
and graph edge for validation. Missing alternatives, incorrect endpoints,
false terminal claims and understated charges cannot pass. Extra supplied
graph edges may conservatively overapproximate behavior, but their count
inequalities and LP constraints are checked too.

LP costs and capacities currently use the existing integer graph format.
A supplied integer cost must bound the exact rational local charge; delay
itself need not be integral. This may introduce outward rounding. Primal and
dual evidence remains rational, and TU is outside the acceptance theorem's
dependency chain. Initial inclusion, local closure, graph projection, count
inequalities, capacity agreement and exact LP optimality are all checked.

## Executable boundary and work accounting

The program document starts with magic `57435050`, version 1. The separate
local model uses magic `57435052`, version 1, profile 1; it supplies cache
capacity, exact rational delay and sixteen initial register intervals.
The certificate uses magic `57434343`, version 3, profile 1 and embeds the
literal integer-token sequences of both independent documents. The kernel
compares those sequences itself. Whitespace may differ, but changing even a
semantically equivalent rational spelling requires regenerated evidence.
There is no hash-collision assumption and no Haskell decoding callback.

Known malformed encodings and failed semantic evidence yield `InvalidEvidence`.
Unsupported versions, instructions or profiles, exhausted limits and runtime
resource failures yield `Unknown`. Neither result authorizes a bound. The
default limits are 1,048,576 bytes per document and 4,000,000 explicit structural
work units. Declared graph dimensions are included before array allocation;
a short decimal encoding of an enormous dimension cannot bypass that check.
These limits are not a wall-clock timeout or a bound on all arithmetic costs.

The combined checker derives successors once per annotation and checks every
supplied coverage reference once on acceptance. It uses the existing verified
array count, projection and sparse flow checkers. Its instrumented visit bound
is proved in `collecting_indexed_work_bound`; accepted annotation and coverage
counts are exact in `collecting_indexed_accepted_visits`. Table conversion,
shape checks and the LP vertex pass add linear scans of explicit evidence.
Dense count checks contribute `nodes * dimensions + edges * dimensions`;
they are included in local obligation size, not hidden inside graph size.

The intended bound is
`F(source) + decode + O(S_local + nnz(A) + m + n)`, with domain-operation and
arithmetic bit costs separate. The current decoder's `read_size` scans its
remaining token suffix; **decoding itself is not claimed linear**. Program
image lookup/reification and finite-cache admission/inclusion also have
explicit list-search costs within the semantic operations. The visit theorem
therefore does not imply linear wall-clock runtime or compact evidence.

The standalone `wcetac-collecting-producer` is an untrusted OCaml convenience
for this restricted profile. It retains every generated hit/miss alternative,
constructs ancestor counter rows, and supplies exact longest-path primal/dual
witnesses. Dense rows and branching can make evidence large; generation stops
with `Unknown` at its limits. The Haskell CLI runs the separate extracted
consumer on the resulting file before reporting verified acceptance. With
`--verify`, neither producer nor optimizer is invoked. The older Haskell
producer and GLPK remain available for the reference routes.

The OCaml consumer wrapper performs bounded file I/O and result presentation.
Decoding, program/model binding, admission, semantic successors, inclusion,
count/charge/LP checks and their decision all execute extracted Rocq code.
The primitive array/Uint63 specifications and their OCaml runtime bindings
remain the same published trust boundary as the existing array libraries.

## Validation and remaining extensions

The original nonleast one-instruction fixture contains ten annotations and
nine successor references, including both outcomes of its unknown must-cache
fetch. Its valid certificate has bound 6. Mutations cover omitted/exchanged
alternatives, invalid references, false infeasibility, false terminals,
insufficient clocks, unjustified capacities and invalid optimization evidence.
One witness supplies a valid LP optimum of 5 after lowering a miss charge
below `3/2`: LP validation succeeds while the semantic checker fails. Valid
fractional primal and dual evidence also passes the indexed exact checker.

`formal/test_collecting.py BUILD_DIRECTORY` preserves the 31-check finite
reference harness. `formal/test_collecting_consumer.py BUILD_DIRECTORY`
extracts the file consumer and a separate untrusted producer. It generates
fresh empty and multi-instruction files, independently verifies them, checks
actual visit counts, and mutates encoding, binding, coverage, graph, charge
and LP fields. It preserves exact rationals beyond floating-point precision
and fail-closed budgets. After building proofs in the pinned environment:

```sh
OPAMROOT=/tmp/wcetac-formal-opam opam exec --switch=wcetac -- \
  python3 formal/test_collecting_consumer.py /tmp/wcetac-formal-collecting-consumer-build
```

The empty program has a separately proved canonical zero certificate; no
artificial LP transition is introduced. The audit records fresh compilation
and assumptions for new statements, independent kernel checking, and any
reuse of unchanged baseline proof objects. Extraction retains arbitrary
precision. The Rocq kernel, extraction, OCaml toolchain and numerical runtime
assumptions remain explicit; regressions do not replace the proofs.

The joint-result regression is `mov r0,r2; add r1,r0,#3` with initial
`r2` in `[4,7]` and the other initial registers zero. Fresh numeric and assembly
certificates each have 29 annotations, 28 coverage references, and bound 10
under capacity 4 and local delay `3/2`. All four terminal alternatives have
`r0` in `[4,7]` and `r1` in `[7,10]`. Narrowing a required terminal `r1` upper
bound to 9, with the count/flow/LP evidence untouched, fails semantic checking.
`CollectingJointTests` separately checks invariant closure and the empty joint
result in Rocq. These are straight-line results, not bounds for the loop below.

Remaining extensions are broader assembly, flags/control, loops, calls, data memory
and LR service through their separate interfaces and proofs. Warm initial-cache
lemmas exist below the final theorem, whose initialization is currently cold
only. Loops additionally require normalization and a checked count/progress
argument in place of the numeric source-rank termination proof. Simply enabling
branch opcodes would not establish these obligations. The independently
scheduled forced-miss proof remains relevant to that abstraction, not a premise
of the completed same-case collecting profile.

The requested `add; sub; cmp; bne` backward-loop milestone is **not yet an
accepted profile**. `CountdownDomainTests` checks its three arithmetic/guard
contexts with the existing word and backward-projection operations and checks
the four-entry cache after the access word `0,4,8,12`. These are preparatory
domain witnesses, not a generated loop certificate or an execution-to-flow
proof. In particular, the repeated-hit witness is conditional on that cache
annotation; it does not establish the pipeline's actual prefetch state.

The separate `AssemblyLoopBounds`/`AssemblyLoopSource` experiment now proves
prefix body bounds, exact completed counts, and termination for the sequential
assembly countdown using static-PC invariants and potentials, without unfolding.
See the standalone loop-bound section in `README.md`. It does not instantiate
pipeline control execution or extend this WCET certificate profile.

The immediate open round obligation is to add CMP-produced comparison state
and BNE consumption to concrete and collecting slots, enforce the SUB-to-CMP
and CMP-to-BNE dependencies, and prove simultaneous publication/flush/target
installation containment. The current numeric round cannot execute those
instructions. `machine_program_cursor` and occurrence alignment also identify
the dynamic serial with the static source index; they must be replaced for
cyclic programs without weakening fresh-occurrence ownership. The local
live-interval invariant must also account for discarded occurrences when a
branch flushes younger work; a fetch count is not a committed-backedge count.
The straight-line rank then needs a committed-progress/count replacement. Until
these steps and their byte/certificate adapters are proved, no loop bound,
loop terminal annotation coverage or loop certificate mutation acceptance
claim follows from the domain witnesses.

The result settles the minimal completed-round semantic/checker composition
and its file consumer. It does not close the separate forced-miss/LR scheduling
argument or promote the existing Haskell analyzer to a verified whole-machine
implementation.
