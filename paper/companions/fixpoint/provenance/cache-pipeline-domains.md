# Actual cache, pipeline and collecting abstract domains

Read-only source audit, 19 November 2026. Source root: `revision-2026-11-19/wcetac-review/`; paths below are relative to it. No proof execution or examples are used as evidence for these source statements.

## 1. Main correction to the note

The implementation is not merely an interval analyzer for loop-bound inference. Its represented invariants include committed register values, captured operands, buffered results, exact control/occurrence information, the global instruction cache, and cache snapshots saved in active pipeline tasks. Collecting alternatives retain correlated whole configurations. Loop counts, progress and timing are separate results.

There are already **explicit semantic domain constructions and Galois connections** in the supplied formal source:

| Domain construction | Actual declarations |
|---|---|
| Completion of any family of concretizations | `formal/theories/SemanticHull.v`: `semantic_hull` (10), `semantic_domain` (20), `semantic_adjunction` (30), `semantic_sup` (61), `semantic_inf` (72) |
| Must-cache completion | `CacheDomain.v`: `cache_domain` (17), `cache_domain_adjunction` (22) |
| Finite alternatives and their semantic completion | `CollectingDomain.v`: `alternatives_domain` (12), `alternatives_adjunction` (15) |
| Existing timed pipeline instance | `PipelineCollectingDomain.v`: `pipeline_domain` (11), `pipeline_adjunction` (16), `pipeline_round_domain_sound` (32) |

These facts must not be weakened to “only an informal concretization exists.” Equally, they must not be strengthened to “finite certificate lists are a complete lattice.” The semantic completion is explicit, and executable representations embed in it.

## 2. A common mathematical completion

Let `U` be the chosen concrete universe and let each basis element `b` have a meaning `g(b) subset U`. The source defines the closure

    h(X) = U intersect intersection { g(b) | X subset g(b) }.

The completed domain consists of the `h`-closed subsets of `U`, ordered by inclusion. Abstraction is `alpha(X)=h(X)`; concretization is set inclusion/identity on a closed set. For `X subset U`,

    alpha(X) subset Y iff X subset gamma(Y).

The source uses predicates and proves equality extensionally (`semantic_equiv`), rather than quotienting record identity. Mathematically one may use actual subsets or explicitly quotient by equality of meanings. Joins are `h(union_i Y_i)`; meets are `intersection_i Y_i`. The empty-index meet is `U`. The basis embedding has meaning `U intersect g(b)`.

Proof spine for a self-contained note: `h` is extensive, monotone and idempotent; fixed points of a closure operator are closed under intersections; closure of a union is the least closed upper bound; the adjunction follows from extensivity and closure. The source proves all these components in `SemanticHull.v`, including the insertion modulo `semantic_equiv` (`semantic_insertion`, 59).

The closure definition is mathematical, not a claim of executable enumeration of all concrete states or all basis elements.

## 3. Must-cache domain

### Concrete universe

Fix capacity `k`, address set `Addr`, value set `Val`, and immutable instruction image `I:Addr -> Val`. A concrete cache can be described as a finite most-recent-first sequence of distinct addresses of length at most `k`, with stored values supplied by `I`. Equivalently, it is a partial map `C:Addr -> option(N x Val)` whose residents have exactly the ages `0,...,m-1`, each age owned by one address, with `m <= k`, and values equal to `I`.

This is precisely `cache_exact_representation` in `CacheRepresentation.v:24`: admitted ages and immutable values; `cache_age_unique`; a bounded contiguous resident prefix. It is independent of reachability and producer origin. The finite stack representation and `cache_stack_admission_sound` are provided later in that file.

### Executable must information and concretization

A promise map `a:Addr -> option(N x Val)` records a definite resident with an **upper bound on its age**. Its meaning is

    gamma_cache(a) = { C in U_cache |
      a(x)=(u,v) implies there exists r <= u with C(x)=(r,v) }.

This is `cache_contains` (`CacheLRU.v:34`) restricted to the exact-cache universe (`CacheDomain.v:25`). A missing entry makes **no promise**; it does not assert a miss.

The map with no promises has meaning all of `U_cache`: it is top information, not bottom. Unreachable bottom is a separate representation `None` whose meaning is empty (`CacheDomain.v:29,32,35`). A concrete cold cache is the empty exact stack, whereas an abstract empty promise map also includes warm concrete caches. Cold initialization is an independently specified concrete initial-state fact, not the semantic meaning of empty must facts.

The finite numeric encoding is a list of `(address, upper_age)` pairs (`CollectingCacheFinite.v:14`). Admission requires distinct addresses and every upper age below capacity. Repeated/missing **ages** are allowed: they are upper bounds, not exact LRU positions. In the numeric machine, the immutable cached value is the address itself, and instruction lookup uses the model image separately.

### Information order and join

The computable information order is:

    a <=_info b iff every promise (x,u,v) in b has a promise (x,u',v)
                    in a with u' <= u.

Thus smaller means more informative. This is `cache_information_le a b := cache_contains b a` (`CacheLRU.v:197`). It implies semantic inclusion (`CacheDomain.v:43`). It is a sufficient representation comparison, not claimed complete for semantic inclusion of all possibly inconsistent promise sets.

`cache_must_join` keeps addresses promised by both inputs with equal values and takes the maximum of their two age bounds; all other promises are forgotten (`CacheLRU.v:63`). The source proves this is the least upper bound in the information order (`cache_join_upper_left/right`, `cache_join_least`). In the **completed semantic domain**, the source establishes a sound upper bound (`cache_domain_join_sound`, 49), not equality with the completed domain's best semantic join. Retain that distinction.

### Access and classification

Exact LRU moves the accessed address to age zero. On a miss, all old residents age by one. On a hit of age `r`, only residents younger than `r` age by one; old entries outside capacity are removed.

The implemented must update inserts age zero, increments **every other promised age**, and drops promises reaching capacity. It deliberately overages some hits. `cache_must_access_contains` (`CacheLRU.v:94`) proves soundness, and `cache_domain_access_sound` (`CacheDomain.v:66`) embeds it in the semantic domain. Neither declaration proves best-transformer equality.

Classification uses the **pre-access** cache. `collecting_cache_outcomes` (`CollectingCache.v:17`) returns `{hit}` if residence is promised and `{hit,miss}` otherwise. `collecting_cache_access_contains` (71) proves a matching actual classification and updated-cache representation for every represented concrete input. Both abstract outcomes use the same sound must update; their subsequent pipeline phases differ. Impossible alternatives may remain. There is no need to invent a separate implemented may-cache domain, and no maximum-cost selection is used to remove the other outcome.

## 4. Pipeline row carrier and concretization

`CollectingSlots.v` defines the following structural row:

    core# = (register_intervals, fetch_pc, slot0#, slot1#, slot2#,
             next_issue, next_request, global_must_cache).

Each slot is either `Reusable(reuse)` or `Active(task#)`, with

    task# = (occurrence, saved_sequential_pc, phase,
             captured_operand_intervals, buffered_result_intervals,
             saved_must_cache).

Exact source declarations: `collecting_task` (12), `collecting_slot` (20), `collecting_slots` (23), `collecting_core` (28). This is three authoritative **storage slots**, not three pipeline stages. The declared architecture is five-stage, in-order and non-predicting; the active-phase datatype is `MissFI | DI | EX | MEM`, with fetching/retirement reflected by transitions and reusable states. Reusable `Ready` and `OldDone` remain distinct because their arbitration priority differs.

`collecting_core_gamma` (`CollectingSlots.v:57`) is a conjunction of:

- exact fetch PC, next issue identity and next request ordinal;
- same reusable/active constructor in each slot;
- for active slots, exact occurrence identity, saved PC and phase;
- pointwise interval containment for committed registers and captured operands;
- positional matching of buffered writes: same destination register, value within the paired interval;
- must-cache containment for the global cache and **each active task's saved cache**.

`collecting_task_gamma` (37) and `collecting_slot_gamma` (48) give the component relations. This row describes many possible concrete machines, even though its structural fields are exact. It is not simply one exact concrete pipeline state.

The concrete `machine_round_core` contains a legacy service-state field. `collecting_core_gamma` deliberately does not inspect it. That is a representation fact, not a theorem that service history may be discarded from a timing argument.

### Inclusion and finite representation

`CollectingFinite.v` replaces register functions by lists, stores finite cache promises, and recursively represents tasks and slots. Register reification samples keys 0--15 and interprets other keys as full signed-word intervals. `collecting_finite_core_leb` (197) demands equal fetch/issue/request fields, compares the three matching slot shapes, uses interval containment, and checks all upper cache promises in the lower cache. `collecting_finite_core_leb_contains` (207) proves its semantic implication.

This test is sufficient, not a complete semantic inclusion procedure. Finite representation admission (`collecting_finite_core_admitb`, 236; specification, 307) checks sixteen well-formed register intervals, buffered-result interval validity, and finite cache promises. It does **not** by itself establish all structural machine/profile admission, coherent source binding or concrete progress. Those are separate obligations.

There is no demonstrated general operation joining two rows with different phases/identities into one raw core. The faithful join presentation is to retain both whole rows in the collecting layer.

## 5. Collecting alternatives and the actual Galois connection

For any row concretization `gamma_R`, a finite list `B` denotes

    Gamma(B) = union_{b in B} gamma_R(b).

The empty list denotes bottom. List concatenation represents exact finite union (`CollectingDomain.v:23,30`). If every source row is contained in some target row, the source union is contained in the target union (`alternatives_coverage_sound`, 42). This one-row witness is sufficient but may be incomplete for coverage by a union.

The semantic completion of these finite-union meanings is `alternatives_domain`. It has the general adjunction and arbitrary semantic joins/meets from Section 2. The finite lists themselves need not form a complete lattice, and their order should be semantic coverage or an explicitly sufficient comparison. Do not call every list a canonical antichain: no antichain-normal-form theorem was located in these definitions.

The named `pipeline_domain` in `PipelineCollectingDomain.v` uses timed pairs `(core#,t#)` and

    gamma_timed(core#,t#) = {(core,t) | gamma_core(core#,core) and t <= t#}.

Its concrete universe is all `machine_local_timed_state` (`pipeline_universe := True`), rather than an implicit well-formedness predicate. The adjunction is explicit, finite representation is exactly existential row coverage, empty is bottom and concatenation is an exact finite semantic join. `pipeline_round_domain_sound` assumes successful abstract preparation and covers concrete successful local timed steps.

For a fixpoint note that separates timing charges, use the **clock-free core** concretization already defined in `CollectingClockFree.v:12`: `gamma_core(core#, fst timed_state)`. The general `CollectingDomain.v` construction applies to it as a mathematical instance. Do not label that clock-free presentation as the literal timed `pipeline_domain` definition. The note can state both precisely: structural rows for invariant closure; the existing optional upper-clock extension for the timed adapter.

## 6. Whole-round transfer, normalization and integrated CFG rows

`collecting_prepare_valid` (`CollectingRound.v:79`) independently derives issue, decode, all three slot updates and retirement from the incoming core and immutable model. It retains each cache outcome. All stage updates use the same incoming state and are published together; they are not serial independent-stage transitions. `collecting_prepare_valid_contains` (213) gives a matching abstract output for every represented concrete successful preparation, preserving the actual fetch classification and event correspondence. Unsupported generation is failure, not successful empty output.

For integrated control flow, the row is

    cfg_annotation = order_value x collecting_finite_core.

Its meaning is architectural order/value containment, core containment, and equality of architectural and core general-purpose register values at keys below 15 (`CfgLocalClosure.v:46`). This is a **coherent conjunction**, not an unconstrained cartesian product allowing unrelated architectural and pipeline register files.

The actual validated concretization is

    Gamma_norm(a,(s,c)) = Gamma_cfg(a,(s,N(c))) and fresh(c),

where `N` canonically renames live occurrence identities and the next issue identity (`CfgCheckedInvariant.v:12`). Source addresses, saved PCs, register values, cache contents/snapshots, next request ordinal and service history are not renamed/reset. Relative order on live names is preserved. `collecting_normalize_contains` (`CollectingNormalized.v:34`) relates paired normalized representations; `cfg_normalized_successor` (`CfgCanonical.v:96`) proves successor equivariance under freshness. These are not claims that raw pre- and post-normalization concretizations are literally equal.

Finite reification forgets unsampled cache promises and therefore weakens information safely (`CollectingReification.v:161`). Its containment theorem does not require the supplied finite address list to contain every possible address. Duplicate/representation admission is separate.

`cfg_local_successors` (`CfgLocalClosure.v:27`) derives all outputs, normalizes and reifies them. `cfg_checked_successors_contains` (`CfgCheckedInvariant.v:38`) proves complete coverage for the selected successful-step relation, using freshness and register coherence. Terminality is declared exit PC, all slots reusable, and no instruction at the exit; it is not any location whose generator happens to return no outputs.

Normalization does not prove universal producer convergence. In particular the next-request ordinal remains exact, and distinct continuations can still grow. The existing finite-threshold argument for fixed interval components cannot be extended automatically to this structural collecting producer.

## 7. Honest example and figure

Use capacity two and distinct instruction addresses `p,q`. Let the must promise be only `p -> upper_age 0`. It represents both exact caches `[p]` and `[p,q]` (most recent first). Accessing `q` is a miss in the first and a hit in the second. The abstract classifier must retain both outcomes. The common abstract post-cache is `{q:0,p:1}`. On issue, the resulting task phase is `MissFI` for the miss and `DI` for the hit. Both whole successor rows are retained, with the same newly issued occurrence and the appropriate shared fields.

A compact figure can show the one input must row branching into the two **correlated whole pipeline rows**. The labels should be `hit / DI` and `miss / MissFI`, with the shared updated cache written in each row. It demonstrates that the pipeline component is abstract, why unknown must information is not a definite miss, and why elapsed-cost-only pruning is not the inclusion criterion. This is a mathematical illustration of existing operations, not a benchmark or a claim that the two phases have equal timing.

## 8. Recommended scope of the revision

Add explicit domain definitions before the generic fixpoint theorems: word/register properties, cache promises with completed semantic domain, structured pipeline rows, collecting completion, and normalized coherent CFG interpretation. Prove the shared completion/adjunction result, cache update/coverage result, and finite collecting union/inclusion result mathematically. State the supported machine's whole-round successor-containment contract with its exact interpretation and retain the existing generic closure/validation proof. A complete derivation of every opcode and machine schedule would become a different machine-semantics report; it should not be silently claimed by the new domain section.
