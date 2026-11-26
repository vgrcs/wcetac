# Constructive termination under operational round-robin service

## Result

`CfgRoundRobinExistence.cfg_rr_finite_exists_and_bounded` proves that an
accepted finite certificate at the population-derived LR parameters yields
an existing operational RR execution that is finite maximal, reaches the
declared drained exit, and satisfies
`rr_qnat (rr_machine_now resource) <= bound`.

The execution starts at `cfg_finite_initial` and
`rr_machine_initial population`. Its existence and maximality are conclusions.

The remaining premises are exactly:

- Acceptance by `cfg_lr_check_finite` at `rr_machine_theta population` and
  `rr_machine_rho population`.
- Concrete initial registers and signed/unsigned flags belong to their regions.
- A finite list `population`, with `NoDup population` and the target in it.
- A positive natural request amount `units`.
- Independent machine request size equals `rr_qnat units`.

The population is nonempty by target membership. Its parameters are
Theta = length(population)-1 and rho = 1/length(population), interpreted
rationally. The readiness function `others : nat -> nat -> bool` is arbitrary.
No fairness, departure, completion or generic LR resource contract is assumed.
The model forces the target pending during a blocking request and rotates
after grants; other clients may change readiness on every cycle.

## Mathematical proof

Fix an accepted certificate, initial values and admitted RR configuration.
Acceptance gives supported source admission, initial count-invariant membership
and checked count/progress evidence. Define
K = `cfg_total_round_capacity upper cap`.

Every initialized finite RR prefix projects through `cfg_rr_trace_projects`
to an LR observed prefix with the same architecture, pipeline, labels and
observations. The established `cfg_lr_checked_round_capacity` gives at most K
labels. Thus K uniformly bounds normalized pipeline rounds.

For a prefix whose source instruction is present, use
`cfg_rr_initialized_nonterminal_successor`. This existing theorem first
obtains successful machine preparation from initialized structural progress.
Its RR projection maintains permutation of the original population; therefore
duplicate-freedom and target membership hold in the current rotation.
`machine_rr_prepared_progress` invokes `rr_machine_service_total` to obtain
an operational service successor. This is an execution of the existing
`rr_fifo`/`rr_serve` rules, not a chosen rational departure.

Concatenation preserves both actual RR resource endpoints and the exact order
of labels and observations. In particular rotation and last completion persist.

Construct a terminal prefix by induction on n with invariant
K <= length(prefix)+n. Start with the empty prefix and n=K.
Evaluate the option-valued source image:

1. If absent, return the current prefix.
2. If present and n is positive, append the operational singleton successor;
   its label length increases by one, so the induction hypothesis applies at n-1.
3. If present and n=0, that same extension would have more than K labels,
   contradicting the uniform bound.

This is natural-number induction in Prop, yielding a finite witness. It uses
neither classical choice nor negation of an infinite run. K is a proof measure;
it does not limit invariant convergence or change producer/checker execution.

An absent source is maximal: inversion of a hypothetical singleton RR trace
forces its preceding prefix to be empty. Empty trace preservation identifies
its initial architecture and resource with the current ones. The last
constructor would require source presence, contradicting absence.
Thus maximality follows from the existing operational transition relation.

Finally invoke unchanged `cfg_rr_finite_maximal_bound` on the constructed trace.
It proves both the declared drained exit and the rational RR clock bound.
The initial RR clock is zero, so this final clock is elapsed execution time.

Architectural retirements, normalized pipeline rounds, resource grant cycles,
and elapsed time are distinct quantities. Count/progress and scheduling lemmas
relate retirements to K rounds. RR service may take multiple grant cycles
inside one machine round. The existing timing theorem, not K alone, bounds
the final resource clock.

## Source correspondence

| Inference | Theorem | Reused premises/results |
| --- | --- | --- |
| RR completion and continued rotation | existing `rr_machine_service_total`, `rr_machine_service_embeds` | Operational FIFO service, finite population |
| Initialized nonterminal successor | existing `cfg_rr_initialized_nonterminal_successor` | Preparation progress, `machine_rr_prepared_progress` |
| Preserve concatenated execution order | `rr_trace_append` | Existing snoc trace constructors |
| Empty prefix preserves architecture/resource | `rr_trace_empty` | Existing trace constructors |
| Absent source is maximal | `cfg_rr_absent_maximal` | Empty preservation, source-presence constructor premise |
| Uniform normalized round bound | `cfg_rr_round_capacity` | `cfg_rr_trace_projects`, `cfg_lr_checked_round_capacity` |
| Construct finite maximal execution | `cfg_rr_initialized_finite_terminal` | Previous results, induction on natural allowance |
| Accepted certificate yields exit and WCET | `cfg_rr_finite_exists_and_bounded` | Finite/indexed refinement, initial count inclusion, unchanged `cfg_rr_finite_maximal_bound` |

## Relation to the raw-resource interface

This result does not claim equivalence of `machine_rr_trace` and
`machine_resource_trace`. The existing RR projection proves an LR service-step
witness and clock/envelope correspondence, which is sufficient here.

A further, trace-specific raw projection would need to record each operational
completion against the emitted request identity, with uniqueness across
occurrences and branches; connect natural RR arrival/completion boundaries to
rational service clocks; preserve the LR history accumulator and exact
`indexed_request_after` update, including idle steps; and relate the hidden
rotation/last-completion state to each continuing prefix. A relation defined
from one trace would not by itself establish a contract over all prefixes.

To instantiate `machine_coherent_resource` additionally requires one indexed
delivery function satisfying global accounting and FIFO, the busy-period-owner
pending-service property for every coherent reachable prefix, delivery-to-
departure, departure uniqueness, and no completion before arrival. These
properties must refer to the same operational requests. Completion bounds
alone do not establish them. In particular, discrete completion credits must
not silently be equated with a rational-time pending-service curve. Any
interpolation or ownership adapter would need its own proof.

No such adapter is postulated or needed for the present theorem.

## Scope and validation

This is the existing formal blocking RR model, with instruction-fetch requests
and the admitted register/control profile. It does not extend memory support
or claim physical hardware correspondence. No analyzer, checker, format, count,
LP, domain, pipeline or existing theorem was changed.

The generic new lemmas are closed under the global context. The finite
corollary retains exactly the primitive integer/array assumptions of
`cfg_rr_finite_maximal_bound`; no new semantic assumption is introduced.

Evidence is in `audit/2026-11-23/rr-termination/`. Validation is focused:
new compilation, independent kernel/source identity and assumption auditing,
dependency boundaries and relevant regression proofs. It is not a fresh
full-project clean build. Frozen archives and the prior constructive LR
sources are preserved.
