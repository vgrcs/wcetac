# Constructive termination of LR resource executions

## Result and scope

Theorem `CfgLRResourceExistence.cfg_resource_finite_exists_and_bounded` adds
finite execution existence to the 23 November resource-to-CFG refinement.
For an accepted finite LR certificate, concrete registers/flags in the input
regions, valid LR parameters and the existing independent
`machine_coherent_resource` contract, it proves existence of labels, events,
a final machine state and a service state satisfying:

1. The existing initialized `cfg_resource_trace`.
2. The existing `cfg_resource_maximal`.
3. `cfg_finished_at` at the independently specified exit.
4. `lr_service_clock finish <= bound`.

Neither a trace nor maximality is supplied as a premise. The initial pipeline
is the existing `machine_round_initial`, fixed by `cfg_finite_initial`.
The theorem covers the admitted register/control profile. It adds no memory
extension, raw round-robin resource instance or physical hardware claim.

## Conventional proof

Fix the input, certificate, initial concrete values, resource delivery function
and departure relation. Certificate acceptance gives the existing checked
count/progress evidence and its initial-state inclusion. Let
`K = cfg_total_round_capacity upper cap`.
This is a bound on normalized pipeline rounds, derived by the existing
round-versus-retirement accounting. It is not an instruction timing constant,
a fixed-point iteration limit or an elapsed-time bound.

First consider any finite raw resource prefix from the initialized state.
Resource-to-coherent refinement places this exact prefix in the coherent LR
semantics, retaining its departure relation, request identities, service state,
labels and events. The existing count/progress theorem then gives length at
most K. This applies uniformly to every such prefix.

If the prefix's source instruction is present, the existing coherent progress
theorem supplies a singleton extension. Erasing the coherent proof produces a
raw resource extension with the same actual departure and service state.
Concatenating the two raw traces preserves their exact labels and events.

We construct a terminal prefix by natural induction on a remaining allowance n,
maintaining K <= length(prefix) + n. Instruction presence is decidable by
evaluating the program's option-valued source image.

* If the source is absent, return this prefix.
* If it is present and n > 0, construct the singleton extension and use the
  induction hypothesis at n-1. Its length is the previous length plus one.
* If it is present and n = 0, progress would give a prefix longer than K,
  contradicting the uniform length bound.

Start with the empty initialized prefix and n=K. This yields a finite raw trace
ending at an absent source. No classical choice, excluded middle or inference
from absence of infinite executions is used. Successor witnesses are consumed
inside Prop; this is not a newly extracted executable scheduler.

To prove maximality, suppose an absent-source endpoint had a singleton raw
trace. Inverting its final constructor forces its preceding prefix to have
zero labels. An empty raw trace preserves its initial state and service state.
The final constructor would therefore require presence at the absent source,
a contradiction. Maximality follows from the transition rules, not allowance
exhaustion.

Finally apply the unchanged `cfg_resource_finite_maximal_bound` to the
constructed trace and maximality proof. It supplies the declared exit and WCET
inequality. Its timing, graph and LP arguments are reused without duplication.

## Proof correspondence

| Mathematical step | New theorem | Existing dependencies |
| --- | --- | --- |
| Exact trace concatenation | `resource_trace_append` | `machine_resource_trace` constructors |
| Zero-round state preservation | `resource_trace_empty` | Same constructors |
| Absence implies maximality | `cfg_resource_absent_maximal` | Existing presence premise and maximality definition |
| Construct a nonterminal successor | `cfg_resource_nonterminal_successor` | `cfg_resource_trace_coherent`, `cfg_coherent_initialized_nonterminal_successor`, `machine_coherent_trace_erases` |
| Uniform round bound | `cfg_resource_round_capacity` | Resource refinement, coherent projection, `cfg_lr_checked_round_capacity` |
| Natural-number construction | `cfg_resource_initialized_finite_terminal` | Previous lemmas and list-length arithmetic |
| Accepted certificate to bounded witness | `cfg_resource_finite_exists_and_bounded` | Finite/indexed checker refinement, count initial inclusion, unchanged `cfg_resource_finite_maximal_bound` |

## Assumptions and boundaries

The independent coherent resource contract remains a hypothesis. It includes
the previously established pending completion, ordering and accounting
obligations; acceptance of a certificate does not establish this contract.
No contract or existing theorem statement was changed.

The generic construction lemmas are closed under the global context.
The finite-certificate corollary retains the existing primitive integer/array
assumptions of the finite checker. Its assumption set must be compared to the
unchanged finite-maximal theorem, not described as axiom-free.

Validation records are in `audit/2026-11-23/lr-termination/`: focused compilation,
kernel/source identity and assumption audits, dependency boundaries, regression
logs and baseline source hashes. These checks do not constitute a fresh clean
build of the whole project. Existing frozen ZIP checkpoints are preserved.
