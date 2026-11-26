# LR resource-to-CFG refinement

This milestone closes the generic **finite resource-execution to checked CFG**
interface for the existing register/control profile. It does not change the
checker, pipeline, cache, abstract domains, CFG, or frozen local blocking result.
The independent service contract remains a model premise. No arbiter is added to
the analyzer and no hardware guarantee is inferred.

## What was missing

`machine_lr_observed_trace` assumes an `lr_service_step` at each round.
`machine_lr_coherent_observed` additionally matches request departures but still
assumes that step. Existing completion results construct a suitable departure;
they do not directly project an independently recorded departure into the graph.
The RR-specific projection (`cfg_rr_trace_projects`) already exists and is reused
unchanged by its own consumer. It is not the missing generic theorem.

The new `machine_resource_trace` records successful **existing** preparations,
source-running conditions, and actual departures indexed by the emitted request
ID. Its constructors require no LR step, deadline inequality, schedule, invariant,
graph binding, or charge. For a request it computes the existing
`indexed_request_after`: clock `max(previous clock + 1, departure)` and the
existing busy-block update. With no request it advances one round and retains the
block. The block is a history accumulator, not a promise of service. This is a
proof-side observation of the supported blocking model, not a second scheduler.
All new relations and correspondence witnesses are in `Prop`.

## Exact hypotheses and mathematical statement

Write `prepare_P` for `cfg_prepare (cfg_local_program p) (cfg_local_model p)`,
`I` for supplied invariant evidence, and `G` for the supplied flow graph. Let
`s0` and `sn` be architectural/core pairs. Let `u0 = lr_service_initial Theta`
(the actual clock and envelope both denote zero), `un` be the final service state,
`L` be the round-label list and `O` the machine-observation list.

`cfg_resource_to_cfg` assumes exactly:

1. `0 <= Theta` and `0 < rho`.
2. `machine_coherent_resource prepare_P Theta rho departure (fst s0) (snd s0)
   (round_core_model_request_size (cfg_local_model p)) delivered`.
3. `cfg_resource_trace p rho departure s0 u0 L O sn un`.
4. `cfg_local_check p I = true`.
5. `cfg_flow_binding_ok p I (lr_label_delay Theta rho amount) G project dimensions = true`.
6. `cfg_normalized_gamma (cfg_local_entry p) s0`.

It supplies a target annotation `j`, its value `a`, a flow vector `x`, a graph
charge `C`, and lists of requests `R` and service events `E`, such that:

- The **same** `s0, L, O, sn, un` form a coherent LR observed execution.
- `R,E` form a coherent LR request trace between those same endpoints.
- Request IDs are `seq (round_core_next_request (snd s0)) (length R)`.
- `cfg_timing_path p I (entry_reference I) L j` holds.
- `I[j] = a` and `sn` belongs to the normalized concretization of `a`.
- `flow_prefix G (project j) x C` holds.
- With `d = Theta + amount/rho`,

  \[
  T_{LR}(\tau)=\operatorname{clock}(u_n)
  \leq \operatorname{localRoundChargeSum}(d,L)\leq C.
  \]

`flow_prefix` constructs `C` by adding the costs of successive graph edges. Thus
this is elapsed execution time bounded by accumulated checked graph charges.
A terminal-state hypothesis is not needed for this finite-prefix result. Initial
machine reachability is not assumed: admitted entry concretization suffices;
actual initialized programs are a special case.

`cfg_resource_to_flow` also exposes the **existing** count/flow interface directly:
any incoming flow prefix and zero-residual coverage yield an outgoing flow prefix,
final clock/envelope coverage, and the existing per-edge visit upper estimate.
It reuses `cfg_lr_trace_flow`; it does not derive traversal capacities from
invariant convergence.

## Resource assumptions, without hiding correspondence

The existing `machine_coherent_resource` says:

- Every indexed delivered amount stays between zero and that request's size.
- FIFO: while an older request is incomplete, a younger request has no delivery.
- At each emitted request on a prefix coherent with the resource's departures,
  the **computed owning busy-period prefix** satisfies pending LR service.
- Full delivery implies an actual departure no later than the observation time.
- Departures for one ID are unique up to rational equality.
- Such departures are no earlier than the actual arrival clock.

It does not assume a CFG edge, graph charge, final WCET, or the desired refinement.
The prefix quantification is not circular: induction first proves the previous
raw prefix coherent, then instantiates the contract for its next emitted request.
The stronger historical `machine_path_resource` implies this contract through
`machine_path_resource_implies_coherent`.

`indexed_contract_departure_step` derives the LR step for **any recorded departure**,
using the already proved all-departures bound and the actual cumulative delivered
service. It does not substitute an unrelated synthetic service curve. The proof
also covers zero request sizes permitted by the existing contract; it does not
silently add a positive-size assumption.

`machine_resource_request_origin` preserves ID, stored owner, and size, replacing
only the legacy arrival with the actual external clock. The emitted owner field
is preserved as data. Busy-period ownership is calculated from the arrival
history by the existing partition lemmas; it is not inferred from a graph label
or equated with that stored field. `cfg_service_request_identity`, publication
counter preservation, and the existing history lemmas establish request order.
The idle/miss label, service event, successor and request all arise from the same
successful `cfg_prepare`. Unknown cache outcomes remain separate preparations.

## Why this is cumulative timing, not a response penalty

`lr_residual_zero_step` bounds the actual clock **and envelope** by a calculated
origin. The actual clock may lag that origin, so an individual response can exceed
`Theta + amount/rho`. The proof never asserts otherwise. `cfg_observed_service_labels`
identifies the event list of this execution; `lr_zero_run_contains` and
`lr_label_charge_sum_exact` establish the cumulative inequality. Structural
projection reuses `cfg_lr_count_projection` with an auxiliary local clock solely
to apply the existing normalized path theorem. That auxiliary clock is not used
as the LR elapsed time.

## Consumer compatibility and boundaries

`cfg_resource_finite_maximal_bound` takes the unchanged
`cfg_lr_check_finite input Theta rho certificate = Some B`, admitted initial
registers/flags, the explicit coherent resource contract, an initialized raw
resource trace, and absence of a raw single-round successor at its endpoint.
It concludes `cfg_finished_at` for the declared source exit and `clock(un) <= B`.

The adapter derives coherent observations and maximality, then applies
`cfg_coherent_finite_maximal_bound` unchanged. Thus capacity checking and exact LP
checking remain the existing proofs; no producer or optimizer correctness premise
is introduced. `CfgLRFinite.v` is unchanged. Maximality is an explicit premise,
not a new assertion of resource availability or a new constructive termination
result. Resource completion/progress is still supplied by the established pending
contract theorems. This task does not extend the raw-resource adapter to the memory
profile, source-byte frontend, asynchronous requests, or arbitrary entry histories.
The existing separate results for those interfaces remain as before.

## Proof dependencies and validation

See `audit/2026-11-23/lr-refinement/dependencies.tsv`, `GAP.md`, `validation.json`
and `acceptance/report.json` for exact sources, assumptions and commands.
The semantic refinement theorems are closed under the global logical context.
The finite-consumer corollary inherits only the existing approved primitive-array
and Uint63 assumptions, checked against its predecessor's assumption set.

The normal build discovers the new `.v` files automatically. The acceptance audit
includes every new theorem and regression. New dependency gates keep the generic
indexed theorem independent of the machine/checker and keep the CFG adapter
independent of arbiters, integrality and producer inference. Extraction roots and
all existing proof sources are preserved; the new witnesses are proof-only.
