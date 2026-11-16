(* SPDX-License-Identifier: BSD-3-Clause
   Existing CFG executions embed in the common service timing interface.
   Architectural/count/LP semantics and local certificate formats are unchanged. *)
From Stdlib Require Import QArith List.
From WcetProof Require Import ServiceTiming LocalServiceInterface LocalRoundTiming
 CfgLocalTiming MemoryPipelineTiming.
Local Open Scope Q_scope.
Theorem cfg_local_service_trace program parameters delay before clock labels events after finish :
 cfg_completed_trace program parameters delay before clock labels events after finish ->
 service_timed_trace local_service_timing delay clock (local_round_charge_sum delay labels) finish.
Proof. intro H; apply local_service_trace_adapter; eapply cfg_completed_trace_clock; exact H. Qed.
Theorem memory_local_service_trace program parameters delay before clock labels events after finish :
 memory_completed_trace program parameters delay before clock labels events after finish ->
 service_timed_trace local_service_timing delay clock (local_round_charge_sum delay labels) finish.
Proof. intro H; apply local_service_trace_adapter; eapply memory_completed_trace_clock; exact H. Qed.
Theorem cfg_local_service_bound program parameters delay before clock labels events after finish bound :
 0 <= delay ->
 cfg_completed_trace program parameters delay before clock labels events after finish ->
 local_round_charge_sum delay labels <= bound -> finish-clock <= bound.
Proof.
 intros Hd Ht Hb. eapply (service_timing_bound local_service_timing_laws);
 [exact Hd|eapply cfg_local_service_trace; exact Ht|exact Hb].
Qed.
Theorem memory_local_service_bound program parameters delay before clock labels events after finish bound :
 0 <= delay ->
 memory_completed_trace program parameters delay before clock labels events after finish ->
 local_round_charge_sum delay labels <= bound -> finish-clock <= bound.
Proof.
 intros Hd Ht Hb. eapply (service_timing_bound local_service_timing_laws);
 [exact Hd|eapply memory_local_service_trace; exact Ht|exact Hb].
Qed.
Print Assumptions cfg_local_service_bound.
Print Assumptions memory_local_service_bound.
