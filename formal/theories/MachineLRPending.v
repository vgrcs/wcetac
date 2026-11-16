(* SPDX-License-Identifier: BSD-3-Clause
   Local completion for actual emitted fetches. The indexed contract's owner
   prefix/accounting/service premises remain explicit until history realization.
   Instruction/data-memory transitions are the unchanged preparation function. *)
From Stdlib Require Import List QArith.
From WcetProof Require Import MachineRoundCore LRPendingEvents LRSemantics LRArithmetic
 LRIndexedPendingStep MachineServiceEvents MachineLRExecution.
Import ListNotations.
Local Open Scope Q_scope.
Theorem machine_fetch_pending_completion theta rho service prepared request earlier later size delivered departure :
 machine_service_request (lr_service_clock service) prepared=Some request ->
 size(lr_pending_id request)=lr_pending_size request ->
 indexed_pending_contract theta rho service earlier (lr_pending_id request) later size delivered departure ->
 exists finish, departure (lr_pending_id request) finish /\
 lr_service_clock service <= finish /\
 finish <= lr_finish theta rho (lr_service_clock service) (lr_service_envelope theta rho service) (lr_pending_size request) /\
 lr_service_step theta rho (machine_service_event prepared) service
 (indexed_request_after rho service (lr_pending_size request) finish).
Proof.
 intros Hrequest Hsize Hcontract.
 destruct (indexed_contract_completes _ _ _ _ _ _ _ _ _ Hcontract) as [finish [Hd [Hc [Hb Hstep]]]].
 rewrite Hsize in Hb,Hstep.
 assert (Hevent: machine_service_event prepared=LRServiceRequest(lr_pending_size request)).
 { unfold machine_service_request in Hrequest; unfold machine_service_event.
   destruct (machine_round_prepared_request prepared); [|discriminate].
   inversion Hrequest; reflexivity. }
 exists finish; repeat split; try assumption. now rewrite Hevent.
Qed.

Section PreparedExecution.
Context {Architecture:Type}.
Variable prepare : Architecture -> machine_round_core -> machine_round_result (Architecture * machine_round_prepared).
Theorem machine_pending_preparation_realized theta rho state core service next prepared request earlier later size delivered departure :
 prepare state core=RoundCoreSuccess(next,prepared) ->
 machine_service_request (lr_service_clock service) prepared=Some request ->
 size(lr_pending_id request)=lr_pending_size request ->
 indexed_pending_contract theta rho service earlier (lr_pending_id request) later size delivered departure ->
 exists finish,
 departure (lr_pending_id request) finish /\
 finish <= lr_finish theta rho (lr_service_clock service) (lr_service_envelope theta rho service) (lr_pending_size request) /\
 machine_lr_trace prepare theta rho state core service [request] [machine_service_event prepared]
 next (machine_round_prepared_after prepared) (indexed_request_after rho service (lr_pending_size request) finish).
Proof.
 intros Hp Hrequest Hsize Hcontract.
 destruct (machine_fetch_pending_completion _ _ _ _ _ _ _ _ _ _ Hrequest Hsize Hcontract)
 as [finish [Hd [Hcausal [Hb Hstep]]]].
 exists finish; split; [exact Hd|]; split; [exact Hb|].
 assert (Hrequests: [request]=emitted_requests (lr_service_clock service) prepared++[]).
 { unfold emitted_requests; rewrite Hrequest; reflexivity. }
 rewrite Hrequests. econstructor; [exact Hp|exact Hstep|constructor].
Qed.
End PreparedExecution.
Print Assumptions machine_fetch_pending_completion.
Print Assumptions machine_pending_preparation_realized.
