(* SPDX-License-Identifier: BSD-3-Clause
   Rational, identity-indexed delivered service to an actual LR request step.
   Owner-prefix/work correspondence is explicit. This does not identify the
   discrete-cycle stream contract with a rational-time service contract. *)
From Stdlib Require Import List QArith Qminmax Lqa.
From WcetProof Require Import LRArithmetic LRService LRCompletion LRUnitService
 LRSemantics LRStreamRecurrence ServiceInterfaces.
Import ListNotations.
Local Open Scope Q_scope.

Theorem indexed_pending_request_step theta rho state earlier (selected:nat) later
 (size:nat->Q) (delivered:nat->Q->Q) (departure:nat->Q->Prop) :
 0 <= theta -> 0 < rho -> lr_service_work_nonnegative state -> 0 <= size selected ->
 lr_busy_work (lr_busy_extend rho (lr_service_block state) (lr_service_clock state) (size selected)) ==
 unit_work size (earlier++[selected]) ->
 unit_accounting size delivered (earlier++selected::later) ->
 unit_fifo size delivered (earlier++selected::later) ->
 lr_pending_service theta rho
 (lr_busy_extend rho (lr_service_block state) (lr_service_clock state) (size selected))
 (unit_service delivered (earlier++selected::later)) ->
 (forall time, delivered selected time == size selected ->
   exists finish,departure selected finish /\ finish <= time) ->
 (forall first second, departure selected first -> departure selected second -> first == second) ->
 (forall finish,departure selected finish -> lr_service_clock state <= finish) ->
 exists finish,
 departure selected finish /\ lr_service_clock state <= finish /\
 finish <= lr_finish theta rho (lr_service_clock state) (lr_service_envelope theta rho state) (size selected) /\
 lr_service_step theta rho (LRServiceRequest(size selected)) state
 {| lr_service_clock := Qmax (lr_service_clock state+1) finish;
    lr_service_block := lr_busy_extend rho (lr_service_block state) (lr_service_clock state) (size selected) |}.
Proof.
 intros Htheta Hr Hstate Hsize Hwork Ha Hfifo Hservice Hdeliver Hunique Hcausal.
 assert (Hnonneg: 0 <= lr_busy_work (lr_busy_extend rho (lr_service_block state) (lr_service_clock state) (size selected))).
 { apply lr_busy_extend_nonnegative; assumption. }
 assert (Hprefix: 0 <= unit_work size (earlier++[selected])) by (rewrite <-Hwork; exact Hnonneg).
 destruct (unit_lr_recurrence size delivered earlier selected later theta rho
 (lr_service_block state) (lr_service_clock state) departure
 Htheta Hr Hprefix Ha Hfifo Hwork Hservice Hdeliver) as [finish [Hdep Hbound]].
 exists finish. split; [exact Hdep|]. split; [apply Hcausal; exact Hdep|]. split; [exact Hbound|].
 eapply lr_service_request_step with (finish:=finish) (lastFinish:=finish)
 (served:=unit_service delivered (earlier++selected::later)); try eassumption; try apply Qle_refl.
 - eapply lr_pending_service_completed_horizon; [exact Hr|exact Hnonneg| |exact Hservice].
   rewrite lr_busy_extend_deadline; exact Hbound.
 - intros time Hthreshold. rewrite Hwork in Hthreshold.
   pose proof (unit_prefix_threshold size delivered earlier selected later time Ha Hfifo Hthreshold) as Hfull.
   destruct (Hdeliver time Hfull) as [other [Hother Htime]].
   pose proof (Hunique finish other Hdep Hother); lra.
Qed.
Print Assumptions indexed_pending_request_step.

Record indexed_pending_contract theta rho state earlier (selected:nat) later
 (size:nat->Q) (delivered:nat->Q->Q) (departure:nat->Q->Prop) : Prop := {
 indexed_latency_valid : 0 <= theta;
 indexed_rate_valid : 0 < rho;
 indexed_previous_work : lr_service_work_nonnegative state;
 indexed_selected_size : 0 <= size selected;
 indexed_owner_prefix :
  lr_busy_work (lr_busy_extend rho (lr_service_block state) (lr_service_clock state) (size selected)) ==
  unit_work size (earlier++[selected]);
 indexed_owner_accounting : unit_accounting size delivered (earlier++selected::later);
 indexed_owner_fifo : unit_fifo size delivered (earlier++selected::later);
 indexed_owner_service : lr_pending_service theta rho
  (lr_busy_extend rho (lr_service_block state) (lr_service_clock state) (size selected))
  (unit_service delivered (earlier++selected::later));
 indexed_delivery_departure : forall time, delivered selected time == size selected ->
  exists finish,departure selected finish /\ finish <= time;
 indexed_departure_unique : forall first second, departure selected first -> departure selected second -> first == second;
 indexed_departure_causal : forall finish, departure selected finish -> lr_service_clock state <= finish
}.
Definition indexed_request_after rho state amount finish :=
 {| lr_service_clock := Qmax (lr_service_clock state+1) finish;
    lr_service_block := lr_busy_extend rho (lr_service_block state) (lr_service_clock state) amount |}.
Theorem indexed_contract_completes theta rho state earlier selected later size delivered departure :
 indexed_pending_contract theta rho state earlier selected later size delivered departure ->
 exists finish, departure selected finish /\ lr_service_clock state <= finish /\
 finish <= lr_finish theta rho (lr_service_clock state) (lr_service_envelope theta rho state) (size selected) /\
 lr_service_step theta rho (LRServiceRequest(size selected)) state
 (indexed_request_after rho state (size selected) finish).
Proof. intro H; destruct H; eapply indexed_pending_request_step; eauto. Qed.
Print Assumptions indexed_contract_completes.

Theorem indexed_contract_all_departures_bounded theta rho state earlier selected later size delivered departure finish :
 indexed_pending_contract theta rho state earlier selected later size delivered departure ->
 departure selected finish ->
 finish <= lr_finish theta rho (lr_service_clock state) (lr_service_envelope theta rho state) (size selected).
Proof.
 intros Hcontract Hfinish.
 destruct (indexed_contract_completes _ _ _ _ _ _ _ _ _ Hcontract) as [witness [Hw [_ [Hb _]]]].
 destruct Hcontract as [Ht Hr Hstate Hsize Hwork Ha Hfifo Hservice Hdelivery Hunique Hcausal].
 pose proof (Hunique finish witness Hfinish Hw); lra.
Qed.
Print Assumptions indexed_contract_all_departures_bounded.
