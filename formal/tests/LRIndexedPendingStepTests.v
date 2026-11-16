(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List QArith Qminmax Lqa.
From WcetProof Require Import LRArithmetic LRService LRCompletion LRUnitService LRSemantics
 LRIndexedPendingStep MachineLRPending.
Import ListNotations.
Local Open Scope Q_scope.
Definition pending_test_delivery (_:nat) time := if Qlt_le_dec time 1 then 0 else 1.
Definition pending_test_departure (id:nat) finish := id=7%nat /\ finish==1.
Lemma pending_test_contract : indexed_pending_contract 1 1 (lr_service_initial 1)
 [] 7 [] (fun _=>1) pending_test_delivery pending_test_departure.
Proof.
 constructor.
 - lra.
 - lra.
 - apply lr_service_initial_work_nonnegative.
 - lra.
 - vm_compute; reflexivity.
 - intros id time Hin. unfold pending_test_delivery. destruct (Qlt_le_dec time 1); split; lra.
 - intros before id after time Heq Hpending younger Hin.
   destruct before as [|b rest].
   + inversion Heq; subst; contradiction.
   + simpl in Heq. inversion Heq. destruct rest; discriminate.
 - change (lr_pending_service 1 1 {|lr_busy_base:=0;lr_busy_work:=1|}
     (unit_service pending_test_delivery [7%nat])).
   intros time Hbase Hpending. cbn [unit_service lr_busy_base lr_busy_work] in *.
   unfold pending_test_delivery in *; destruct (Qlt_le_dec time 1); [|lra].
   assert (Hcurve: Qmax 0 (1*(time-0-1))==0) by (apply Q.max_l; lra).
   rewrite Hcurve; lra.
 - intros time Hfull; unfold pending_test_delivery in Hfull.
   destruct (Qlt_le_dec time 1); [lra|]. exists 1; split; [split; reflexivity|assumption].
 - intros first second [_ Hf] [_ Hs]; lra.
 - intros finish [_ H]; cbn; lra.
Qed.
Example indexed_pending_derives_departure : exists finish,
 pending_test_departure 7 finish /\ 0 <= finish /\ finish <= 2 /\
 lr_service_step 1 1 (LRServiceRequest 1) (lr_service_initial 1)
 (indexed_request_after 1 (lr_service_initial 1) 1 finish).
Proof. exact (indexed_contract_completes _ _ _ _ _ _ _ _ _ pending_test_contract). Qed.
Example indexed_delivery_cannot_omit_departures :
 ~ (forall time, pending_test_delivery 7 time == 1 -> exists finish, False /\ finish <= time).
Proof. intro H; destruct (H 1 ltac:(vm_compute; reflexivity)) as [finish [Hfalse _]]; exact Hfalse. Qed.
Example duplicate_payloads_keep_distinct_request_ids :
 (fun _ : nat=>1%Q) 7%nat=(fun _ : nat=>1%Q) 8%nat /\ 7%nat<>8%nat.
Proof. split; [reflexivity|discriminate]. Qed.
Print Assumptions pending_test_contract.
Print Assumptions indexed_pending_derives_departure.
