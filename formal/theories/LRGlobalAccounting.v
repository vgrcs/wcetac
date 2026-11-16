(* SPDX-License-Identifier: BSD-3-Clause
   Restrict one client's complete-stream indexed accounting/FIFO laws to a computed
   busy-period segment. No per-certificate accounting witness is trusted. *)
From Stdlib Require Import List Arith Lia QArith Sorting.Sorted.
From WcetProof Require Import LRUnitService LRPendingEvents LRPendingOwnership.
Import ListNotations.
Local Open Scope Q_scope.
Definition indexed_global_accounting (size:nat->Q) (delivered:nat->Q->Q) :=
 forall id time, 0 <= delivered id time <= size id.
Definition indexed_global_fifo (size:nat->Q) (delivered:nat->Q->Q) :=
 forall older younger time, (older<younger)%nat -> delivered older time < size older ->
 delivered younger time == 0.
Lemma indexed_order_cut before id after :
 StronglySorted Nat.lt (before++id::after) -> forall younger,In younger after -> (id<younger)%nat.
Proof.
 induction before as [|first rest IH]; intro Hsorted.
 - inversion Hsorted; subst. now apply Forall_forall.
 - inversion Hsorted; subst. apply IH; assumption.
Qed.
Theorem indexed_global_owner_accounting size delivered ids :
 indexed_global_accounting size delivered -> unit_accounting size delivered ids.
Proof. intros H id time Hin; apply H. Qed.
Theorem indexed_global_owner_fifo size delivered ids :
 indexed_global_fifo size delivered -> StronglySorted Nat.lt ids -> unit_fifo size delivered ids.
Proof.
 intros Hglobal Hsorted before id after time Heq Hpending younger Hin.
 apply Hglobal with (older:=id); [subst ids; eapply indexed_order_cut; eauto|exact Hpending].
Qed.
Lemma indexed_sequence_order start count : StronglySorted Nat.lt (seq start count).
Proof.
 revert start; induction count; intro start; simpl; constructor; [apply IHcount|].
 apply Forall_forall; intros id Hin; apply in_seq in Hin; lia.
Qed.
Lemma indexed_sorted_prefix left right :
 StronglySorted Nat.lt (left++right) -> StronglySorted Nat.lt left.
Proof.
 induction left; intro H; [constructor|]. inversion H; subst. constructor.
 - apply IHleft; assumption.
 - apply Forall_forall; intros id Hin. match goal with Hf:Forall _ (left++right) |- _ =>
   apply Forall_forall with (x:=id) in Hf; [exact Hf|apply in_or_app; auto] end.
Qed.
Lemma indexed_sorted_segment left middle right :
 StronglySorted Nat.lt (left++middle++right) -> StronglySorted Nat.lt middle.
Proof.
 induction left; intro H; [apply indexed_sorted_prefix with (right:=right); exact H|].
 inversion H; subst; apply IHleft; assumption.
Qed.
Theorem pending_period_segment rho requests period :
 In period (lr_pending_partition rho requests) ->
 exists before after,requests=before++lr_pending_period_requests period++after.
Proof.
 intro Hin; apply in_split in Hin as [before [after Hpartition]].
 exists (concat(map lr_pending_period_requests before)),(concat(map lr_pending_period_requests after)).
 rewrite <-(lr_pending_partition_exact rho requests),Hpartition,map_app,concat_app.
 simpl; reflexivity.
Qed.
Theorem pending_period_index_order rho requests period start :
 map lr_pending_id requests=seq start (length requests) ->
 In period (lr_pending_partition rho requests) ->
 StronglySorted Nat.lt (map lr_pending_id (lr_pending_period_requests period)).
Proof.
 intros Hids Hin. destruct (pending_period_segment _ _ _ Hin) as [before [after Hsplit]].
 pose proof (indexed_sequence_order start (length requests)) as Hsorted.
 rewrite <-Hids,Hsplit,!map_app in Hsorted.
 eapply indexed_sorted_segment; exact Hsorted.
Qed.
Theorem pending_period_global_accounting rho requests period start size delivered :
 map lr_pending_id requests=seq start (length requests) ->
 In period (lr_pending_partition rho requests) ->
 indexed_global_accounting size delivered -> indexed_global_fifo size delivered ->
 unit_accounting size delivered (map lr_pending_id (lr_pending_period_requests period)) /\
 unit_fifo size delivered (map lr_pending_id (lr_pending_period_requests period)).
Proof.
 intros Hids Hin Ha Hfifo; split.
 - apply indexed_global_owner_accounting; exact Ha.
 - apply indexed_global_owner_fifo; [exact Hfifo|eapply pending_period_index_order; eauto].
Qed.
Print Assumptions pending_period_global_accounting.

Lemma indexed_append_fresh requests request start :
 map lr_pending_id requests=seq start (length requests) ->
 lr_pending_id request=(start+length requests)%nat ->
 map lr_pending_id (requests++[request])=seq start (length(requests++[request])).
Proof.
 intros Hids Hfresh. rewrite map_app,Hids,length_app. cbn [length map].
 rewrite seq_app; cbn [seq]; now rewrite Hfresh.
Qed.
