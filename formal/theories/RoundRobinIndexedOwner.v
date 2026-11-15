(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Transport owner service to stable original request indices. *)
From Stdlib Require Import List Arith Lia QArith Lqa.
From WcetProof Require Import LRUnitService LRDiscreteService RoundRobinResource
  RoundRobinOwnerService RoundRobinHistoryUnits RoundRobinUnitAccounting
  RoundRobinObservedFIFO RoundRobinRequestCredits.
Import ListNotations.
Local Open Scope Q_scope.

Lemma owner_transport_service {A B} (first : A -> Q -> Q) (second : B -> Q -> Q) xs ys t :
  Forall2 (fun x y => forall time, first x time == second y time) xs ys ->
  unit_service first xs t == unit_service second ys t.
Proof. intros H. induction H; simpl; [reflexivity|]. rewrite H,IHForall2; reflexivity. Qed.

Theorem owner_transport_contract {A B} (sa : A -> Q) (sb : B -> Q)
    (da : A -> Q -> Q) (db : B -> Q -> Q) xs ys theta rho base :
  Forall2 (fun x y => sa x == sb y /\ forall t, da x t == db y t) xs ys ->
  lr_cycle_owner_service sb db theta rho base ys ->
  lr_cycle_owner_service sa da theta rho base xs.
Proof.
  intros Hrel Hservice cycle Hcycle [x [Hin Hpending]].
  assert (Hmember : exists y, In y ys /\ sa x == sb y /\ forall t, da x t == db y t).
  { clear Hservice. induction Hrel; [contradiction|].
    destruct Hin as [<-|Hin].
    - exists y; split; [left; reflexivity|exact H].
    - destruct (IHHrel Hin) as [q [Hq Hmatch]]. exists q; split; [right; exact Hq|exact Hmatch]. }
  destruct Hmember as [y [Hy [Hsize Hcredit]]].
  rewrite Hsize,Hcredit in Hpending.
  specialize (Hservice cycle Hcycle ltac:(exists y; auto)).
  assert (Heq : unit_service da xs (inject_Z (cycle+1)) == unit_service db ys (inject_Z (cycle+1))).
  { apply owner_transport_service. clear -Hrel.
    induction Hrel; [constructor|]. constructor; [tauto|exact IHHrel]. }
  rewrite Heq. exact Hservice.
Qed.

Local Open Scope nat_scope.
Definition rr_owner_groups (groups : list (list nat)) ids := map (fun id => nth id groups []) ids.

Theorem rr_indexed_owner_correspondence stream others clock target order n groups final finishes ids :
  rr_observed_fifo (map stream (seq 0 n)) others clock target order = Some (groups,final) ->
  rr_grouped_observations clock (map stream (seq 0 n)) finishes groups ->
  Forall (fun id => id < n) ids ->
  Forall2 (fun id units =>
    rr_qnat (snd (stream id)) == rr_qnat (length units) /\
    forall time, rr_request_credit stream others clock target order id time == rr_group_credit units time)
    ids (rr_owner_groups groups ids).
Proof.
  intros Hrun Hobs Hids. induction Hids as [|id ids Hlt Hids IH]; [constructor|].
  unfold rr_owner_groups in *; simpl. constructor; [|exact IH].
  destruct (rr_grouped_index _ _ _ _ id (stream id) Hobs (rr_prefix_at stream n id Hlt))
    as [units [finish [Hnth [_ [Hlen _]]]]].
  assert (E : nth id groups [] = units) by (eapply nth_error_nth; exact Hnth).
  rewrite E. split; [rewrite Hlen; reflexivity|].
  intros time. unfold rr_request_credit.
  rewrite (rr_request_units_prefix stream others clock target order n groups final id Hlt Hrun), Hnth.
  reflexivity.
Qed.

Theorem rr_indexed_owner_service stream others clock target order n groups final finishes ids theta rho base :
  rr_observed_fifo (map stream (seq 0 n)) others clock target order = Some (groups,final) ->
  rr_grouped_observations clock (map stream (seq 0 n)) finishes groups ->
  Forall (fun id => id < n) ids ->
  lr_cycle_owner_service (fun _ : nat => 1%Q) rr_completed_unit theta rho base
    (concat (rr_owner_groups groups ids)) ->
  lr_cycle_owner_service (fun id => rr_qnat (snd (stream id)))
    (rr_request_credit stream others clock target order) theta rho base ids.
Proof.
  intros Hrun Hobs Hids Hservice.
  eapply owner_transport_contract.
  - eapply rr_indexed_owner_correspondence; eauto.
  - apply rr_group_owner_service; exact Hservice.
Qed.
Print Assumptions owner_transport_contract.
Print Assumptions rr_indexed_owner_correspondence.
Print Assumptions rr_indexed_owner_service.
