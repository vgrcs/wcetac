(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Stable identity attribution for operational unit completions. *)
From Stdlib Require Import List Arith Lia QArith Lqa.
From WcetProof Require Import LRUnitService LRDiscreteService
  RoundRobinResource RoundRobinFIFO RoundRobinOwnerService.
Import ListNotations.
Local Open Scope Q_scope.

Fixpoint rr_lookup_finish (identity : nat) (events : list (nat*nat)) : option nat :=
  match events with [] => None | (id,finish)::rest =>
    if Nat.eqb identity id then Some finish else rr_lookup_finish identity rest end.
Definition rr_identity_credit events identity time :=
  match rr_lookup_finish identity events with
  | None => 0 | Some finish => rr_completed_unit finish time end.

Lemma rr_lookup_finish_member events id finish :
  NoDup (map fst events) -> In (id,finish) events ->
  rr_lookup_finish id events = Some finish.
Proof.
  induction events as [|[head f] rest IH]; simpl; intros Hnd Hin; [contradiction|].
  inversion Hnd as [|x xs Hnot Htail]; subst.
  destruct Hin as [E|Hin].
  - inversion E; subst. rewrite Nat.eqb_refl; reflexivity.
  - destruct (Nat.eqb id head) eqn:E.
    + apply Nat.eqb_eq in E; subst. exfalso; apply Hnot.
      apply in_map_iff. exists (head,finish); auto.
    + apply IH; assumption.
Qed.

Lemma rr_identity_service_sum events part time :
  (forall id finish, In (id,finish) part -> rr_lookup_finish id events = Some finish) ->
  unit_service (rr_identity_credit events) (map fst part) time ==
    unit_service rr_completed_unit (map snd part) time.
Proof.
  induction part as [|[id finish] rest IH]; intros H; simpl; [reflexivity|].
  unfold rr_identity_credit at 1. rewrite (H id finish (or_introl eq_refl)).
  rewrite IH; [reflexivity|]. intros q f Hin. apply H; right; exact Hin.
Qed.
Lemma rr_combine_projections (ids finishes : list nat) :
  length ids = length finishes ->
  map fst (combine ids finishes) = ids /\ map snd (combine ids finishes) = finishes.
Proof.
  revert finishes. induction ids; intros finishes E; destruct finishes; simpl in *;
    try discriminate; [auto|]. destruct (IHids finishes ltac:(lia)) as [H1 H2].
  rewrite H1,H2; auto.
Qed.

Theorem rr_owner_contract_stable_ids ids finishes theta rho base :
  NoDup ids -> length ids = length finishes ->
  lr_cycle_owner_service (fun _ : nat => 1) rr_completed_unit theta rho base finishes ->
  lr_cycle_owner_service (fun _ : nat => 1)
    (rr_identity_credit (combine ids finishes)) theta rho base ids.
Proof.
  intros Hnd Hlen Howner cycle Hcycle [id [Hin Hp]].
  destruct (rr_combine_projections ids finishes Hlen) as [Hids Hfinishes].
  assert (Hndevents : NoDup (map fst (combine ids finishes))) by (rewrite Hids; exact Hnd).
  assert (Hinmap : In id (map fst (combine ids finishes))) by (rewrite Hids; exact Hin).
  apply in_map_iff in Hinmap as [[q finish] [E Hpair]]; simpl in E; subst q.
  pose proof (rr_lookup_finish_member _ _ _ Hndevents Hpair) as Hlookup.
  unfold rr_identity_credit in Hp. rewrite Hlookup in Hp.
  specialize (Howner cycle Hcycle).
  assert (Hfinish : In finish finishes).
  { rewrite <- Hfinishes. apply in_map_iff. exists (id,finish); auto. }
  specialize (Howner ltac:(exists finish; auto)).
  pose proof (rr_identity_service_sum (combine ids finishes) (combine ids finishes)
    (inject_Z (cycle+1)) ltac:(intros q f Hq; apply rr_lookup_finish_member; assumption)) as Esum.
  rewrite Hids,Hfinishes in Esum. rewrite Esum. exact Howner.
Qed.

Theorem rr_unit_owner_identified_contract ids arrivals base others clock target order :
  NoDup ids -> length ids = length arrivals ->
  NoDup order -> In target order -> (clock <= base)%nat ->
  rr_owner_arrivals (length order) base arrivals ->
  exists finishes final,
    rr_fifo (map (fun a => (a,1%nat)) arrivals) others clock target order = Some (finishes,final) /\
    lr_cycle_owner_service (fun _ : nat => 1)
      (rr_identity_credit (combine ids finishes))
      (rr_qnat (length order-1)) (1/rr_qnat (length order)) (Z.of_nat base) ids.
Proof.
  intros Hids Hlength Hnd Hin Hclock Harrivals.
  destruct (rr_unit_owner_execution arrivals (length order) base others clock target order
    Hnd Hin eq_refl Hclock Harrivals) as [finishes [final [Hrun [Hdead [Hperm Hlen]]]]].
  destruct (rr_unit_owner_generic_contract arrivals base others clock target order
    Hnd Hin Hclock Harrivals) as [fs [last [Hsame Hcontract]]].
  rewrite Hrun in Hsame; inversion Hsame; subst fs last.
  exists finishes,final; split; [exact Hrun|].
  apply rr_owner_contract_stable_ids; [exact Hids|lia|exact Hcontract].
Qed.
Print Assumptions rr_owner_contract_stable_ids.
Print Assumptions rr_unit_owner_identified_contract.

From WcetProof Require Import LRHistory RoundRobinOwnerArrival.
Theorem rr_partition_unit_owner_contract requests before after ids arrivals base
    others clock target order :
  NoDup ids -> length ids = length arrivals ->
  NoDup order -> In target order -> (clock <= base)%nat ->
  lr_history_partition (1/rr_qnat (length order)) requests =
    before ++ LRHistoryPeriod (rr_qnat base) (map rr_unit_history_request arrivals) :: after ->
  exists finishes final,
    rr_fifo (map (fun a => (a,1%nat)) arrivals) others clock target order = Some (finishes,final) /\
    lr_cycle_owner_service (fun _ : nat => 1)
      (rr_identity_credit (combine ids finishes))
      (rr_qnat (length order-1)) (1/rr_qnat (length order)) (Z.of_nat base) ids.
Proof.
  intros Hids Hlen Hnd Hin Hclock E.
  apply rr_unit_owner_identified_contract; try assumption.
  apply computed_unit_owner_arrivals.
  - pose proof (rr_rank_bound _ _ Hin). lia.
  - pose proof (lr_history_partition_virtual (1/rr_qnat (length order)) requests) as Hv.
    apply Forall_forall with
      (x := LRHistoryPeriod (rr_qnat base) (map rr_unit_history_request arrivals)) in Hv.
    + exact Hv.
    + rewrite E. apply in_or_app; right; simpl; auto.
Qed.
Print Assumptions rr_partition_unit_owner_contract.
