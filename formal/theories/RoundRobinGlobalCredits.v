(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   One shared identity catalogue for all computed owner executions. *)
From Stdlib Require Import List Arith Lia QArith.
From WcetProof Require Import LRUnitService LRDiscreteService
  RoundRobinResource RoundRobinFIFO RoundRobinOwnerService RoundRobinOwnerIdentity
  RoundRobinComposition RoundRobinPartitionExecution.
Import ListNotations.
Local Open Scope Q_scope.

Fixpoint rr_all_events blocks grouped : list (nat*nat) :=
  match blocks,grouped with
  | block::rest,finishes::later => combine (rr_block_ids block) finishes ++ rr_all_events rest later
  | _,_ => [] end.

Lemma rr_all_events_ids population blocks grouped :
  Forall2 (rr_block_covered population) blocks grouped ->
  Forall (fun b => length (rr_block_ids b) = length (rr_block_arrivals b)) blocks ->
  map fst (rr_all_events blocks grouped) = concat (map rr_block_ids blocks).
Proof.
  intros Hcovered. induction Hcovered; intros Hsizes; [reflexivity|].
  inversion Hsizes as [|b bs Hids Htail]; subst. destruct H as [Hlen Hrest]. simpl.
  assert (Elen : length (rr_block_ids x) = length y) by lia.
  rewrite map_app, (proj1 (rr_combine_projections (rr_block_ids x) y Elen)), IHHcovered; auto.
Qed.
Lemma rr_all_events_contains blocks grouped block finishes id finish :
  In (block,finishes) (combine blocks grouped) ->
  In (id,finish) (combine (rr_block_ids block) finishes) ->
  In (id,finish) (rr_all_events blocks grouped).
Proof.
  revert grouped. induction blocks as [|b rest IH]; intros grouped Hpair Hentry;
    destruct grouped as [|fs later]; simpl in *; try contradiction.
  destruct Hpair as [E|Hin].
  - inversion E; subst. apply in_or_app; left; exact Hentry.
  - apply in_or_app; right; eapply IH; eauto.
Qed.
Lemma rr_covered_member population blocks grouped block finishes :
  Forall2 (rr_block_covered population) blocks grouped ->
  In (block,finishes) (combine blocks grouped) ->
  rr_block_covered population block finishes /\ In block blocks.
Proof.
  intros H; induction H; simpl; intros Hin; [contradiction|].
  destruct Hin as [E|Hin].
  - inversion E; subst; auto.
  - destruct (IHForall2 Hin) as [Hp Hb]; auto.
Qed.

Theorem rr_owner_contract_in_catalogue ids finishes events theta rho base :
  NoDup (map fst events) -> length ids = length finishes ->
  (forall id finish, In (id,finish) (combine ids finishes) -> In (id,finish) events) ->
  lr_cycle_owner_service (fun _ : nat => 1) rr_completed_unit theta rho base finishes ->
  lr_cycle_owner_service (fun _ : nat => 1) (rr_identity_credit events) theta rho base ids.
Proof.
  intros Hnd Hlen Hsubset Howner cycle Hcycle [id [Hin Hp]].
  destruct (rr_combine_projections ids finishes Hlen) as [Hids Hfinishes].
  assert (Hinmap : In id (map fst (combine ids finishes))) by (rewrite Hids; exact Hin).
  apply in_map_iff in Hinmap as [[q finish] [E Hpair]]; simpl in E; subst q.
  pose proof (rr_lookup_finish_member events id finish Hnd (Hsubset _ _ Hpair)) as Hlookup.
  unfold rr_identity_credit in Hp. rewrite Hlookup in Hp.
  assert (Hfinish : In finish finishes).
  { rewrite <- Hfinishes. apply in_map_iff. exists (id,finish); auto. }
  specialize (Howner cycle Hcycle ltac:(exists finish; auto)).
  pose proof (rr_identity_service_sum events (combine ids finishes) (inject_Z (cycle+1))
    ltac:(intros q f Hq; apply rr_lookup_finish_member; [exact Hnd|apply Hsubset; exact Hq])) as Esum.
  rewrite Hids,Hfinishes in Esum. rewrite Esum; exact Howner.
Qed.

Theorem rr_full_catalogue_contracts population blocks grouped :
  Forall2 (rr_block_covered population) blocks grouped ->
  Forall (fun b => length (rr_block_ids b) = length (rr_block_arrivals b)) blocks ->
  NoDup (concat (map rr_block_ids blocks)) ->
  forall block finishes, In (block,finishes) (combine blocks grouped) ->
    lr_cycle_owner_service (fun _ : nat => 1) (rr_identity_credit (rr_all_events blocks grouped))
      (rr_qnat (population-1)) (1/rr_qnat population) (Z.of_nat (rr_block_base block))
      (rr_block_ids block).
Proof.
  intros Hcovered Hsizes Hunique block finishes Hin.
  destruct (rr_covered_member _ _ _ _ _ Hcovered Hin) as [[Hlen [Hdead Howner]] Hblock].
  pose proof Hsizes as Hlocalsize.
  apply Forall_forall with (x:=block) in Hlocalsize; [|exact Hblock].
  apply rr_owner_contract_in_catalogue with (finishes:=finishes).
  - rewrite (rr_all_events_ids population blocks grouped Hcovered).
    + exact Hunique.
    + (* Recover the global length condition without consuming it. *)
      exact Hsizes.
  - lia.
  - intros id finish Hentry. eapply rr_all_events_contains; eauto.
  - exact Howner.
Qed.
Print Assumptions rr_full_catalogue_contracts.

From WcetProof Require Import LRHistory RoundRobinOwnerArrival.
Theorem rr_computed_full_owner_contract requests blocks others target order :
  NoDup order -> In target order -> lr_history_positive requests ->
  lr_history_partition (1/rr_qnat (length order)) requests = map rr_block_history blocks ->
  Forall (fun b => length (rr_block_ids b) = length (rr_block_arrivals b)) blocks ->
  NoDup (concat (map rr_block_ids blocks)) ->
  exists grouped final,
    rr_fifo (rr_blocks_requests blocks) others 0 target order = Some (concat grouped,final) /\
    Forall2 (rr_block_covered (length order)) blocks grouped /\
    forall block finishes, In (block,finishes) (combine blocks grouped) ->
      lr_cycle_owner_service (fun _ : nat => 1) (rr_identity_credit (rr_all_events blocks grouped))
        (rr_qnat (length order-1)) (1/rr_qnat (length order)) (Z.of_nat (rr_block_base block))
        (rr_block_ids block).
Proof.
  intros Hnd Hin Hp E Hsizes Hunique.
  destruct (rr_computed_partition_execution requests blocks others target order Hnd Hin Hp E)
    as [grouped [final [Hrun [Hcovered Hperm]]]].
  exists grouped,final; split; [exact Hrun|]. split; [exact Hcovered|].
  apply rr_full_catalogue_contracts; assumption.
Qed.
Print Assumptions rr_computed_full_owner_contract.
