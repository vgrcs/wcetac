(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Service of the actual completion segment of any maximal unit owner. *)
From Stdlib Require Import List Arith ZArith Lia QArith Lqa.
From WcetProof Require Import LRHistory LRIntervalDemand LRCycleBusy LRCycleConverse LRDiscreteService
  RoundRobinResource RoundRobinFIFO RoundRobinOwnerService RoundRobinOwnerArrival
  RoundRobinComposition RoundRobinPartitionExecution RoundRobinPartitionEncoding
  RoundRobinObservationSelection.
Import ListNotations.
Local Open Scope nat_scope.
Definition rr_in_interval (lo hi : Z) arrival :=
  Qle_bool (inject_Z lo) (rr_qnat arrival) && Qle_bool (rr_qnat arrival) (inject_Z hi).
Lemma rr_interval_unit_history lo hi source :
  lr_requests_between (inject_Z lo) (inject_Z hi) (map rr_unit_history_request source) =
    map rr_unit_history_request (filter (rr_in_interval lo hi) source).
Proof.
  induction source as [|a rest IH]; [reflexivity|].
  unfold lr_requests_between, lr_requests_from in *.
  cbn [map filter rr_unit_history_request lr_request_arrival].
  unfold rr_in_interval. destruct (Qle_bool (inject_Z lo) (rr_qnat a)) eqn:El;
    destruct (Qle_bool (rr_qnat a) (inject_Z hi)) eqn:Eh; simpl;
    try rewrite El; try rewrite Eh; rewrite IH; reflexivity.
Qed.
Lemma rr_covered_flat_length population blocks grouped :
  Forall2 (rr_block_covered population) blocks grouped ->
  length (concat (map rr_block_arrivals blocks)) = length (concat grouped).
Proof.
  intros H. induction H; simpl; [reflexivity|]. rewrite !length_app.
  destruct H as [Hlength _]. lia.
Qed.
Lemma rr_covered_split population before block after grouped :
  Forall2 (rr_block_covered population) (before++block::after) grouped ->
  exists earlier selected later,
    grouped = earlier++selected::later /\
    Forall2 (rr_block_covered population) before earlier /\
    rr_block_covered population block selected /\
    Forall2 (rr_block_covered population) after later.
Proof.
  revert grouped. induction before as [|b before IH]; intros grouped H.
  - inversion H; subst. exists [],y,l'; split; [reflexivity|]. split; [constructor|]. split; assumption.
  - inversion H; subst.
    destruct (IH _ H4) as [earlier [selected [later [E [Hbefore [Hblock Hafter]]]]]].
    exists (y::earlier),selected,later. split; [simpl; rewrite E; reflexivity|].
    split; [constructor; assumption|auto].
Qed.

Theorem rr_finite_maximal_owner_service source others target order finishes final lo hi :
  NoDup order -> In target order ->
  lr_history_arrival_ordered (map rr_unit_history_request source) ->
  rr_fifo (map (fun a => (a,1)) source) others 0 target order = Some (finishes,final) ->
  lr_cycle_maximal (1/rr_qnat (length order)) (map rr_unit_history_request source) lo hi ->
  lr_cycle_owner_service (fun _ : nat => 1%Q) rr_completed_unit
    (rr_qnat (length order-1)) (1/rr_qnat (length order)) lo
    (rr_zip_selected (rr_in_interval lo hi) source finishes).
Proof.
  intros Hnd Hin Ho Hrun Hmax.
  assert (HN : (1 <= rr_qnat (length order))%Q).
  { change (rr_qnat 1 <= rr_qnat (length order))%Q. apply rr_qnat_le.
    destruct order; simpl in *; [contradiction|lia]. }
  assert (Hr : (0 < 1/rr_qnat (length order))%Q) by (apply Qlt_shift_div_l; lra).
  assert (Hrate : (1/rr_qnat (length order) <= 1)%Q) by (apply Qle_shift_div_r; lra).
  assert (Hp : lr_history_positive (map rr_unit_history_request source)).
  { apply Forall_forall; intros r H. apply in_map_iff in H as [a [<- H]]. vm_compute; easy. }
  assert (Hi : lr_integer_arrivals (map rr_unit_history_request source)).
  { intros r H. apply in_map_iff in H as [a [<- H]]. exists (Z.of_nat a); reflexivity. }
  assert (Hs : forall r, In r (map rr_unit_history_request source) -> (1 <= lr_request_size r)%Q).
  { intros r H. apply in_map_iff in H as [a [<- H]]. apply Qle_refl. }
  destruct (rr_computed_unit_partition_encoding (1/rr_qnat (length order)) source)
    as [blocks [Eblocks [_ _]]].
  destruct (rr_computed_partition_execution _ blocks others target order Hnd Hin Hp Eblocks)
    as [grouped [endorder [Hex [Hcovered Hperm]]]].
  rewrite (rr_unit_encoded_requests _ _ _ Eblocks), Hrun in Hex.
  inversion Hex; subst finishes endorder.
  destruct (maximal_cycle_is_computed _ _ lo hi Hr Hrate Hp Ho Hi Hs Hmax)
    as [before [p [after [Epart [Hbase [Hend Howner]]]]]].
  assert (Hpin : In p (map rr_block_history blocks)).
  { rewrite <- Eblocks,Epart. apply in_or_app; right; left; reflexivity. }
  apply in_map_iff in Hpin as [block [Ep Hblock]]. subst p.
  destruct (in_split block blocks Hblock) as [bb [ba Eb]].
  assert (Hsource : source = concat (map rr_block_arrivals blocks)).
  { apply rr_unit_history_list_injective. eapply rr_partition_preserves_request_sequence; exact Eblocks. }
  assert (Hfilter : filter (rr_in_interval lo hi) source = rr_block_arrivals block).
  { rewrite rr_interval_unit_history in Howner. apply rr_unit_history_list_injective; exact Howner. }
  assert (Ebase : Z.of_nat (rr_block_base block) = lo).
  { change (inject_Z (Z.of_nat (rr_block_base block)) == inject_Z lo)%Q in Hbase.
    assert (H1 : (Z.of_nat (rr_block_base block) <= lo)%Z) by (rewrite Zle_Qle,Hbase; apply Qle_refl).
    assert (H2 : (lo <= Z.of_nat (rr_block_base block))%Z) by (rewrite Zle_Qle,Hbase; apply Qle_refl). lia. }
  rewrite Eb in Hcovered,Hsource.
  destruct (rr_covered_split _ _ _ _ _ Hcovered)
    as [earlier [selected [later [Eg [Hbefore [[Hlength [_ Hservice]] Hafter]]]]]].
  rewrite map_app,concat_app in Hsource. cbn [map concat] in Hsource.
  rewrite Eg,concat_app. cbn [concat].
  rewrite Hsource.
  rewrite (rr_selected_component (rr_in_interval lo hi)
    (concat (map rr_block_arrivals bb)) (rr_block_arrivals block) (concat (map rr_block_arrivals ba))
    (concat earlier) selected (concat later)).
  - rewrite <- Ebase; exact Hservice.
  - eapply rr_covered_flat_length; exact Hbefore.
  - lia.
  - eapply rr_covered_flat_length; exact Hafter.
  - rewrite <- Hsource; exact Hfilter.
Qed.
Print Assumptions rr_finite_maximal_owner_service.
