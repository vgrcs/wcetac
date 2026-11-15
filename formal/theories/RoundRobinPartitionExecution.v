(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Computed busy-period gaps discharge consecutive owner entry clocks. *)
From Stdlib Require Import List Sorting.Permutation Arith ZArith Lia QArith Lqa.
From WcetProof Require Import LRService LRHistory LRPartitionSeparation
  RoundRobinResource RoundRobinFIFO RoundRobinOwnerService RoundRobinOwnerArrival RoundRobinComposition.
Import ListNotations.
Local Open Scope Q_scope.
Definition rr_block_history block := LRHistoryPeriod (rr_qnat (rr_block_base block))
  (map rr_unit_history_request (rr_block_arrivals block)).
Lemma rr_history_units_work arrivals :
  lr_history_work (map rr_unit_history_request arrivals) == rr_qnat (length arrivals).
Proof.
  induction arrivals; simpl; [reflexivity|]. rewrite IHarrivals.
  change (1 + rr_qnat (length arrivals) == rr_qnat (1+length arrivals)).
  rewrite rr_qnat_add; reflexivity.
Qed.
Lemma rr_block_virtual_end population block :
  (0 < population)%nat ->
  lr_busy_end (1/rr_qnat population) (lr_period_block (rr_block_history block)) ==
    rr_qnat (rr_block_base block + population * length (rr_block_arrivals block)).
Proof.
  intros Hp. unfold lr_busy_end, lr_period_block, rr_block_history; simpl.
  rewrite rr_history_units_work, rr_qnat_add, rr_qnat_mul.
  assert (HN : 0 < rr_qnat population).
  { change (rr_qnat 0 < rr_qnat population). unfold rr_qnat.
    rewrite <- Zlt_Qlt. apply Nat2Z.inj_lt; exact Hp. }
  field; lra.
Qed.

Lemma rr_encoded_blocks_ready population blocks :
  (0 < population)%nat ->
  Forall (lr_virtual_busy_period (1/rr_qnat population)) (map rr_block_history blocks) ->
  period_chain (1/rr_qnat population) (map rr_block_history blocks) ->
  forall clock, (forall block rest, blocks = block::rest -> (clock <= rr_block_base block)%nat) ->
    rr_blocks_ready population clock blocks.
Proof.
  intros Hp. induction blocks as [|block rest IH]; intros Hv Hchain clock Hclock; [exact I|].
  inversion Hv as [|p ps Hvirtual Hrest]; subst.
  destruct Hchain as [Hgaps Hchain]. split.
  - apply (Hclock block rest eq_refl).
  - split.
    + apply computed_unit_owner_arrivals; [exact Hp|exact Hvirtual].
    + apply IH; try assumption. intros next tail E.
      assert (Hnext : In (rr_block_history next) (map rr_block_history rest)).
      { rewrite E; simpl; auto. }
      apply Forall_forall with (x:=rr_block_history next) in Hgaps; [|exact Hnext].
      unfold period_before in Hgaps. rewrite (rr_block_virtual_end population block Hp) in Hgaps.
      change (rr_qnat (rr_block_base block + population * length (rr_block_arrivals block)) <
        rr_qnat (rr_block_base next)) in Hgaps.
      unfold rr_qnat in Hgaps. rewrite <- Zlt_Qlt in Hgaps. apply Nat2Z.inj_lt in Hgaps. lia.
Qed.

Theorem rr_computed_partition_ready population requests blocks :
  (0 < population)%nat -> lr_history_positive requests ->
  lr_history_partition (1/rr_qnat population) requests = map rr_block_history blocks ->
  rr_blocks_ready population 0 blocks.
Proof.
  intros Hp Hpositive E.
  pose proof (lr_history_partition_virtual (1/rr_qnat population) requests) as Hv.
  assert (Hr : 0 < 1/rr_qnat population).
  { assert (HN : 0 < rr_qnat population).
    { change (rr_qnat 0 < rr_qnat population). unfold rr_qnat.
      rewrite <- Zlt_Qlt. apply Nat2Z.inj_lt; exact Hp. }
    unfold Qdiv. apply Qmult_lt_0_compat; [lra|apply Qinv_lt_0_compat; exact HN]. }
  pose proof (computed_partition_separated (1/rr_qnat population) requests Hr Hpositive) as Hchain.
  rewrite E in Hv,Hchain.
  apply rr_encoded_blocks_ready; try assumption. intros; lia.
Qed.

Theorem rr_computed_partition_execution requests blocks others target order :
  NoDup order -> In target order -> lr_history_positive requests ->
  lr_history_partition (1/rr_qnat (length order)) requests = map rr_block_history blocks ->
  exists grouped final,
    rr_fifo (rr_blocks_requests blocks) others 0 target order = Some (concat grouped,final) /\
    Forall2 (rr_block_covered (length order)) blocks grouped /\ Permutation order final.
Proof.
  intros Hnd Hin Hp E. apply rr_consecutive_owner_execution; try assumption; [reflexivity|].
  apply rr_computed_partition_ready with (requests:=requests); try assumption.
  pose proof (rr_rank_bound _ _ Hin). lia.
Qed.
Print Assumptions rr_computed_partition_ready.
Print Assumptions rr_computed_partition_execution.

Lemma rr_blocks_history_flatten blocks :
  concat (map lr_period_requests (map rr_block_history blocks)) =
  map rr_unit_history_request (concat (map rr_block_arrivals blocks)).
Proof.
  induction blocks; simpl; [reflexivity|]. rewrite map_app, IHblocks; reflexivity.
Qed.
Theorem rr_partition_preserves_request_sequence population requests blocks :
  lr_history_partition (1/rr_qnat population) requests = map rr_block_history blocks ->
  requests = map rr_unit_history_request (concat (map rr_block_arrivals blocks)).
Proof.
  intros E. rewrite <- (lr_history_partition_exact (1/rr_qnat population) requests), E.
  apply rr_blocks_history_flatten.
Qed.
Print Assumptions rr_partition_preserves_request_sequence.
