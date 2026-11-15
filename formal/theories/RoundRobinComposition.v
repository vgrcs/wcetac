(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Compose consecutive owner executions without resetting clock or arbiter. *)
From Stdlib Require Import List Sorting.Permutation Arith Lia QArith.
From WcetProof Require Import RoundRobinResource RoundRobinFIFO
  RoundRobinOwnerService LRDiscreteService.
Import ListNotations.
Local Open Scope nat_scope.

Fixpoint rr_after (clock : nat) (finishes : list nat) :=
  match finishes with [] => clock | finish::rest => rr_after finish rest end.

Lemma rr_fifo_append before after others clock target order first middle later final :
  rr_fifo before others clock target order = Some (first,middle) ->
  rr_fifo after others (rr_after clock first) target middle = Some (later,final) ->
  rr_fifo (before ++ after) others clock target order = Some (first ++ later,final).
Proof.
  revert clock order first middle. induction before as [|[arrival size] rest IH];
    intros clock order first middle Hfirst Hlater.
  - simpl in Hfirst; inversion Hfirst; subst; exact Hlater.
  - cbn [rr_fifo] in Hfirst. cbn [app rr_fifo].
    destruct (rr_serve _ _ _ _ _ _) as [[elapsed next]|] eqn:E; [|discriminate].
    destruct (rr_fifo rest others _ target next) as [[tail endorder]|] eqn:Er;
      [|discriminate]. inversion Hfirst; subst first middle.
    cbn [rr_after] in Hlater.
    rewrite (IH _ _ _ _ Er Hlater). reflexivity.
Qed.

Lemma rr_owner_after_bound population base finishes clock :
  clock <= base -> rr_owner_deadlines population base finishes ->
  rr_after clock finishes <= base + population * length finishes.
Proof.
  revert base clock. induction finishes as [|f rest IH]; intros base clock Hclock Hdead;
    [simpl; lia|]. destruct Hdead as [Hf Hrest].
  specialize (IH (base+population) f Hf Hrest). simpl in *; nia.
Qed.

Record rr_owner_block := RROwnerBlock {
  rr_block_base : nat;
  rr_block_ids : list nat;
  rr_block_arrivals : list nat
}.
Definition rr_block_requests block := map (fun a => (a,1)) (rr_block_arrivals block).
Definition rr_blocks_requests blocks := concat (map rr_block_requests blocks).
Fixpoint rr_blocks_ready population clock blocks : Prop :=
  match blocks with [] => True | block::rest =>
    clock <= rr_block_base block /\
    rr_owner_arrivals population (rr_block_base block) (rr_block_arrivals block) /\
    rr_blocks_ready population
      (rr_block_base block + population * length (rr_block_arrivals block)) rest end.
Lemma rr_blocks_ready_earlier population clock earlier blocks :
  earlier <= clock -> rr_blocks_ready population clock blocks ->
  rr_blocks_ready population earlier blocks.
Proof. intros He Hr. destruct blocks; simpl in *; [exact I|]. destruct Hr as [Hc Hrest]; split; [lia|exact Hrest]. Qed.

Definition rr_block_covered population block finishes :=
  length finishes = length (rr_block_arrivals block) /\
  rr_owner_deadlines population (rr_block_base block) finishes /\
  lr_cycle_owner_service (fun _ : nat => 1%Q) rr_completed_unit
    (rr_qnat (population-1)) (1/rr_qnat population)%Q
    (Z.of_nat (rr_block_base block)) finishes.

Theorem rr_consecutive_owner_execution population blocks others clock target order :
  NoDup order -> In target order -> length order = population ->
  rr_blocks_ready population clock blocks ->
  exists grouped final,
    rr_fifo (rr_blocks_requests blocks) others clock target order = Some (concat grouped,final) /\
    Forall2 (rr_block_covered population) blocks grouped /\ Permutation order final.
Proof.
  revert clock order. induction blocks as [|block rest IH]; intros clock order Hnd Hin Hpop Hready.
  - exists [],order; split; [reflexivity|]. split; [constructor|reflexivity].
  - destruct Hready as [Hclock [Harrivals Hremaining]].
    destruct (rr_unit_owner_execution (rr_block_arrivals block) population (rr_block_base block)
      others clock target order Hnd Hin Hpop Hclock Harrivals)
      as [finishes [middle [Hrun [Hdead [Hperm Hlen]]]]].
    assert (Hgeneric : lr_cycle_owner_service (fun _ : nat => 1%Q) rr_completed_unit
      (rr_qnat (population-1)) (1/rr_qnat population)%Q (Z.of_nat (rr_block_base block)) finishes).
    { destruct (rr_unit_owner_generic_contract (rr_block_arrivals block) (rr_block_base block)
        others clock target order Hnd Hin Hclock ltac:(rewrite Hpop; exact Harrivals))
        as [fs [mid [He Hcontract]]].
      rewrite Hrun in He; inversion He; subst fs mid. rewrite Hpop in Hcontract; exact Hcontract. }
    assert (Hnextclock : rr_after clock finishes <=
      rr_block_base block + population * length (rr_block_arrivals block)).
    { rewrite <- Hlen. apply rr_owner_after_bound; assumption. }
    assert (Hmidnd : NoDup middle) by (eapply Permutation_NoDup; eauto).
    assert (Hmidin : In target middle) by (eapply Permutation_in; eauto).
    assert (Hmidpop : length middle = population).
    { pose proof (Permutation_length Hperm); lia. }
    destruct (IH (rr_after clock finishes) middle Hmidnd Hmidin Hmidpop
      (rr_blocks_ready_earlier population _ _ rest Hnextclock Hremaining))
      as [grouped [final [Hlater [Hcover Hfinal]]]].
    exists (finishes::grouped),final. split.
    + change (rr_fifo (rr_block_requests block ++ rr_blocks_requests rest)
        others clock target order = Some (finishes ++ concat grouped,final)).
      eapply rr_fifo_append; [exact Hrun|exact Hlater].
    + split.
      * constructor; [unfold rr_block_covered; auto|exact Hcover].
      * eapply Permutation_trans; eauto.
Qed.
Print Assumptions rr_fifo_append.
Print Assumptions rr_consecutive_owner_execution.
