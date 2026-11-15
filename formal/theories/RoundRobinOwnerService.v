(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Owner-only service for unit requests. No other owner's completions enter
   the counter. The entry clock premise is explicit, not an assumed bound
   on the selected owner's final completion. *)
From Stdlib Require Import List Sorting.Permutation Arith ZArith Lia QArith Qminmax Lqa.
From WcetProof Require Import RoundRobinResource RoundRobinFIFO.
Import ListNotations.
Local Open Scope nat_scope.

Fixpoint rr_owner_arrivals population base arrivals : Prop :=
  match arrivals with [] => True | a::rest => a <= base /\
    rr_owner_arrivals population (base+population) rest end.
Fixpoint rr_owner_deadlines population base finishes : Prop :=
  match finishes with [] => True | f::rest => f <= base+population /\
    rr_owner_deadlines population (base+population) rest end.
Fixpoint rr_owner_delivered finishes tick :=
  match finishes with [] => 0 | f::rest =>
    (if Nat.leb f tick then 1 else 0) + rr_owner_delivered rest tick end.
Definition rr_owner_pending finishes tick := exists f, In f finishes /\ tick < f.

Theorem rr_unit_owner_execution arrivals population base others clock target order :
  NoDup order -> In target order -> length order = population -> clock <= base ->
  rr_owner_arrivals population base arrivals ->
  exists finishes final,
    rr_fifo (map (fun a => (a,1)) arrivals) others clock target order = Some (finishes,final) /\
    rr_owner_deadlines population base finishes /\ Permutation order final /\
    length finishes = length arrivals.
Proof.
  revert base clock order. induction arrivals as [|arrival rest IH];
    intros base clock order Hnd Hin Hlength Hclock Harrivals.
  - exists [],order; simpl; repeat split; reflexivity.
  - destruct Harrivals as [Harrival Hrest].
    set (start := Nat.max clock arrival).
    set (ready := rr_idle (start-clock) others clock target order).
    assert (Hready : Permutation order ready) by apply rr_idle_population.
    assert (Hrnd : NoDup ready) by (eapply Permutation_NoDup; eauto).
    assert (Hrin : In target ready) by (eapply Permutation_in; eauto).
    destruct (rr_request_tight_completion others start target ready 1 Hrnd Hrin)
      as [elapsed [next [Hserve [Hbound Hnext]]]].
    assert (Hfinish : start+elapsed <= base+population).
    { pose proof (Permutation_length Hready). unfold start. lia. }
    assert (Hnextnd : NoDup next) by (eapply Permutation_NoDup; eauto).
    assert (Hnextin : In target next) by (eapply Permutation_in; eauto).
    assert (Hnextlen : length next = population).
    { pose proof (Permutation_length Hready). pose proof (Permutation_length Hnext). lia. }
    destruct (IH (base+population) (start+elapsed) next Hnextnd Hnextin Hnextlen Hfinish Hrest)
      as [finishes [final [Hrun [Hdead [Hperm Hlen]]]]].
    exists ((start+elapsed)::finishes),final. split.
    + cbn [map rr_fifo]. fold start ready. rewrite Hserve, Hrun; reflexivity.
    + split; [split; assumption|]. split; [eapply Permutation_trans; [exact Hready|];
        eapply Permutation_trans; eauto|simpl; lia].
Qed.

Lemma rr_pending_service_integer population base finishes tick :
  0 < population -> rr_owner_deadlines population base finishes ->
  rr_owner_pending finishes tick ->
  tick <= base + population * rr_owner_delivered finishes tick + population - 1.
Proof.
  revert base. induction finishes as [|finish rest IH]; intros base Hpop Hdead [f [Hin Hpending]];
    [contradiction|]. destruct Hdead as [Hhead Htail].
  simpl. destruct (Nat.leb finish tick) eqn:E.
  - apply Nat.leb_le in E. assert (Hrest : rr_owner_pending rest tick).
    { destruct Hin as [<-|Hin]; [lia|exists f; auto]. }
    specialize (IH (base+population) Hpop Htail Hrest). nia.
  - apply Nat.leb_gt in E. nia.
Qed.

Local Open Scope Q_scope.
Theorem rr_owned_service_from_deadlines population base finishes tick :
  (0 < population)%nat -> rr_owner_deadlines population base finishes ->
  rr_owner_pending finishes tick ->
  Qmax 0 ((1/rr_qnat population) *
    (rr_qnat tick - rr_qnat base - rr_qnat (population-1))) <=
    rr_qnat (rr_owner_delivered finishes tick).
Proof.
  intros Hpop Hdead Hpending.
  pose proof (rr_pending_service_integer population base finishes tick Hpop Hdead Hpending) as Hnat.
  replace (base + population * rr_owner_delivered finishes tick + population - 1)%nat
    with (base + population * rr_owner_delivered finishes tick + (population-1))%nat in Hnat by lia.
  apply rr_qnat_le in Hnat. rewrite !rr_qnat_add, rr_qnat_mul in Hnat.
  assert (HN : 0 < rr_qnat population).
  { change (rr_qnat 0 < rr_qnat population). unfold rr_qnat.
    rewrite <- Zlt_Qlt. apply Nat2Z.inj_lt; exact Hpop. }
  apply Q.max_lub.
  - apply (rr_qnat_le 0); lia.
  - assert (Hidentity : rr_qnat population * ((1/rr_qnat population)*
      (rr_qnat tick - rr_qnat base - rr_qnat (population-1))) ==
      rr_qnat tick - rr_qnat base - rr_qnat (population-1)) by (field; lra).
    nra.
Qed.

Theorem rr_unit_owner_pending_contract arrivals base others clock target order :
  NoDup order -> In target order -> (clock <= base)%nat ->
  rr_owner_arrivals (length order) base arrivals ->
  exists finishes final,
    rr_fifo (map (fun a => (a,1%nat)) arrivals) others clock target order = Some (finishes,final) /\
    forall tick, rr_owner_pending finishes tick ->
      Qmax 0 ((1/rr_qnat (length order)) *
        (rr_qnat tick - rr_qnat base - rr_qnat (length order-1))) <=
        rr_qnat (rr_owner_delivered finishes tick).
Proof.
  intros Hnd Hin Hclock Harrivals.
  destruct (rr_unit_owner_execution arrivals (length order) base others clock target order
    Hnd Hin eq_refl Hclock Harrivals) as [finishes [final [Hrun [Hdead [Hperm Hlen]]]]].
  exists finishes,final; split; [exact Hrun|]. intros tick Hpending.
  apply rr_owned_service_from_deadlines; [pose proof (rr_rank_bound _ _ Hin); lia|exact Hdead|exact Hpending].
Qed.
Print Assumptions rr_unit_owner_pending_contract.

From WcetProof Require Import LRUnitService LRDiscreteService.
Definition rr_completed_unit (finish : nat) (time : Q) : Q :=
  if Qle_bool (rr_qnat finish) time then 1 else 0.
Lemma rr_completion_test finish tick :
  Qle_bool (rr_qnat finish) (rr_qnat tick) = Nat.leb finish tick.
Proof.
  destruct (Qle_bool (rr_qnat finish) (rr_qnat tick)) eqn:E;
    destruct (Nat.leb finish tick) eqn:En; try reflexivity.
  - apply Qle_bool_iff in E. unfold rr_qnat in E. rewrite <- Zle_Qle in E.
    apply Nat.leb_gt in En. apply Nat2Z.inj_le in E. lia.
  - apply Nat.leb_le in En. assert (Qle_bool (rr_qnat finish) (rr_qnat tick) = true)
      by (apply Qle_bool_iff, rr_qnat_le; exact En). congruence.
Qed.
Lemma rr_owner_service_units finishes tick :
  unit_service rr_completed_unit finishes (rr_qnat tick) ==
    rr_qnat (rr_owner_delivered finishes tick).
Proof.
  induction finishes as [|f rest IH]; simpl; [reflexivity|].
  unfold rr_completed_unit at 1. rewrite rr_completion_test, IH, rr_qnat_add.
  destruct (Nat.leb f tick); reflexivity.
Qed.
Lemma rr_pending_unit_observation finishes tick :
  (exists f, In f finishes /\ rr_completed_unit f (rr_qnat tick) < 1) ->
  rr_owner_pending finishes tick.
Proof.
  intros [f [Hin Hless]]. unfold rr_completed_unit in Hless.
  rewrite rr_completion_test in Hless. destruct (Nat.leb f tick) eqn:E;
    [exfalso; lra|]. apply Nat.leb_gt in E. exists f; auto.
Qed.

Lemma rr_units_time_equiv finishes x y : x == y ->
  unit_service rr_completed_unit finishes x == unit_service rr_completed_unit finishes y.
Proof.
  intros E. induction finishes; simpl; [reflexivity|].
  rewrite IHfinishes. unfold rr_completed_unit. rewrite E; reflexivity.
Qed.

(* This is the existing generic owner-service interface, instantiated with
   the observed unit completions of the actual resource execution. *)
Theorem rr_unit_owner_generic_contract arrivals base others clock target order :
  NoDup order -> In target order -> (clock <= base)%nat ->
  rr_owner_arrivals (length order) base arrivals ->
  exists finishes final,
    rr_fifo (map (fun a => (a,1%nat)) arrivals) others clock target order = Some (finishes,final) /\
    lr_cycle_owner_service (fun _ : nat => 1) rr_completed_unit
      (rr_qnat (length order-1)) (1/rr_qnat (length order)) (Z.of_nat base) finishes.
Proof.
  intros Hnd Hin Hclock Harrivals.
  destruct (rr_unit_owner_pending_contract arrivals base others clock target order
    Hnd Hin Hclock Harrivals) as [finishes [final [Hrun Hservice]]].
  exists finishes,final; split; [exact Hrun|].
  intros cycle Hcycle Hpending.
  set (tick := Z.to_nat (cycle+1)).
  assert (Etick : rr_qnat tick == inject_Z (cycle+1)).
  { unfold rr_qnat, tick. rewrite Z2Nat.id; [reflexivity|lia]. }
  assert (Htime : rr_owner_pending finishes tick).
  { apply rr_pending_unit_observation.
    destruct Hpending as [f [Hf Hp]]. exists f; split; [exact Hf|].
    unfold rr_completed_unit in *. rewrite Etick; exact Hp. }
  specialize (Hservice tick Htime).
  rewrite <- rr_owner_service_units in Hservice.
  rewrite (rr_units_time_equiv finishes _ _ Etick) in Hservice. rewrite Etick in Hservice.
  assert (Ecurve : inject_Z (cycle-Z.of_nat base+1) ==
    inject_Z (cycle+1)-rr_qnat base).
  { replace (cycle-Z.of_nat base+1)%Z with ((cycle+1)+ -(Z.of_nat base))%Z by lia.
    rewrite inject_Z_plus, inject_Z_opp; reflexivity. }
  rewrite Ecurve. exact Hservice.
Qed.
Print Assumptions rr_unit_owner_generic_contract.

Local Open Scope nat_scope.
Lemma rr_owner_last_deadline population base finishes initial :
  initial <= base -> rr_owner_deadlines population base finishes ->
  last finishes initial <= base + population * length finishes.
Proof.
  revert base initial. induction finishes as [|f rest IH]; intros base initial Hi Hd;
    [simpl; lia|]. destruct Hd as [Hf Hr].
  destruct rest as [|g rest].
  - simpl; lia.
  - specialize (IH (base+population) initial ltac:(lia) Hr).
    simpl in IH |- *. nia.
Qed.

(* Older work is discharged by its operational deadline, not by assuming it
   disappears at the next owner's start. The gap is the virtual-period gap. *)
Theorem rr_old_owner_finished_before_next population base finishes initial nextbase :
  initial <= base -> rr_owner_deadlines population base finishes ->
  base + population * length finishes <= nextbase ->
  last finishes initial <= nextbase.
Proof.
  intros Hi Hd Hnext. pose proof (rr_owner_last_deadline _ _ _ _ Hi Hd). lia.
Qed.
Print Assumptions rr_old_owner_finished_before_next.
