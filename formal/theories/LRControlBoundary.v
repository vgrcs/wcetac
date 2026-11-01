(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Control retirement synchronization and restart. All elapsed control rounds
   precede this bookkeeping operation and must be accounted for separately.
   Discarding task ownership does not undo a cache access or reset LR history.
   The following run starts with the retained actual service state. *)
From Stdlib Require Import List Arith Lia QArith.
From WcetProof Require Import LRSemantics LRFetchSemantics LRFetchSnapshots
  LRControlSnapshots PipelineControlTasks CacheLRU LRFetchLRU.
Import ListNotations.

Section TaskOwnership.
Context {MustCache History : Type}.

(* The selected driver's completion phase distinguishes a newly completed
   selected task from a WB slot whose previous retirement was synchronized. *)
Definition lr_control_tasks_agree selected
    (slots : list (control_task MustCache History)) (snapshots : @lr_snapshot_state nat MustCache) :=
  forall i, lr_snapshot_saved snapshots i = control_owned_lookup selected i slots.

Theorem lr_control_task_flush_agrees selected slots snapshots :
  lr_control_tasks_agree selected slots snapshots ->
  lr_control_tasks_agree selected (control_flush selected slots)
    (lr_control_discard selected snapshots).
Proof.
  intros Hagree i. destruct (Nat.eq_dec i selected) as [->|Hother].
  - rewrite lr_control_discard_selected, control_flush_selected_owned_lookup. apply Hagree.
  - rewrite lr_control_discard_other, control_flush_other_owned_lookup by assumption. reflexivity.
Qed.

Lemma lr_control_snapshot_lookup_skip selected prefix suffix :
  Forall (fun task : control_task MustCache History => control_task_occurrence task <> Some selected) prefix ->
  control_snapshot_lookup selected (prefix ++ suffix) = control_snapshot_lookup selected suffix.
Proof.
  intros H. induction H; simpl; [reflexivity|].
  destruct x; simpl in *; try assumption.
  - destruct (occurrence =? selected) eqn:Heq; [apply Nat.eqb_eq in Heq; subst; contradiction|assumption].
  - destruct (occurrence =? selected) eqn:Heq; [apply Nat.eqb_eq in Heq; subst; contradiction|assumption].
Qed.

Theorem lr_control_unique_snapshot selected (task : control_task MustCache History) slots :
  control_unique_layout selected task slots ->
  control_owned_lookup selected selected slots = Some (control_task_snapshot task).
Proof.
  intros [prefix [suffix [-> [Howner [Hprefix Hsuffix]]]]].
  rewrite control_owned_selected_lookup, lr_control_snapshot_lookup_skip by assumption.
  simpl. rewrite Howner, Nat.eqb_refl. reflexivity.
Qed.

Theorem lr_control_driver_tasks_agree advance_metadata currentCache selected slots rounds final snapshots :
  control_driver advance_metadata currentCache selected slots rounds final ->
  lr_control_tasks_agree selected slots snapshots ->
  lr_control_tasks_agree selected final snapshots.
Proof.
  intros Hrun Hagree i.
  rewrite (control_driver_owned_lookup advance_metadata currentCache selected slots rounds final Hrun i).
  apply Hagree.
Qed.
End TaskOwnership.

Section ControlBoundary.
Context {Address ConcreteCache MustCache : Type}.
Variable cache_contains : MustCache -> ConcreteCache -> Prop.
Variable concrete_hit : ConcreteCache -> Address -> bool.
Variable must_hit : MustCache -> Address -> bool.
Variable concrete_access : ConcreteCache -> Address -> ConcreteCache.
Variable must_access : MustCache -> Address -> MustCache.
Variable must_join : MustCache -> MustCache -> MustCache.

Definition lr_control_cache_agrees (snapshots : @lr_snapshot_state nat MustCache)
    (shadow : @lr_fetch_shadow_state MustCache) :=
  lr_snapshot_cache snapshots = lr_fetch_shadow_cache shadow.

Definition lr_control_boundary charge selected snapshots shadow :=
  match lr_snapshot_step Nat.eq_dec must_access must_join (LRSnapshotControl selected)
    (lr_control_discard selected snapshots) with
  | None => None
  | Some (event,final) => Some (final,
      lr_fetch_shadow_step must_hit must_access must_join charge event shadow)
  end.

Theorem lr_control_boundary_result charge selected snapshots shadow final after :
  lr_control_boundary charge selected snapshots shadow = Some (final,after) ->
  exists saved,
    lr_snapshot_saved snapshots selected = Some saved /\
    lr_snapshot_cache final = must_join (lr_snapshot_cache snapshots) saved /\
    lr_snapshot_table_empty final /\
    after = {| lr_fetch_shadow_cache := must_join (lr_fetch_shadow_cache shadow) saved;
               lr_fetch_upper_clock := lr_fetch_upper_clock shadow |}.
Proof.
  unfold lr_control_boundary.
  destruct (lr_snapshot_step Nat.eq_dec must_access must_join (LRSnapshotControl selected)
    (lr_control_discard selected snapshots)) as [[event last]|] eqn:Hstep; [|discriminate].
  intros H. inversion H; subst.
  destruct (lr_control_discard_retire_result must_access must_join _ _ _ _ Hstep)
    as [saved [Hsaved [Hevent [Hcache Hempty]]]]. subst event.
  exists saved. repeat split; assumption || reflexivity.
Qed.

Theorem lr_control_boundary_cache_agrees charge selected snapshots shadow final after :
  lr_control_cache_agrees snapshots shadow ->
  lr_control_boundary charge selected snapshots shadow = Some (final,after) ->
  lr_control_cache_agrees final after /\
  lr_fetch_upper_clock after = lr_fetch_upper_clock shadow /\
  lr_snapshot_table_empty final.
Proof.
  intros Hagree Hstep.
  destruct (lr_control_boundary_result _ _ _ _ _ _ Hstep)
    as [saved [Hsaved [Hcache [Hempty ->]]]].
  unfold lr_control_cache_agrees in *. simpl. repeat split; try assumption; congruence.
Qed.

Hypothesis control_join_contains : forall must concrete extra,
  cache_contains must concrete -> cache_contains (must_join must extra) concrete.

(* There is no hidden zero-time execution of a branch here: only the join
   after its already accounted retirement. The whole service record, not
   merely its current clock, is the same before and after this boundary. *)
Theorem lr_control_boundary_sound theta rho charge selected snapshots shadow final after concrete :
  lr_control_boundary charge selected snapshots shadow = Some (final,after) ->
  lr_fetch_covers cache_contains theta rho shadow concrete ->
  lr_fetch_covers cache_contains theta rho after concrete.
Proof.
  intros Hstep [Hcache [Hclock Henvelope]].
  destruct (lr_control_boundary_result _ _ _ _ _ _ Hstep)
    as [saved [Hsaved [Hfinal [Hempty ->]]]].
  unfold lr_fetch_covers; simpl. split; [apply control_join_contains, Hcache|].
  split; assumption.
Qed.

Theorem lr_control_boundary_admitted theta rho charge selected snapshots shadow saved concrete :
  lr_snapshot_saved snapshots selected = Some saved ->
  lr_control_cache_agrees snapshots shadow ->
  lr_fetch_covers cache_contains theta rho shadow concrete ->
  exists final after,
    lr_control_boundary charge selected snapshots shadow = Some (final,after) /\
    lr_snapshot_table_empty final /\ lr_control_cache_agrees final after /\
    lr_fetch_upper_clock after = lr_fetch_upper_clock shadow /\
    lr_fetch_covers cache_contains theta rho after concrete.
Proof.
  intros Hsaved Hagree Hcovers.
  destruct (lr_control_discard_retire must_access must_join selected snapshots saved Hsaved)
    as [final [Hstep [Hcache Hempty]]].
  eexists final, _. assert (Hboundary : lr_control_boundary charge selected snapshots shadow =
      Some (final,lr_fetch_shadow_step must_hit must_access must_join charge (LRFetchControl saved) shadow)).
  { unfold lr_control_boundary. rewrite Hstep. reflexivity. }
  split; [exact Hboundary|].
  destruct (lr_control_boundary_cache_agrees _ _ _ _ _ _ Hagree Hboundary)
    as [Hagree' [Hclock Hempty']].
  split; [exact Hempty'|]. split; [exact Hagree'|]. split; [exact Hclock|].
  eapply lr_control_boundary_sound; eauto.
Qed.

Theorem lr_control_boundary_actual_step theta rho size charge selected snapshots shadow final after concrete :
  lr_control_boundary charge selected snapshots shadow = Some (final,after) ->
  exists saved, lr_snapshot_saved snapshots selected = Some saved /\
    lr_fetch_step concrete_hit concrete_access theta rho size
      (LRFetchControl saved) concrete concrete.
Proof.
  intros Hstep. destruct (lr_control_boundary_result _ _ _ _ _ _ Hstep) as [saved [Hsaved _]].
  exists saved. split; [assumption|constructor].
Qed.

(* The driver supplies selected completion and ownership. Timing coverage is
   required at the END of its counted control rounds, before synchronization;
   it is not inferred here from the entry clock or the isolated stage rank. *)
Theorem lr_control_driver_retirement {History} advance_metadata theta rho charge
    selected slots stage saved target (history : History) rounds finalSlots
    snapshots shadow concrete :
  control_unique_layout selected (ControlPending stage selected saved target history) slots ->
  lr_control_tasks_agree selected slots snapshots ->
  control_driver advance_metadata (lr_snapshot_cache snapshots) selected
    (control_flush selected slots) rounds finalSlots ->
  lr_control_cache_agrees snapshots shadow ->
  lr_fetch_covers cache_contains theta rho shadow concrete ->
  exists final after,
    control_selected_done selected finalSlots = true /\
    lr_control_tasks_agree selected finalSlots (lr_control_discard selected snapshots) /\
    lr_control_boundary charge selected snapshots shadow = Some (final,after) /\
    lr_snapshot_table_empty final /\ lr_control_cache_agrees final after /\
    lr_fetch_upper_clock after = lr_fetch_upper_clock shadow /\
    lr_fetch_covers cache_contains theta rho after concrete.
Proof.
  intros Hunique Htasks Hdriver Hcache Hcovers.
  assert (Hsaved : lr_snapshot_saved snapshots selected = Some saved).
  { rewrite Htasks. exact (lr_control_unique_snapshot selected _ _ Hunique). }
  destruct (lr_control_boundary_admitted theta rho charge selected snapshots shadow saved concrete
    Hsaved Hcache Hcovers) as [final [after Hboundary]].
  exists final, after. split; [eapply control_driver_final_done; eauto|].
  split; [|exact Hboundary].
  eapply lr_control_driver_tasks_agree; [exact Hdriver|].
  apply lr_control_task_flush_agrees, Htasks.
Qed.

Hypothesis control_must_hit_sound : forall must concrete a,
  cache_contains must concrete -> must_hit must a = true -> concrete_hit concrete a = true.
Hypothesis control_access_contains : forall must concrete a,
  cache_contains must concrete -> cache_contains (must_access must a) (concrete_access concrete a).

Theorem lr_control_boundary_continuation theta rho size upperSize charge
    selected snapshots shadow final restarted events before after :
  (0 <= theta)%Q -> (0 < rho)%Q -> (1 <= charge)%Q ->
  (theta + upperSize/rho <= charge)%Q -> (size <= upperSize)%Q ->
  lr_control_boundary charge selected snapshots shadow = Some (final,restarted) ->
  lr_fetch_covers cache_contains theta rho shadow before ->
  lr_fetch_run concrete_hit concrete_access theta rho size events before after ->
  lr_fetch_covers cache_contains theta rho
    (lr_fetch_shadow_run must_hit must_access must_join charge events restarted) after.
Proof.
  intros Htheta Hrate Hcharge Hcapacity Hsize Hboundary Hcovers Hrun.
  eapply lr_fetch_run_sound; eauto.
  eapply lr_control_boundary_sound; eauto.
Qed.
End ControlBoundary.

Print Assumptions lr_control_boundary_admitted.
Print Assumptions lr_control_boundary_continuation.
Print Assumptions lr_control_task_flush_agrees.
Print Assumptions lr_control_driver_retirement.

Section ConcreteLRU.
Context {Address Value : Type}.
Variable address_eq_dec : forall x y : Address, {x=y}+{x<>y}.
Variable value_eq_dec : forall x y : Value, {x=y}+{x<>y}.
Variable capacity : nat.
Variable instruction : Address -> Value.
Local Notation access := (cache_must_access address_eq_dec capacity instruction).
Local Notation join := (cache_must_join value_eq_dec).

Corollary lr_lru_control_boundary_admitted theta rho charge selected snapshots shadow saved concrete :
  lr_snapshot_saved snapshots selected = Some saved ->
  lr_control_cache_agrees snapshots shadow -> lr_lru_covers theta rho shadow concrete ->
  exists final after,
    lr_control_boundary cache_hit access join charge selected snapshots shadow = Some (final,after) /\
    lr_snapshot_table_empty final /\ lr_control_cache_agrees final after /\
    lr_fetch_upper_clock after = lr_fetch_upper_clock shadow /\
    lr_lru_covers theta rho after concrete.
Proof.
  intros Hsaved Hcache Hcovers.
  eapply lr_control_boundary_admitted; eauto.
  intros a c extra H. apply cache_join_contains_left, H.
Qed.

Corollary lr_lru_control_boundary_continuation theta rho size upperSize charge
    selected snapshots shadow final restarted events before after :
  (0 <= theta)%Q -> (0 < rho)%Q -> (1 <= charge)%Q ->
  (theta + upperSize/rho <= charge)%Q -> (size <= upperSize)%Q ->
  lr_control_boundary cache_hit access join charge selected snapshots shadow = Some (final,restarted) ->
  lr_lru_covers theta rho shadow before ->
  lr_lru_run address_eq_dec capacity instruction theta rho size events before after ->
  lr_lru_covers theta rho
    (lr_lru_shadow_run address_eq_dec value_eq_dec capacity instruction charge events restarted) after.
Proof.
  intros Htheta Hrate Hcharge Hcapacity Hsize Hboundary Hcovers Hrun.
  eapply lr_control_boundary_continuation; eauto.
  - intros a c extra H. apply cache_join_contains_left, H.
  - exact cache_must_hit_sound.
  - exact (cache_must_access_contains address_eq_dec capacity instruction).
Qed.
End ConcreteLRU.
Print Assumptions lr_lru_control_boundary_admitted.
Print Assumptions lr_lru_control_boundary_continuation.
