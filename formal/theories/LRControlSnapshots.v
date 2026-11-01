(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Snapshot ownership at a selected-control boundary. Dropping a task removes
   its saved join operand, never the global cache effects of its issued access.
   The control retirement joins its own saved POST-access cache and leaves an
   empty ownership table. There is no clock, service state, or history reset.

   The oldest-live and fresh-serial premises belong to the surrounding task
   driver. This module does not assert that arbitrary serialized vectors meet
   them. Table equality is pointwise, avoiding functional extensionality. *)
From Stdlib Require Import List Arith Lia.
From WcetProof Require Import LRFetchSemantics LRFetchSnapshots.
Import ListNotations.

Section ControlSnapshots.
Context {Address MustCache : Type}.
Variable must_access : MustCache -> Address -> MustCache.
Variable must_join : MustCache -> MustCache -> MustCache.

Definition lr_control_discard selected (state : @lr_snapshot_state nat MustCache) :=
  {| lr_snapshot_cache := lr_snapshot_cache state;
     lr_snapshot_saved := fun i => if Nat.eq_dec i selected
       then lr_snapshot_saved state i else None |}.
Definition lr_snapshot_table_empty (state : @lr_snapshot_state nat MustCache) :=
  forall i, lr_snapshot_saved state i = None.
Definition lr_snapshot_oldest_live selected (state : @lr_snapshot_state nat MustCache) :=
  forall i cache, lr_snapshot_saved state i = Some cache -> selected <= i.
Definition lr_snapshot_below nextSerial (state : @lr_snapshot_state nat MustCache) :=
  forall i cache, lr_snapshot_saved state i = Some cache -> i < nextSerial.

Theorem lr_control_discard_cache selected state :
  lr_snapshot_cache (lr_control_discard selected state) = lr_snapshot_cache state.
Proof. reflexivity. Qed.
Theorem lr_control_discard_selected selected state :
  lr_snapshot_saved (lr_control_discard selected state) selected = lr_snapshot_saved state selected.
Proof. simpl. destruct (Nat.eq_dec selected selected); congruence. Qed.
Theorem lr_control_discard_other selected state i : i <> selected ->
  lr_snapshot_saved (lr_control_discard selected state) i = None.
Proof. intros H. simpl. destruct (Nat.eq_dec i selected); congruence. Qed.
Theorem lr_control_discard_only_younger selected state i cache :
  lr_snapshot_oldest_live selected state ->
  lr_snapshot_saved state i = Some cache ->
  lr_snapshot_saved (lr_control_discard selected state) i = None -> selected < i.
Proof.
  intros Hold Hsaved Hremoved. specialize (Hold i cache Hsaved).
  destruct (Nat.eq_dec i selected) as [->|Hneq]; [|lia].
  rewrite lr_control_discard_selected, Hsaved in Hremoved. discriminate.
Qed.
Theorem lr_control_discard_idempotent selected state :
  lr_snapshot_cache (lr_control_discard selected (lr_control_discard selected state)) =
    lr_snapshot_cache (lr_control_discard selected state) /\
  forall i, lr_snapshot_saved (lr_control_discard selected (lr_control_discard selected state)) i =
    lr_snapshot_saved (lr_control_discard selected state) i.
Proof. split; [reflexivity|]. intros i; simpl. destruct (Nat.eq_dec i selected); reflexivity. Qed.

(* This conclusion includes the actual existing snapshot-step computation;
   it does not replace that computation by a supplied cache-join result. *)
Theorem lr_control_discard_retire selected state snapshot :
  lr_snapshot_saved state selected = Some snapshot ->
  exists final,
    lr_snapshot_step Nat.eq_dec must_access must_join (LRSnapshotControl selected)
      (lr_control_discard selected state) = Some (LRFetchControl snapshot, final) /\
    lr_snapshot_cache final = must_join (lr_snapshot_cache state) snapshot /\
    lr_snapshot_table_empty final.
Proof.
  intros Hsaved. unfold lr_snapshot_step. rewrite lr_control_discard_selected, Hsaved.
  eexists. split; [reflexivity|]. split; [reflexivity|].
  intros i. simpl. unfold lr_snapshot_write. destruct (Nat.eq_dec i selected); reflexivity.
Qed.

Theorem lr_control_discard_retire_result selected state output final :
  lr_snapshot_step Nat.eq_dec must_access must_join (LRSnapshotControl selected)
    (lr_control_discard selected state) = Some (output,final) ->
  exists snapshot,
    lr_snapshot_saved state selected = Some snapshot /\
    output = LRFetchControl snapshot /\
    lr_snapshot_cache final = must_join (lr_snapshot_cache state) snapshot /\
    lr_snapshot_table_empty final.
Proof.
  unfold lr_snapshot_step. rewrite lr_control_discard_selected.
  destruct (lr_snapshot_saved state selected) as [snapshot|] eqn:Hsaved; [|discriminate].
  intros Hstep. inversion Hstep; subst. exists snapshot. repeat split; try reflexivity.
  intros i. simpl. unfold lr_snapshot_write. destruct (Nat.eq_dec i selected); reflexivity.
Qed.

Theorem lr_control_discard_missing selected state :
  lr_snapshot_saved state selected = None ->
  lr_snapshot_step Nat.eq_dec must_access must_join (LRSnapshotControl selected)
    (lr_control_discard selected state) = None.
Proof. intros Hsaved. unfold lr_snapshot_step. now rewrite lr_control_discard_selected, Hsaved. Qed.

Theorem lr_control_empty_no_retirement state : lr_snapshot_table_empty state ->
  forall i,
    lr_snapshot_step Nat.eq_dec must_access must_join (LRSnapshotRetire i) state = None /\
    lr_snapshot_step Nat.eq_dec must_access must_join (LRSnapshotControl i) state = None.
Proof. intros Hempty i. unfold lr_snapshot_step. rewrite Hempty. split; reflexivity. Qed.

Theorem lr_control_retirement_once selected state output final :
  lr_snapshot_step Nat.eq_dec must_access must_join (LRSnapshotControl selected)
    (lr_control_discard selected state) = Some (output,final) ->
  lr_snapshot_step Nat.eq_dec must_access must_join (LRSnapshotControl selected) final = None.
Proof.
  intros Hstep. destruct (lr_control_discard_retire_result _ _ _ _ Hstep)
    as [snapshot [_ [_ [_ Hempty]]]].
  exact (proj2 (lr_control_empty_no_retirement _ Hempty selected)).
Qed.

Theorem lr_control_empty_fresh_issue state : lr_snapshot_table_empty state ->
  forall nextSerial address, exists after,
    lr_snapshot_step Nat.eq_dec must_access must_join (LRSnapshotIssue nextSerial address) state =
      Some (LRFetch address,after) /\
    lr_snapshot_cache after = must_access (lr_snapshot_cache state) address /\
    lr_snapshot_saved after nextSerial = Some (must_access (lr_snapshot_cache state) address) /\
    (forall i, i <> nextSerial -> lr_snapshot_saved after i = None).
Proof.
  intros Hempty nextSerial address. unfold lr_snapshot_step. rewrite Hempty.
  eexists. split; [reflexivity|]. split; [reflexivity|]. split.
  - apply lr_snapshot_write_same.
  - intros i Hneq. simpl. rewrite lr_snapshot_write_other by exact Hneq. apply Hempty.
Qed.

Theorem lr_snapshot_below_fresh nextSerial state : lr_snapshot_below nextSerial state ->
  lr_snapshot_saved state nextSerial = None.
Proof.
  intros Hbelow. destruct (lr_snapshot_saved state nextSerial) as [cache|] eqn:Hsaved; [|reflexivity].
  specialize (Hbelow _ _ Hsaved). lia.
Qed.

Theorem lr_control_restart selected nextSerial state snapshot address :
  lr_snapshot_saved state selected = Some snapshot ->
  lr_snapshot_below nextSerial state ->
  exists retired restarted,
    selected < nextSerial /\
    lr_snapshot_step Nat.eq_dec must_access must_join (LRSnapshotControl selected)
      (lr_control_discard selected state) = Some (LRFetchControl snapshot,retired) /\
    lr_snapshot_table_empty retired /\
    lr_snapshot_step Nat.eq_dec must_access must_join (LRSnapshotIssue nextSerial address) retired =
      Some (LRFetch address,restarted) /\
    lr_snapshot_cache restarted = must_access (must_join (lr_snapshot_cache state) snapshot) address /\
    lr_snapshot_saved restarted nextSerial =
      Some (must_access (must_join (lr_snapshot_cache state) snapshot) address) /\
    (forall i cache, lr_snapshot_saved state i = Some cache ->
      i < nextSerial /\ lr_snapshot_saved restarted i = None).
Proof.
  intros Hsaved Hbelow.
  destruct (lr_control_discard_retire _ _ _ Hsaved) as [retired [Hretire [Hcache Hempty]]].
  destruct (lr_control_empty_fresh_issue _ Hempty nextSerial address)
    as [restarted [Hissue [Hpost [Hnew Hother]]]].
  exists retired,restarted. split; [eapply Hbelow; eauto|].
  split; [exact Hretire|]. split; [exact Hempty|]. split; [exact Hissue|].
  rewrite Hcache in Hpost,Hnew. split; [exact Hpost|]. split; [exact Hnew|].
  intros i cache Hi. specialize (Hbelow i cache Hi). split; [exact Hbelow|]. apply Hother; lia.
Qed.

(* Only the table is rebased. Previously issued cache effects are identical.
   This adapter supports local serials after a restart without requiring an
   address-to-occurrence injection: the same address may be issued again. *)
Definition lr_snapshot_offset offset (state : @lr_snapshot_state nat MustCache) :=
  {| lr_snapshot_cache := lr_snapshot_cache state;
     lr_snapshot_saved := fun i => if offset <=? i
       then lr_snapshot_saved state (i-offset) else None |}.
Theorem lr_snapshot_offset_cache offset state :
  lr_snapshot_cache (lr_snapshot_offset offset state) = lr_snapshot_cache state.
Proof. reflexivity. Qed.
Theorem lr_snapshot_offset_lookup offset state i :
  lr_snapshot_saved (lr_snapshot_offset offset state) (offset+i) = lr_snapshot_saved state i.
Proof.
  simpl. assert (Hle : (offset <=? offset+i) = true) by (apply Nat.leb_le; lia).
  rewrite Hle. replace (offset+i-offset) with i by lia. reflexivity.
Qed.
Theorem lr_snapshot_offset_below offset state i : i < offset ->
  lr_snapshot_saved (lr_snapshot_offset offset state) i = None.
Proof. intros H. simpl. assert (Hlt : (offset <=? i) = false) by (apply Nat.leb_gt; lia). now rewrite Hlt. Qed.
Theorem lr_snapshot_offset_empty offset state : lr_snapshot_table_empty state ->
  lr_snapshot_table_empty (lr_snapshot_offset offset state).
Proof. intros Hempty i. simpl. destruct (offset <=? i); [apply Hempty|reflexivity]. Qed.
Theorem lr_snapshot_offset_bound offset nextSerial state : lr_snapshot_below nextSerial state ->
  lr_snapshot_below (offset+nextSerial) (lr_snapshot_offset offset state).
Proof.
  intros Hbelow i cache. simpl. destruct (offset <=? i) eqn:Hle; [|discriminate].
  intros Hsaved. specialize (Hbelow _ _ Hsaved). apply Nat.leb_le in Hle. lia.
Qed.
Theorem lr_snapshot_offset_oldest offset selected state : lr_snapshot_oldest_live selected state ->
  lr_snapshot_oldest_live (offset+selected) (lr_snapshot_offset offset state).
Proof.
  intros Hold i cache. simpl. destruct (offset <=? i) eqn:Hle; [|discriminate].
  intros Hsaved. specialize (Hold _ _ Hsaved). apply Nat.leb_le in Hle. lia.
Qed.
Theorem lr_snapshot_offset_control_operand offset selected state output final :
  lr_snapshot_step Nat.eq_dec must_access must_join (LRSnapshotControl (offset+selected))
    (lr_control_discard (offset+selected) (lr_snapshot_offset offset state)) = Some (output,final) ->
  exists snapshot, lr_snapshot_saved state selected = Some snapshot /\
    output = LRFetchControl snapshot /\
    lr_snapshot_cache final = must_join (lr_snapshot_cache state) snapshot /\
    lr_snapshot_table_empty final.
Proof.
  intros Hstep. destruct (lr_control_discard_retire_result _ _ _ _ Hstep)
    as [snapshot [Hsaved [Houtput [Hcache Hempty]]]].
  rewrite lr_snapshot_offset_lookup in Hsaved. exists snapshot. repeat split; assumption.
Qed.
End ControlSnapshots.

Print Assumptions lr_control_discard_only_younger.
Print Assumptions lr_control_discard_retire.
Print Assumptions lr_control_restart.
Print Assumptions lr_snapshot_offset_control_operand.
