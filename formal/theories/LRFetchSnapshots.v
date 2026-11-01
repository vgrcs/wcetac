(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Deterministic occurrence-tagged expansion of cache/resource events.

   PipelineModel imports the current cache before issue; fetch stores the
   POST-access cache in taskMemory. Accepted intervening stages preserve that
   snapshot. isDone joins the current global cache with the retiring task's
   saved snapshot. The semantics here computes those operands from a table,
   rather than receiving equality of cache operands as a premise.

   Initial pending snapshots and global cache are shared between compared
   calculations. Duplicate live IDs, missing IDs and stale repeated retires
   fail. Idle changes neither cache nor snapshots. A control retirement uses
   and removes its own snapshot; discarding younger tasks, subsequent ID
   renaming, and correspondence with reachable Haskell task vectors require
   separate adapters. No service clock or history is reset by this expansion. *)
From Stdlib Require Import List.
From WcetProof Require Import LRFetchSemantics LRFetchAlignment.
Import ListNotations.

Section SnapshotExpansion.
Context {Occurrence Address MustCache : Type}.
Variable occurrence_eq_dec : forall x y : Occurrence, {x=y}+{x<>y}.
Variable must_access : MustCache -> Address -> MustCache.
Variable must_join : MustCache -> MustCache -> MustCache.

Record lr_snapshot_state := {
  lr_snapshot_cache : MustCache;
  lr_snapshot_saved : Occurrence -> option MustCache
}.
Inductive lr_snapshot_event :=
| LRSnapshotIssue (occurrence : Occurrence) (address : Address)
| LRSnapshotIdle
| LRSnapshotRetire (occurrence : Occurrence)
| LRSnapshotControl (occurrence : Occurrence).
Definition lr_snapshot_empty cache :=
  {| lr_snapshot_cache := cache; lr_snapshot_saved := fun _ => None |}.
Definition lr_snapshot_write (saved : Occurrence -> option MustCache) occurrence value :=
  fun key => if occurrence_eq_dec key occurrence then value else saved key.
Definition lr_snapshot_step event state : option (@lr_fetch_event Address MustCache * lr_snapshot_state) :=
  match event with
  | LRSnapshotIssue occurrence address =>
      match lr_snapshot_saved state occurrence with
      | Some _ => None
      | None => let post := must_access (lr_snapshot_cache state) address in
          Some (LRFetch address,
            {| lr_snapshot_cache := post;
               lr_snapshot_saved := lr_snapshot_write (lr_snapshot_saved state) occurrence (Some post) |})
      end
  | LRSnapshotIdle => Some (LRFetchIdle,state)
  | LRSnapshotRetire occurrence =>
      match lr_snapshot_saved state occurrence with
      | None => None
      | Some snapshot => Some (LRFetchRetire snapshot,
          {| lr_snapshot_cache := must_join (lr_snapshot_cache state) snapshot;
             lr_snapshot_saved := lr_snapshot_write (lr_snapshot_saved state) occurrence None |})
      end
  | LRSnapshotControl occurrence =>
      match lr_snapshot_saved state occurrence with
      | None => None
      | Some snapshot => Some (LRFetchControl snapshot,
          {| lr_snapshot_cache := must_join (lr_snapshot_cache state) snapshot;
             lr_snapshot_saved := lr_snapshot_write (lr_snapshot_saved state) occurrence None |})
      end
  end.
Fixpoint lr_snapshot_expand events state : option (list (@lr_fetch_event Address MustCache) * lr_snapshot_state) :=
  match events with
  | [] => Some ([],state)
  | event :: rest =>
      match lr_snapshot_step event state with
      | None => None
      | Some (output,next) =>
          match lr_snapshot_expand rest next with
          | None => None
          | Some (outputs,last) => Some (output::outputs,last)
          end
      end
  end.
Fixpoint lr_snapshot_resource_word events :=
  match events with
  | [] => []
  | LRSnapshotIdle :: rest => lr_snapshot_resource_word rest
  | event :: rest => event :: lr_snapshot_resource_word rest
  end.
Definition lr_snapshot_erase_result
    (result : option (list (@lr_fetch_event Address MustCache) * lr_snapshot_state)) :=
  match result with None => None | Some (events,last) =>
    Some (lr_fetch_resource_word events,last) end.

Lemma lr_snapshot_write_same saved occurrence value :
  lr_snapshot_write saved occurrence value occurrence = value.
Proof. unfold lr_snapshot_write. destruct (occurrence_eq_dec occurrence occurrence); congruence. Qed.
Lemma lr_snapshot_write_other saved occurrence value other :
  other <> occurrence -> lr_snapshot_write saved occurrence value other = saved other.
Proof. intros H. unfold lr_snapshot_write. destruct (occurrence_eq_dec other occurrence); congruence. Qed.

Theorem lr_snapshot_issue_post_cache state occurrence address output after :
  lr_snapshot_step (LRSnapshotIssue occurrence address) state = Some (output,after) ->
  lr_snapshot_saved state occurrence = None /\
  output = LRFetch address /\
  lr_snapshot_cache after = must_access (lr_snapshot_cache state) address /\
  lr_snapshot_saved after occurrence = Some (must_access (lr_snapshot_cache state) address).
Proof.
  simpl. destruct (lr_snapshot_saved state occurrence) eqn:Hsaved; [discriminate|].
  intros Hstep. inversion Hstep; subst; simpl. repeat split. apply lr_snapshot_write_same.
Qed.
Theorem lr_snapshot_retire_uses_saved state occurrence output after :
  lr_snapshot_step (LRSnapshotRetire occurrence) state = Some (output,after) ->
  exists snapshot, lr_snapshot_saved state occurrence = Some snapshot /\
    output = LRFetchRetire snapshot /\
    lr_snapshot_cache after = must_join (lr_snapshot_cache state) snapshot /\
    lr_snapshot_saved after occurrence = None.
Proof.
  simpl. destruct (lr_snapshot_saved state occurrence) as [snapshot|] eqn:Hsaved; [|discriminate].
  intros Hstep. inversion Hstep; subst; simpl. exists snapshot. repeat split.
  apply lr_snapshot_write_same.
Qed.
Theorem lr_snapshot_control_uses_saved state occurrence output after :
  lr_snapshot_step (LRSnapshotControl occurrence) state = Some (output,after) ->
  exists snapshot, lr_snapshot_saved state occurrence = Some snapshot /\
    output = LRFetchControl snapshot /\
    lr_snapshot_cache after = must_join (lr_snapshot_cache state) snapshot /\
    lr_snapshot_saved after occurrence = None.
Proof.
  simpl. destruct (lr_snapshot_saved state occurrence) as [snapshot|] eqn:Hsaved; [|discriminate].
  intros Hstep. inversion Hstep; subst; simpl. exists snapshot. repeat split.
  apply lr_snapshot_write_same.
Qed.

(* Includes failures: adding/removing idle rounds cannot hide an invalid ID. *)
Theorem lr_snapshot_expand_erase_idle events state :
  lr_snapshot_expand (lr_snapshot_resource_word events) state =
    lr_snapshot_erase_result (lr_snapshot_expand events state).
Proof.
  revert state. induction events as [|event rest IH]; intros state; simpl; [reflexivity|].
  destruct event; simpl.
  - destruct (lr_snapshot_saved state occurrence); simpl; [reflexivity|].
    rewrite IH. destruct (lr_snapshot_expand rest _) as [[outputs last]|]; reflexivity.
  - rewrite IH. destruct (lr_snapshot_expand rest state) as [[outputs last]|]; reflexivity.
  - destruct (lr_snapshot_saved state occurrence); simpl; [|reflexivity].
    rewrite IH. destruct (lr_snapshot_expand rest _) as [[outputs last]|]; reflexivity.
  - destruct (lr_snapshot_saved state occurrence); simpl; [|reflexivity].
    rewrite IH. destruct (lr_snapshot_expand rest _) as [[outputs last]|]; reflexivity.
Qed.

Theorem lr_snapshot_common_word_expansion actual calculated state
    actualEvents actualLast calculatedEvents calculatedLast :
  lr_snapshot_resource_word actual = lr_snapshot_resource_word calculated ->
  lr_snapshot_expand actual state = Some (actualEvents,actualLast) ->
  lr_snapshot_expand calculated state = Some (calculatedEvents,calculatedLast) ->
  lr_fetch_resource_word actualEvents = lr_fetch_resource_word calculatedEvents /\
  actualLast = calculatedLast.
Proof.
  intros Hword Hactual Hcalculated.
  pose proof (lr_snapshot_expand_erase_idle actual state) as Ha.
  pose proof (lr_snapshot_expand_erase_idle calculated state) as Hc.
  rewrite Hactual in Ha. rewrite Hcalculated in Hc. rewrite Hword in Ha.
  rewrite Ha in Hc. inversion Hc. auto.
Qed.

(* Success of the second schedule follows from its tagged resource word;
   callers need not supply a separate validation of identical cache operands. *)
Theorem lr_snapshot_common_word_success actual calculated state actualEvents actualLast :
  lr_snapshot_resource_word actual = lr_snapshot_resource_word calculated ->
  lr_snapshot_expand actual state = Some (actualEvents,actualLast) ->
  exists calculatedEvents,
    lr_snapshot_expand calculated state = Some (calculatedEvents,actualLast) /\
    lr_fetch_resource_word actualEvents = lr_fetch_resource_word calculatedEvents.
Proof.
  intros Hword Hactual.
  destruct (lr_snapshot_expand calculated state) as [[calculatedEvents calculatedLast]|] eqn:Hcalculated.
  - destruct (lr_snapshot_common_word_expansion actual calculated state
      actualEvents actualLast calculatedEvents calculatedLast Hword Hactual Hcalculated)
      as [Hevents Hlast]. subst calculatedLast. exists calculatedEvents; auto.
  - pose proof (lr_snapshot_expand_erase_idle actual state) as Ha.
    pose proof (lr_snapshot_expand_erase_idle calculated state) as Hc.
    rewrite Hactual in Ha. rewrite Hcalculated in Hc. rewrite Hword in Ha.
    rewrite Ha in Hc. discriminate.
Qed.

Fixpoint lr_snapshot_round_count events : nat :=
  match events with
  | [] => O
  | LRSnapshotIssue _ _ :: rest | LRSnapshotIdle :: rest => S (lr_snapshot_round_count rest)
  | LRSnapshotRetire _ :: rest | LRSnapshotControl _ :: rest => lr_snapshot_round_count rest
  end.
Theorem lr_snapshot_expanded_round_count events state outputs last :
  lr_snapshot_expand events state = Some (outputs,last) ->
  lr_fetch_round_count outputs = lr_snapshot_round_count events.
Proof.
  revert state outputs last. induction events as [|event rest IH]; intros state outputs last Hexpand.
  - inversion Hexpand; reflexivity.
  - destruct event; simpl in Hexpand.
    + destruct (lr_snapshot_saved state occurrence); [discriminate|].
      destruct (lr_snapshot_expand rest _) as [[tail final]|] eqn:Hrest; [|discriminate].
      inversion Hexpand; subst. simpl. rewrite (IH _ _ _ Hrest). reflexivity.
    + destruct (lr_snapshot_expand rest state) as [[tail final]|] eqn:Hrest; [|discriminate].
      inversion Hexpand; subst. simpl. rewrite (IH _ _ _ Hrest). reflexivity.
    + destruct (lr_snapshot_saved state occurrence); [|discriminate].
      destruct (lr_snapshot_expand rest _) as [[tail final]|] eqn:Hrest; [|discriminate].
      inversion Hexpand; subst. simpl. exact (IH _ _ _ Hrest).
    + destruct (lr_snapshot_saved state occurrence); [|discriminate].
      destruct (lr_snapshot_expand rest _) as [[tail final]|] eqn:Hrest; [|discriminate].
      inversion Hexpand; subst. simpl. exact (IH _ _ _ Hrest).
Qed.

Theorem lr_snapshot_expanded_cache events state outputs last :
  lr_snapshot_expand events state = Some (outputs,last) ->
  lr_fetch_cache_fold must_access must_join (lr_snapshot_cache state) outputs = lr_snapshot_cache last.
Proof.
  revert state outputs last. induction events as [|event rest IH]; intros state outputs last Hexpand.
  - inversion Hexpand. reflexivity.
  - destruct event; simpl in Hexpand.
    + destruct (lr_snapshot_saved state occurrence); [discriminate|].
      destruct (lr_snapshot_expand rest _) as [[tail final]|] eqn:Hrest; [|discriminate].
      inversion Hexpand; subst. simpl. exact (IH _ _ _ Hrest).
    + destruct (lr_snapshot_expand rest state) as [[tail final]|] eqn:Hrest; [|discriminate].
      inversion Hexpand; subst. simpl. exact (IH _ _ _ Hrest).
    + destruct (lr_snapshot_saved state occurrence); [|discriminate].
      destruct (lr_snapshot_expand rest _) as [[tail final]|] eqn:Hrest; [|discriminate].
      inversion Hexpand; subst. simpl. exact (IH _ _ _ Hrest).
    + destruct (lr_snapshot_saved state occurrence); [|discriminate].
      destruct (lr_snapshot_expand rest _) as [[tail final]|] eqn:Hrest; [|discriminate].
      inversion Hexpand; subst. simpl. exact (IH _ _ _ Hrest).
Qed.

Corollary lr_snapshot_common_word_misses must_hit actual calculated state
    actualEvents actualLast calculatedEvents calculatedLast :
  lr_snapshot_resource_word actual = lr_snapshot_resource_word calculated ->
  lr_snapshot_expand actual state = Some (actualEvents,actualLast) ->
  lr_snapshot_expand calculated state = Some (calculatedEvents,calculatedLast) ->
  lr_fetch_shadow_misses must_hit must_access must_join (lr_snapshot_cache state) actualEvents =
  lr_fetch_shadow_misses must_hit must_access must_join (lr_snapshot_cache state) calculatedEvents.
Proof.
  intros Hword Hactual Hcalculated. apply lr_fetch_common_word_misses.
  exact (proj1 (lr_snapshot_common_word_expansion actual calculated state
    actualEvents actualLast calculatedEvents calculatedLast Hword Hactual Hcalculated)).
Qed.
End SnapshotExpansion.

Print Assumptions lr_snapshot_issue_post_cache.
Print Assumptions lr_snapshot_expand_erase_idle.
Print Assumptions lr_snapshot_common_word_expansion.
Print Assumptions lr_snapshot_expanded_cache.
Print Assumptions lr_snapshot_common_word_misses.
Print Assumptions lr_snapshot_common_word_success.
Print Assumptions lr_snapshot_expanded_round_count.
