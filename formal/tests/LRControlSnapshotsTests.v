(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Cache tokens expose saved operands and retained effects. They are not an
   additional cache abstraction. The same address is fetched by two serials. *)
From Stdlib Require Import List Arith Lia.
From WcetProof Require Import LRFetchSemantics LRFetchSnapshots LRControlSnapshots.
Import ListNotations.

Definition control_snapshot_access (cache address : nat) := cache + S address.
Definition control_snapshot_join := Nat.max.
Definition control_snapshot_start : @lr_snapshot_state nat nat :=
  {| lr_snapshot_cache := 6;
     lr_snapshot_saved := lr_snapshot_write Nat.eq_dec
       (lr_snapshot_write Nat.eq_dec (fun _ => None) 10 (Some 3)) 11 (Some 6) |}.
Definition control_snapshot_flushed := lr_control_discard 10 control_snapshot_start.
Definition control_snapshot_retired :=
  lr_snapshot_step Nat.eq_dec control_snapshot_access control_snapshot_join
    (LRSnapshotControl 10) control_snapshot_flushed.

Example control_snapshot_repeated_address_distinct_serials :
  lr_snapshot_expand Nat.eq_dec control_snapshot_access control_snapshot_join
    [LRSnapshotIssue 10 2;LRSnapshotIssue 11 2] (lr_snapshot_empty 0) =
      Some ([LRFetch 2;LRFetch 2],control_snapshot_start).
Proof. reflexivity. Qed.
Example control_snapshot_flush_preserves_latest_cache :
  lr_snapshot_cache control_snapshot_flushed = 6 /\
  lr_snapshot_saved control_snapshot_flushed 10 = Some 3 /\
  lr_snapshot_saved control_snapshot_flushed 11 = None.
Proof. repeat split; reflexivity. Qed.
Example control_snapshot_selected_is_oldest : lr_snapshot_oldest_live 10 control_snapshot_start.
Proof.
  intros i cache. unfold control_snapshot_start; simpl. unfold lr_snapshot_write.
  destruct (Nat.eq_dec i 11), (Nat.eq_dec i 10); intros H; try discriminate; lia.
Qed.
Example control_snapshot_discarded_younger : 10 < 11.
Proof.
  eapply (lr_control_discard_only_younger 10 control_snapshot_start 11 6).
  - exact control_snapshot_selected_is_oldest.
  - reflexivity.
  - reflexivity.
Qed.
Example control_snapshot_selected_operand_retained :
  match control_snapshot_retired with
  | Some (event,final) => event = LRFetchControl 3 /\
      lr_snapshot_cache final = 6 /\
      lr_snapshot_saved final 10 = None /\ lr_snapshot_saved final 11 = None
  | None => False
  end.
Proof. repeat split; reflexivity. Qed.
Example control_snapshot_retirement_empties_table :
  exists final, control_snapshot_retired = Some (LRFetchControl 3,final) /\
    lr_snapshot_table_empty final.
Proof.
  destruct (lr_control_discard_retire control_snapshot_access control_snapshot_join
    10 control_snapshot_start 3 eq_refl) as [final [Hstep [_ Hempty]]].
  exists final. split; assumption.
Qed.
Example control_snapshot_stale_selected_fails :
  lr_snapshot_expand Nat.eq_dec control_snapshot_access control_snapshot_join
    [LRSnapshotControl 10;LRSnapshotControl 10] control_snapshot_flushed = None.
Proof. reflexivity. Qed.
Example control_snapshot_flushed_younger_cannot_retire :
  lr_snapshot_expand Nat.eq_dec control_snapshot_access control_snapshot_join
    [LRSnapshotControl 10;LRSnapshotRetire 11] control_snapshot_flushed = None.
Proof. reflexivity. Qed.
Example control_snapshot_missing_selected_fails :
  lr_snapshot_step Nat.eq_dec control_snapshot_access control_snapshot_join
    (LRSnapshotControl 9) (lr_control_discard 9 control_snapshot_start) = None.
Proof. reflexivity. Qed.
Example control_snapshot_fresh_serial_bound : lr_snapshot_below 12 control_snapshot_start.
Proof.
  intros i cache. unfold control_snapshot_start; simpl. unfold lr_snapshot_write.
  destruct (Nat.eq_dec i 11), (Nat.eq_dec i 10); intros H; try discriminate; lia.
Qed.
Example control_snapshot_live_serial_is_not_fresh : ~ lr_snapshot_below 11 control_snapshot_start.
Proof. intros H. specialize (H 11 6 eq_refl). lia. Qed.
Example control_snapshot_restart_uses_retained_cache :
  match lr_snapshot_expand Nat.eq_dec control_snapshot_access control_snapshot_join
    [LRSnapshotControl 10;LRSnapshotIssue 12 2] control_snapshot_flushed with
  | Some (events,final) => events = [LRFetchControl 3;LRFetch 2] /\
      lr_snapshot_cache final = 9 /\ lr_snapshot_saved final 12 = Some 9 /\
      lr_snapshot_saved final 10 = None /\ lr_snapshot_saved final 11 = None
  | None => False
  end.
Proof. repeat split; reflexivity. Qed.
Example control_snapshot_restart_theorem :
  exists retired restarted,
    10 < 12 /\
    lr_snapshot_step Nat.eq_dec control_snapshot_access control_snapshot_join
      (LRSnapshotControl 10) control_snapshot_flushed = Some (LRFetchControl 3,retired) /\
    lr_snapshot_table_empty retired /\
    lr_snapshot_step Nat.eq_dec control_snapshot_access control_snapshot_join
      (LRSnapshotIssue 12 2) retired = Some (LRFetch 2,restarted) /\
    lr_snapshot_cache restarted = 9 /\ lr_snapshot_saved restarted 12 = Some 9 /\
    (forall i cache, lr_snapshot_saved control_snapshot_start i = Some cache ->
      i < 12 /\ lr_snapshot_saved restarted i = None).
Proof.
  exact (lr_control_restart control_snapshot_access control_snapshot_join
    10 12 control_snapshot_start 3 2 eq_refl control_snapshot_fresh_serial_bound).
Qed.
Example control_snapshot_older_entry_violates_driver_admission :
  ~ lr_snapshot_oldest_live 11 control_snapshot_start.
Proof. intros H. specialize (H 10 3 eq_refl). lia. Qed.

Definition control_snapshot_shifted := lr_snapshot_offset 100 control_snapshot_start.
Example control_snapshot_offset_preserves_values :
  lr_snapshot_cache control_snapshot_shifted = 6 /\
  lr_snapshot_saved control_snapshot_shifted 110 = Some 3 /\
  lr_snapshot_saved control_snapshot_shifted 111 = Some 6 /\
  lr_snapshot_saved control_snapshot_shifted 10 = None.
Proof. repeat split; reflexivity. Qed.
Example control_snapshot_offset_selected_operand :
  match lr_snapshot_step Nat.eq_dec control_snapshot_access control_snapshot_join
    (LRSnapshotControl 110) (lr_control_discard 110 control_snapshot_shifted) with
  | Some (event,final) => event = LRFetchControl 3 /\ lr_snapshot_cache final = 6
  | None => False
  end.
Proof. split; reflexivity. Qed.
Example control_snapshot_offset_fresh_bound : lr_snapshot_below 112 control_snapshot_shifted.
Proof. exact (lr_snapshot_offset_bound 100 12 control_snapshot_start control_snapshot_fresh_serial_bound). Qed.
Example control_snapshot_offset_oldest_preserved : lr_snapshot_oldest_live 110 control_snapshot_shifted.
Proof. exact (lr_snapshot_offset_oldest 100 10 control_snapshot_start control_snapshot_selected_is_oldest). Qed.

Print Assumptions control_snapshot_restart_theorem.
Print Assumptions control_snapshot_offset_oldest_preserved.
