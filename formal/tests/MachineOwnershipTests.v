(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE. *)
From Stdlib Require Import List Bool Arith ZArith QArith.
From WcetProof Require Import RegisterIdentity MachineOwnership.
Import ListNotations.
Open Scope nat_scope.

Definition ownership_test_image (address : Z) := Z.eqb address 0 || Z.eqb address 4.
Definition ownership_test_occ number := InstructionOccurrence number 0.
Definition ownership_test_frame : machine_frame nat :=
  MachineFrame
    [MachineLive OwnDecode (ownership_test_occ 20) 42 4 12;
     MachineLive OwnMemory (ownership_test_occ 4) 7 4 9;
     MachineLive OwnExecute (ownership_test_occ 11) 31 4 10] 21 8 12.

Example ownership_permuted_slots_admitted :
  frame_admitted ownership_test_image ownership_test_frame = true.
Proof. reflexivity. Qed.
Example ownership_repeated_addresses_distinct_occurrences :
  map occurrence_address (frame_occurrences (frame_slots ownership_test_frame)) = [0;0;0]%Z.
Proof. reflexivity. Qed.
Example ownership_unreachable_history_not_required :
  frame_wf ownership_test_image ownership_test_frame.
Proof. apply frame_admitted_spec. reflexivity. Qed.
Example ownership_initial_empty_image : frame_admitted (fun _ => false) (initial_frame 17) = true.
Proof. reflexivity. Qed.

Definition ownership_duplicate : machine_frame nat := MachineFrame
  [MachineLive OwnDecode (ownership_test_occ 4) 1 4 8;
   MachineLive OwnMemory (ownership_test_occ 4) 2 4 8;
   MachineIdle 0 0] 5 0 0.
Example ownership_stale_duplicate_rejected : frame_admitted ownership_test_image ownership_duplicate = false.
Proof. reflexivity. Qed.
Example ownership_competing_execute_rejected :
  frame_admitted ownership_test_image
    (MachineFrame [MachineLive OwnExecute (ownership_test_occ 0) 0 4 0;
      MachineLive OwnExecute (ownership_test_occ 1) 0 4 0; MachineIdle 0 0] 2 0 0) = false.
Proof. reflexivity. Qed.
Example ownership_wrong_slot_count_rejected :
  frame_admitted ownership_test_image (MachineFrame [MachineIdle 0 0] 0 0 0) = false.
Proof. reflexivity. Qed.
Example ownership_future_serial_rejected :
  frame_admitted ownership_test_image
    (MachineFrame [MachineLive OwnFetch (ownership_test_occ 5) 0 4 0;
      MachineIdle 0 0; MachineIdle 0 0] 5 0 0) = false.
Proof. reflexivity. Qed.
Example ownership_unaligned_image_entry_rejected :
  frame_admitted (fun _ => true)
    (MachineFrame [MachineLive OwnFetch (InstructionOccurrence 0 2) 0 4 0;
      MachineIdle 0 0; MachineIdle 0 0] 1 0 0) = false.
Proof. reflexivity. Qed.
Example ownership_unknown_image_entry_rejected :
  frame_admitted ownership_test_image
    (MachineFrame [MachineLive OwnFetch (InstructionOccurrence 0 8) 0 4 0;
      MachineIdle 0 0; MachineIdle 0 0] 1 0 0) = false.
Proof. reflexivity. Qed.

Example ownership_flush_keeps_selected_binding :
  snapshot_bindings (frame_slots (flush_frame 4 ownership_test_frame)) = [(4,7)].
Proof. reflexivity. Qed.
Example ownership_flush_retains_cache_effect_metadata :
  map slot_snapshot (frame_slots (flush_frame 4 ownership_test_frame)) = [42;7;31] /\
  map slot_finish (frame_slots (flush_frame 4 ownership_test_frame)) = [12;9;10]%Q.
Proof. split; reflexivity. Qed.
Example ownership_flush_does_not_reset_envelope :
  frame_envelope (flush_frame 4 ownership_test_frame) = 12%Q.
Proof. reflexivity. Qed.
Example ownership_flush_admitted :
  frame_admitted ownership_test_image (flush_frame 4 ownership_test_frame) = true.
Proof. reflexivity. Qed.

Example ownership_normalize_gapped_ids :
  frame_numbers (frame_slots (normalize_frame ownership_test_frame)) = [2;0;1] /\
  frame_next_issue (normalize_frame ownership_test_frame) = 3.
Proof. split; reflexivity. Qed.
Example ownership_normalize_preserves_snapshot_pairs :
  snapshot_bindings (frame_slots (normalize_frame ownership_test_frame)) = [(2,42);(0,7);(1,31)].
Proof. reflexivity. Qed.
Example ownership_normalize_admitted :
  frame_admitted ownership_test_image (normalize_frame ownership_test_frame) = true.
Proof. reflexivity. Qed.
Example ownership_normalize_preserves_outstanding_envelope :
  (frame_envelope (normalize_frame ownership_test_frame) == 4)%Q /\
  (frame_clock (normalize_frame ownership_test_frame) == 0)%Q.
Proof. split; reflexivity. Qed.
Example ownership_fractional_clock_translation :
  (frame_clock (shift_frame (1#2) ownership_test_frame) == (15#2))%Q /\
  (frame_envelope (shift_frame (1#2) ownership_test_frame) == (23#2))%Q.
Proof. split; reflexivity. Qed.

Definition ownership_effects (_ : Z) := [SP;LR;PC;SL].
Example ownership_reservations_only_decoded_owners :
  frame_reservations ownership_effects (frame_slots ownership_test_frame) =
    [13;14;15;10;13;14;15;10].
Proof. reflexivity. Qed.
Example ownership_normalized_reservations :
  frame_reservations ownership_effects (frame_slots (normalize_frame ownership_test_frame)) =
  frame_reservations ownership_effects (frame_slots ownership_test_frame).
Proof. apply normalize_frame_reservations. Qed.
Example ownership_pc_ignores_renaming_gap :
  occurrence_pc (Some (rename_occurrence (occurrence_rank [20;4;11]) (ownership_test_occ 20))) = PcOperand 4.
Proof. reflexivity. Qed.
