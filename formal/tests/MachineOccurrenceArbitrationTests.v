(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List ZArith.
From WcetProof Require Import RegisterIdentity MachineOwnership MachineRoundCore
 MachineOccurrenceNames MachineOccurrenceArbitration.
Import ListNotations.
Definition arbitration_test_task n := MachineRoundTask (InstructionOccurrence n 32) 36
 RoundDI (fun _=>0%Z) [] (fun _=>None).
Definition arbitration_test_slots := MachineRoundSlots
 (RoundActive (arbitration_test_task 17))
 (RoundActive (arbitration_test_task 7))
 (RoundActive (arbitration_test_task 12)).
Example oldest_not_first_slot : machine_round_decode_index arbitration_test_slots = Some 1.
Proof. reflexivity. Qed.
Example compressed_oldest_same_slot : machine_round_decode_index
 (round_rename_slots (occurrence_rank [7;12;17;18]) arbitration_test_slots) = Some 1.
Proof. reflexivity. Qed.
Example reverse_names_changes_selection : machine_round_decode_index
 (round_rename_slots (fun n=>20-n)%nat arbitration_test_slots) = Some 0.
Proof. reflexivity. Qed.
Example rank_alone_cannot_extend : occurrence_rank [7;12;17;18] 19 =
 occurrence_rank [7;12;17;18] 20.
Proof. reflexivity. Qed.
Example extended_rank_fresh :
 round_extend_names (occurrence_rank [7;12;17;18]) 18 19 = 4.
Proof. reflexivity. Qed.
Example extension_preserves_live :
 map (round_extend_names (occurrence_rank [7;12;17;18]) 18) [7;12;17;18] = [0;1;2;3].
Proof. reflexivity. Qed.
