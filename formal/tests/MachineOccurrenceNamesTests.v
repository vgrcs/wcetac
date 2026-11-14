(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List ZArith Lia.
From WcetProof Require Import RegisterIdentity MachineOwnership MachineRoundCore
 MachineProgram MachineOccurrenceNames.
Import ListNotations.

Example names_repeat_address :
 rename_occurrence (fun n=>n+5)%nat (InstructionOccurrence 7 32) = InstructionOccurrence 12 32.
Proof. reflexivity. Qed.
Example names_compress_gaps :
 map (occurrence_rank [7;12;17;18]) [7;12;17;18] = [0;1;2;3]%nat.
Proof. reflexivity. Qed.
Example names_pc_unchanged :
 occurrence_pc (Some (rename_occurrence (fun _=>0)%nat (InstructionOccurrence 17 32))) = PcOperand 36.
Proof. reflexivity. Qed.
Example positioned_source_unchanged f state :
 positioned_source_index (positioned_rename f state) = positioned_source_index state.
Proof. reflexivity. Qed.
Example positioned_fetch_unchanged f state :
 round_core_fetch_pc (positioned_core (positioned_rename f state)) =
 round_core_fetch_pc (positioned_core state).
Proof. reflexivity. Qed.
Example collapsing_names_illegal core :
 In 7 (round_naming_support core) -> In 12 (round_naming_support core) ->
 ~ round_name_order (fun _=>0)%nat core.
Proof. intros H7 H12 H. specialize (H 7 12 H7 H12 ltac:(lia)). inversion H. Qed.
