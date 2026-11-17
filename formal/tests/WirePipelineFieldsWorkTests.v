(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List ZArith.
From WcetProof Require Import WirePipelineFieldsWork RegisterIdentity Word32
 MachineRoundCore MachineRetirement CollectingFinite.
Import ListNotations.
Local Open Scope Z_scope.
Example cache_field_work : read_cache_entry_work [32;2;9] = (Some((32,2%nat),[9]),6%nat).
Proof. reflexivity. Qed.
Example cache_negative_age : read_cache_entry_work [32;-1] = (None,5%nat).
Proof. reflexivity. Qed.
Example result_field_work : read_result_work [0;-2;3;9] =
 (Some((R0,SignedInterval (-2) 3),[9]),10%nat).
Proof. reflexivity. Qed.
Example phase_invalid : read_phase_work [4] = (None,2%nat).
Proof. reflexivity. Qed.
Example task_work_empty_vectors : read_task_work [0;4;8;1;0;0;0;9] =
 (Some(CollectingFiniteTask (InstructionOccurrence 0 4) 8 RoundDI [] [] [],[9]),23%nat).
Proof. reflexivity. Qed.
Example task_invalid_phase : read_task_work [0;4;8;4] = (None,10%nat).
Proof. reflexivity. Qed.
