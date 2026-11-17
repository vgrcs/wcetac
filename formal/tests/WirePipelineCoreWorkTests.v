(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List ZArith.
From WcetProof Require Import WirePipelineCoreWork CollectingFinite MachineRoundCore.
Import ListNotations.
Local Open Scope Z_scope.
Example slot_work_ready : read_slot_work [0;9] = (Some(CollectingFiniteReusable RoundReady,[9]),2%nat).
Proof. reflexivity. Qed.
Example slot_work_invalid : read_slot_work [3] = (None,2%nat).
Proof. reflexivity. Qed.
Example core_work_reusable : read_core_work [0;0;0;1;0;0;0;0;9] =
 (Some(CollectingFiniteCore [] 0 (CollectingFiniteSlots
 (CollectingFiniteReusable RoundReady) (CollectingFiniteReusable RoundOldDone)
 (CollectingFiniteReusable RoundReady)) 0 0 [],[9]),26%nat).
Proof. reflexivity. Qed.
Example core_work_active_cost : snd (read_core_work [0;0;2;0;4;8;1;0;0;0;1;0;0;0;0;9]) = 49%nat.
Proof. reflexivity. Qed.
Example core_work_invalid_slot : read_core_work [0;0;3] = (None,9%nat).
Proof. reflexivity. Qed.
