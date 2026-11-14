(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List ZArith.
From WcetProof Require Import RegisterIdentity MachineProgram MachineRoundCore MachineRoundCoreTests
 MachineOccurrenceNames PositionedProgram.
Import ListNotations.
Definition positioned_test_exit := MachineProgram 4%Z [].
Definition positioned_test_drained := PositionedRound 0
 (round_test_core round_test_zero (MachineRoundSlots (RoundReusable RoundReady)
 (RoundReusable RoundOldDone) (RoundReusable RoundReady)) 19 4%Z).
Example terminal_independent_of_serial : positioned_terminal positioned_test_exit positioned_test_drained = true.
Proof. vm_compute; reflexivity. Qed.
Example cursor_independent_of_serial : positioned_cursorb positioned_test_exit positioned_test_drained = true.
Proof. vm_compute; reflexivity. Qed.
Example renamed_exit_same : positioned_terminal positioned_test_exit
 (positioned_rename (fun _=>0) positioned_test_drained) = true.
Proof. vm_compute; reflexivity. Qed.
Example exit_with_pending_work_not_terminal : positioned_terminal positioned_test_exit
 (PositionedRound 0 (round_test_core round_test_zero
 (MachineRoundSlots (RoundActive (round_test_task RoundMEM 18 0%Z round_test_zero []))
 (RoundReusable RoundReady) (RoundReusable RoundReady)) 19 4%Z)) = false.
Proof. vm_compute; reflexivity. Qed.
Example incorrect_source_cursor_rejected : positioned_cursorb positioned_test_exit
 (PositionedRound 1 (positioned_core positioned_test_drained)) = false.
Proof. vm_compute; reflexivity. Qed.
