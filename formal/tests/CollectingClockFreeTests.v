(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import QArith Lqa.
From WcetProof Require Import CollectingClockFree CollectingSlots CollectingTimedRound.
Local Open Scope Q_scope.

Section Witnesses.
Variable a : collecting_core.
Variable core : MachineRoundCore.machine_round_core.
Hypothesis represented : collecting_core_gamma a core.

Example independent_entry_clocks :
 collecting_clock_free_gamma a (core, 100) /\
 collecting_clock_free_gamma a (core, 1000).
Proof. split; exact represented. Qed.

Example relative_zero_at_entry : collecting_relative_gamma 100 0 a (core,100).
Proof. split; [exact represented|simpl; lra]. Qed.

Example relative_elapsed : collecting_relative_gamma 100 5 a (core,105).
Proof. split; [exact represented|simpl; lra]. Qed.

Example understated_elapsed : ~ collecting_relative_gamma 100 4 a (core,105).
Proof. intros [_ H]; simpl in H; lra. Qed.

Example zero_is_not_absolute_bound : ~ collecting_timed_gamma (a,0) (core,100).
Proof. intros [_ H]; simpl in H; lra. Qed.

Example translated_origin : collecting_relative_gamma 1000 5 a (core,1005).
Proof. split; [exact represented|simpl; lra]. Qed.
End Witnesses.
