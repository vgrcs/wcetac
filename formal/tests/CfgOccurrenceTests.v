(* SPDX-License-Identifier: BSD-3-Clause
   Diagnostic execution fuel below is not invariant iteration or count evidence. *)
From Stdlib Require Import List Bool ZArith Lia.
From WcetProof Require Import RegisterIdentity Word32 AssemblyValueSemantics AssemblyOrderSemantics
 MachineRoundCore MachineRoundCoreTests MachineOccurrenceNames MachineOccurrenceArbitration
 MachineOccurrenceTransition CollectingNormalized BranchFlagDependencies CfgRound
 CfgCountdownTests CfgOccurrenceNames.
Import ListNotations.
Open Scope Z_scope.

Fixpoint cfg_normalized_test_run fuel state core :=
 if countdown_done state core then RoundCoreSuccess (state,core) else
 match fuel with
 | O=>RoundCoreUnknown RoundInvalidTask
 | S n=>match cfg_prepare countdown_program round_test_model state (round_normalize_names core) with
   | RoundCoreSuccess (next,p)=>cfg_normalized_test_run n next (machine_round_prepared_after p)
   | RoundCoreUnknown reason=>RoundCoreUnknown reason end end.
Example countdown_with_normalization_each_round_exits :
 match cfg_normalized_test_run 80 countdown_state countdown_core with
 | RoundCoreSuccess (state,core)=>Some (order_pc state,register_read (loop_registers (order_core state)) R0,
     round_core_fetch_pc core,countdown_idle core)
 | _=>None end = Some (12,0,12,true).
Proof. vm_compute. reflexivity. Qed.

Definition named_branch_file := register_write round_test_zero R0 2.
Definition named_branch_state := OrderState (LoopState 8 named_branch_file false) false false.
Definition named_branch_core phase := round_test_core named_branch_file
 (MachineRoundSlots (RoundActive (round_test_task phase 17 8 named_branch_file [(R15,0)]))
 (RoundReusable RoundReady) (RoundReusable RoundReady)) 31 12.
Example branch_all_phases_commute_with_canonical_names phase :
 cfg_prepare countdown_program round_test_model named_branch_state (round_normalize_names (named_branch_core phase)) =
 round_result_map (fun r=>(fst r,round_rename_prepared
 (round_extend_names (round_canonical_names (named_branch_core phase)) 31) (snd r)))
 (cfg_prepare countdown_program round_test_model named_branch_state (named_branch_core phase)).
Proof.
 apply cfg_normalize_prepare. intros n Hin.
 cbn [named_branch_core round_test_core round_live_names machine_round_slot_list round_core_slots round_core_slot0 round_core_slot1 round_core_slot2 flat_map round_test_task round_core_task_occurrence occurrence_number] in Hin.
 destruct Hin as [<-|[]]. cbn [named_branch_core round_test_core round_core_next_issue]. lia.
Qed.
Example normalization_preserves_corrupted_target_unknown :
 cfg_prepare countdown_program round_test_model named_branch_state
 (round_normalize_names (round_test_core named_branch_file (MachineRoundSlots
 (RoundActive (round_test_task RoundMEM 17 8 named_branch_file [(R15,12)]))
 (RoundReusable RoundReady) (RoundReusable RoundReady)) 31 12)) = RoundCoreUnknown RoundInvalidTask.
Proof. vm_compute. reflexivity. Qed.

Definition pending_compare_slots := MachineRoundSlots
 (RoundActive (round_test_task RoundEX 0 4 named_branch_file []))
 (RoundActive (round_test_task RoundDI 1 8 named_branch_file [])) (RoundReusable RoundReady).
Example collapsing_names_can_lose_a_flag_dependency :
 branch_machine_flags_clear countdown_program 1 pending_compare_slots = false /\
 branch_machine_flags_clear countdown_program 0 (round_rename_slots (fun _=>0%nat) pending_compare_slots) = true.
Proof. vm_compute. auto. Qed.
