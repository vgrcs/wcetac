(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List ZArith Relation_Operators Sorting.Permutation Sorting.Sorted.
From WcetProof Require Import RegisterIdentity MachineRoundCore MachineRoundCoreTests
 AssemblyValueSemantics AssemblyOrderSemantics CfgRound CfgCursorPath CfgMachineCursor
 CfgSequentialCursor CfgFreshness CfgCountdownTests CfgOperandProtectionTests CfgMachineCursorTests.
Import ListNotations.
Open Scope Z_scope.
Definition sequential_fetch_program pc := if Z.eqb pc 8 then Some (OrderBase (LoopAdd R3 R3 1))
 else protection_program R2 pc.
Example cfg_simultaneous_retirement_fetch_cursor :
 cursor_result_valid sequential_fetch_program
 (cfg_prepare sequential_fetch_program round_test_model protection_state protection_core).
Proof.
 vm_compute. exists [InstructionOccurrence 1 4;InstructionOccurrence 2 8].
 split; [apply Permutation_refl|]. split; [repeat constructor|].
 apply CfgCursorSequential; [reflexivity|reflexivity|].
 apply CfgCursorSequential; [reflexivity|reflexivity|constructor].
Qed.
Example cfg_retirement_without_fetch_cursor :
 cursor_result_valid (protection_program R2)
 (cfg_prepare (protection_program R2) round_test_model protection_state protection_core).
Proof.
 vm_compute. exists [InstructionOccurrence 1 4].
 split; [apply Permutation_refl|]. split; [repeat constructor|].
 apply CfgCursorSequential; [reflexivity|reflexivity|constructor].
Qed.
Example cfg_fresh_initial_fetch_cursor published prepared :
 cfg_prepare countdown_program round_test_model countdown_state countdown_core=RoundCoreSuccess (published,prepared) ->
 cfg_machine_cursor countdown_program published (machine_round_prepared_after prepared).
Proof.
 intro H. eapply cfg_prepare_unselected_cursor with (state:=countdown_state) (core:=countdown_core); eauto.
 - apply cfg_initial_freshness.
 - apply cfg_initial_machine_cursor; reflexivity.
Qed.
Theorem cfg_countdown_all_successful_prefixes_have_cursor after :
 clos_refl_trans _ (cfg_successful_step countdown_program round_test_model)
 (countdown_state,countdown_core) after -> cfg_machine_cursor countdown_program (fst after) (snd after).
Proof.
 intro Hrun. exact (proj2 (proj2 (cfg_cursor_invariant_prefix _ _ _ _ Hrun
 (cfg_cursor_invariant_initial _ _ _ _ _ eq_refl)))).
Qed.
Theorem cfg_countdown_mem_pc_is_derived after index task :
 clos_refl_trans _ (cfg_successful_step countdown_program round_test_model)
 (countdown_state,countdown_core) after ->
 nth_error (machine_round_slot_list (round_core_slots (snd after))) index=Some (RoundActive task) ->
 round_core_task_phase task=RoundMEM -> order_pc (fst after)=occurrence_address (round_core_task_occurrence task).
Proof. intros; eapply (cfg_initialized_mem_pc countdown_program round_test_model round_test_model countdown_file 0 countdown_state after index task); eauto; reflexivity. Qed.
Theorem cfg_countdown_branch_retirement_is_ready after index task :
 clos_refl_trans _ (cfg_successful_step countdown_program round_test_model)
 (countdown_state,countdown_core) after ->
 nth_error (machine_round_slot_list (round_core_slots (snd after))) index=Some (RoundActive task) ->
 round_core_task_phase task=RoundMEM -> cfg_is_branch countdown_program task=true ->
 exists next retired, cfg_retirement countdown_program (ComparisonRound.comparison_round_model countdown_program round_test_model)
 (fst after) (snd after) index=Some (next,retired).
Proof. intros; eapply (cfg_initialized_branch_retirement_progress countdown_program round_test_model round_test_model countdown_file 0 countdown_state after index task); eauto; reflexivity. Qed.
