(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List ZArith.
From WcetProof Require Import AssemblyOrderSemantics AssemblyOrderValues AssemblyOrderInvariant
 MachineRoundCore MachineRoundCoreTests CfgRound CfgSequentialCursor CfgLocalTiming
 CfgCountdownTests CfgProgressIntegrationTests CfgExitCorrespondence.
Import ListNotations.
Open Scope Z_scope.

Example cfg_empty_initial_pipeline_is_not_source_exit :
 cfg_drained countdown_core /\ countdown_program (round_core_fetch_pc countdown_core)<>None.
Proof. split; [reflexivity|discriminate]. Qed.
Example cfg_missing_fetch_with_pending_work_is_not_drained :
 match cfg_top_address_first with
 | RoundCoreSuccess (_,prepared)=>
 cfg_top_address_program (round_core_fetch_pc (machine_round_prepared_after prepared))=None /\
 ~cfg_drained (machine_round_prepared_after prepared)
 | _=>False end.
Proof. vm_compute; split; [reflexivity|discriminate]. Qed.
Example cfg_countdown_final_is_drained_at_missing_source :
 match countdown_run 80 countdown_state countdown_core with
 | RoundCoreSuccess (state,core)=>
 cfg_drained core /\ order_pc state=12 /\ round_core_fetch_pc core=12 /\
 countdown_program (round_core_fetch_pc core)=None
 | _=>False end.
Proof. vm_compute; repeat split; reflexivity. Qed.

Theorem cfg_checked_countdown_cannot_finish_at_wrong_missing_fetch delay initial rows
 clock labels events after finish :
 order_check countdown_program 12 initial rows=true -> order_gamma initial countdown_state ->
 cfg_completed_trace countdown_program round_test_model delay (countdown_state,countdown_core)
 clock labels events after finish -> cfg_drained (snd after) ->
 countdown_program (round_core_fetch_pc (snd after))=None ->
 order_pc (fst after)=12 /\ round_core_fetch_pc (snd after)=12.
Proof.
 intros Hcheck Hinitial Htrace Hdrain Hnone.
 eapply cfg_completed_drained_fetch_is_declared_exit with (before:=(countdown_state,countdown_core)).
 - exact Hcheck.
 - exact Hinitial.
 - apply cfg_cursor_invariant_initial; reflexivity.
 - exact Htrace.
 - exact Hdrain.
 - exact Hnone.
Qed.
