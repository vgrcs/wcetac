(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List ZArith.
From WcetProof Require Import RegisterIdentity AssemblyOrderValues AssemblyOrderTests
 AssemblyOrderTermination CfgLocalTiming CfgSourceProjection CfgProgressAccounting.
Import ListNotations.
Open Scope Z_scope.
Definition cfg_up_progress_ranks := [(4,2);(8,1)].
Example cfg_up_count_and_progress_accepted :
 order_total_check order_up_program 12 (order_test_initial 0 0) order_up_rows
 [0] [(R0,-1)] order_up_offsets 5 cfg_up_progress_ranks 2=true.
Proof. vm_compute; reflexivity. Qed.
Example cfg_up_zero_progress_ranks_rejected :
 order_total_check order_up_program 12 (order_test_initial 0 0) order_up_rows
 [0] [(R0,-1)] order_up_offsets 5 [] 2=false.
Proof. vm_compute; reflexivity. Qed.
Example cfg_up_understated_progress_cap_rejected :
 order_total_check order_up_program 12 (order_test_initial 0 0) order_up_rows
 [0] [(R0,-1)] order_up_offsets 5 cfg_up_progress_ranks 1=false.
Proof. vm_compute; reflexivity. Qed.

(* Five selected increment visits also bound the intervening comparisons and
   branches. Seventeen is a conservative architectural count, not elapsed time. *)
Theorem cfg_up_all_pipeline_visits_bounded parameters delay before visits after :
 order_gamma (order_test_initial 0 0) (fst before) ->
 cfg_trace_visits order_up_program parameters delay before visits after ->
 (length visits<=17)%nat.
Proof.
 intros Hinitial Hvisit.
 exact (cfg_checked_progress_bounds_all_visits order_up_program parameters delay 12
 (order_test_initial 0 0) order_up_rows [0] [(R0,-1)] order_up_offsets 5
 cfg_up_progress_ranks 2 before visits after cfg_up_count_and_progress_accepted Hinitial Hvisit).
Qed.

From WcetProof Require Import MachineRoundCore MachineRoundCoreTests CfgRound
 CfgCountdownTests CfgProgressIntegrationTests CfgObservationAccounting.
Example cfg_fetch_only_round_has_zero_retirements :
 match cfg_prepare countdown_program round_test_model countdown_state countdown_core with
 | RoundCoreSuccess (_,prepared)=>cfg_retirement_count (machine_round_prepared_events prepared)
 | _=>99%nat end=0%nat.
Proof. vm_compute; reflexivity. Qed.
Example cfg_self_branch_round_has_one_retirement :
 match cfg_prepare cfg_duplicate_branch_program round_test_model cfg_duplicate_branch_state cfg_self_branch_mem with
 | RoundCoreSuccess (_,prepared)=>cfg_retirement_count (machine_round_prepared_events prepared)
 | _=>99%nat end=1%nat.
Proof. vm_compute; reflexivity. Qed.
Example cfg_fetch_and_retirement_round_counts_only_retirement :
 match cfg_prepare countdown_program round_test_model countdown_state cfg_retiring_and_fetching_core with
 | RoundCoreSuccess (_,prepared)=>cfg_retirement_count (machine_round_prepared_events prepared)
 | _=>99%nat end=1%nat.
Proof. vm_compute; reflexivity. Qed.
Theorem cfg_up_observed_retirements_bounded parameters delay before clock labels events after finish :
 order_gamma (order_test_initial 0 0) (fst before) ->
 cfg_completed_trace order_up_program parameters delay before clock labels events after finish ->
 (cfg_retirement_count events<=17)%nat.
Proof.
 intros Hinitial Htrace.
 exact (cfg_checked_progress_bounds_retirement_observations order_up_program parameters delay 12
 (order_test_initial 0 0) order_up_rows [0] [(R0,-1)] order_up_offsets 5
 cfg_up_progress_ranks 2 before clock labels events after finish cfg_up_count_and_progress_accepted Hinitial Htrace).
Qed.
