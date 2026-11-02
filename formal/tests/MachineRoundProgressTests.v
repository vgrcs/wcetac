(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Logical-stage progress witnesses, separate from elapsed service time. *)
From Stdlib Require Import List Bool Arith ZArith QArith Lia.
From WcetProof Require Import RegisterIdentity MachineInstructions MachineRoundCore
  MachineRoundProgress MachineRoundCoreTests.
Import ListNotations.
Local Open Scope nat_scope.

Example progress_cold_fetch_adds_four_units :
  machine_round_work round_test_cold = 0 /\
  round_test_observe (fun p => machine_round_work (machine_round_prepared_after p))
    (machine_prepare_round round_test_model round_test_cold) = Some 4.
Proof. vm_compute; auto. Qed.

Example progress_hit_fetch_adds_three_units :
  round_test_observe (fun p => machine_round_work (machine_round_prepared_after p))
    (machine_prepare_round round_test_model round_test_warm) = Some 3.
Proof. vm_compute; reflexivity. Qed.

Example progress_miss_followup_drains_without_new_issue :
  machine_round_work round_test_first_miss = 4 /\
  round_test_observe (fun p => (machine_round_work (machine_round_prepared_after p),
    round_core_next_issue (machine_round_prepared_after p)))
    (machine_prepare_round round_test_model round_test_first_miss) = Some (3,1).
Proof. vm_compute; auto. Qed.

Example progress_hazard_stalls_di_but_retirement_drains_work :
  machine_round_work round_test_hazard_core = 4 /\
  round_test_observe (fun p => machine_round_work (machine_round_prepared_after p))
    (machine_prepare_round round_test_two_model round_test_hazard_core) = Some 3.
Proof. vm_compute; auto. Qed.

Example progress_oldest_di_is_selected_across_slot_positions :
  machine_round_decode_index (round_core_slots round_test_oldest_core) = Some 1 /\
  machine_round_work round_test_oldest_core = 6 /\
  round_test_observe (fun p => machine_round_work (machine_round_prepared_after p))
    (machine_prepare_round round_test_two_model round_test_oldest_core) = Some 5.
Proof. vm_compute; auto. Qed.

Definition progress_three_di := round_test_core round_test_zero
  (MachineRoundSlots (RoundActive (round_test_task RoundDI 2 0%Z round_test_zero []))
    (RoundActive (round_test_task RoundDI 1 0%Z round_test_zero []))
    (RoundActive (round_test_task RoundDI 0 0%Z round_test_zero []))) 3 4%Z.
Example progress_full_di_pipeline_still_advances :
  machine_round_reuse_index (round_core_slots progress_three_di) = None /\
  machine_round_work progress_three_di = 9 /\
  round_test_observe (fun p => machine_round_work (machine_round_prepared_after p))
    (machine_prepare_round round_test_model progress_three_di) = Some 8.
Proof. vm_compute; auto. Qed.

Example progress_issue_with_retirement_has_net_three_units :
  machine_round_work round_test_issue_retire_core = 1 /\
  round_test_observe (fun p => (machine_round_work (machine_round_prepared_after p),
    round_core_next_issue (machine_round_prepared_after p)))
    (machine_prepare_round round_test_two_model round_test_issue_retire_core) = Some (4,2).
Proof. vm_compute; auto. Qed.

Definition progress_empty_exhausted := round_test_core round_test_zero
  (MachineRoundSlots (RoundReusable RoundOldDone) (RoundReusable RoundReady)
    (RoundReusable RoundReady)) 1 4%Z.
Example progress_empty_core_may_idle_without_strict_progress :
  machine_round_work progress_empty_exhausted = 0 /\
  round_test_observe (fun p => (machine_round_work (machine_round_prepared_after p),
    round_core_next_issue (machine_round_prepared_after p)))
    (machine_prepare_round round_test_model progress_empty_exhausted) = Some (0,1).
Proof. vm_compute; auto. Qed.

Example progress_empty_slots_have_a_reuse_target :
  exists index, machine_round_reuse_index (round_core_slots progress_empty_exhausted) = Some index.
Proof. apply machine_round_work_zero_reuse; reflexivity. Qed.

Example progress_work_does_not_depend_on_clock_or_lr_history core service :
  machine_round_work (machine_round_set_service core service) = machine_round_work core.
Proof. apply machine_round_work_set_service. Qed.

Example progress_symbolic_nonissue_strict model core prepared :
  machine_prepare_round model core = RoundCoreSuccess prepared ->
  round_core_next_issue (machine_round_prepared_after prepared) = round_core_next_issue core ->
  0 < machine_round_work core ->
  machine_round_work (machine_round_prepared_after prepared) < machine_round_work core.
Proof. apply machine_prepare_round_no_issue_progress. Qed.

Print Assumptions progress_symbolic_nonissue_strict.
