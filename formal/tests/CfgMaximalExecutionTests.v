(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List ZArith QArith.
From WcetProof Require Import RegisterIdentity AssemblyValueSemantics AssemblyOrderSemantics
 AssemblyOrderValues AssemblyOrderInvariant MachineRoundCore MachineRoundCoreTests
 CfgLocalTiming CfgServiceRealization LocalRoundTiming CfgExitCorrespondence
 CfgCountdownTests CfgProgressIntegrationTests CfgMaximalExecution.
Import ListNotations.
Open Scope Z_scope.
Example cfg_drained_initial_is_not_finished :
 ~cfg_finished_at countdown_program 12 (countdown_state,countdown_core).
Proof. intros [Hnone _]; discriminate. Qed.
Example cfg_wrong_missing_location_is_not_finished :
 ~cfg_finished_at countdown_program 12
 (OrderState (LoopState 16 countdown_file false) false false,
 machine_round_initial round_test_model countdown_file 16).
Proof. intros [_ [Hpc _]]; discriminate. Qed.
Example cfg_completed_countdown_is_finished :
 match countdown_run 80 countdown_state countdown_core with
 | RoundCoreSuccess configuration=>cfg_finished_at countdown_program 12 configuration
 | _=>False end.
Proof. vm_compute; repeat split; reflexivity. Qed.
Example cfg_completed_countdown_has_no_running_successor delay clock :
 match countdown_run 80 countdown_state countdown_core with
 | RoundCoreSuccess configuration=>cfg_finite_maximal countdown_program round_test_model delay configuration clock
 | _=>False end.
Proof.
 pose proof cfg_completed_countdown_is_finished as H.
 destruct (countdown_run 80 countdown_state countdown_core); [|contradiction].
 eapply cfg_finished_has_no_running_successor; exact H.
Qed.
Theorem cfg_countdown_maximal_prefix_finishes_with_charge delay start departure initial rows labels events after finish :
 local_pending_service
 (cfg_emitted_pending countdown_program round_test_model delay (countdown_state,countdown_core) start)
 departure delay ->
 order_check countdown_program 12 initial rows=true -> order_gamma initial countdown_state ->
 cfg_completed_trace countdown_program round_test_model delay (countdown_state,countdown_core)
 start labels events after finish ->
 cfg_finite_maximal countdown_program round_test_model delay after finish ->
 cfg_finished_at countdown_program 12 after /\
 Qle (Qminus finish start) (local_round_charge_sum delay labels).
Proof.
 intros Hservice Hcheck Hvalue Htrace Hmaximal.
 exact (cfg_initialized_finite_maximal_charge countdown_program round_test_model round_test_model
 countdown_file 0 false false false delay start departure cfg_countdown_source_image_supported Hservice
 12 initial rows labels events after finish Hcheck Hvalue Htrace Hmaximal).
Qed.
