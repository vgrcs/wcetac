(* SPDX-License-Identifier: BSD-3-Clause
   The round count here bounds a test run, not analyzer iteration or a loop bound.
   This executable witness is not a fixed-point certificate. *)
From Stdlib Require Import List Bool ZArith.
From WcetProof Require Import RegisterIdentity Word32 AssemblyValueSemantics AssemblyOrderSemantics
 MachineRoundCore MachineRoundCoreTests CfgRound.
Import ListNotations.
Open Scope Z_scope.
Definition countdown_program pc :=
 if pc =? 0 then Some (OrderBase (LoopSub R0 R0 1))
 else if pc =? 4 then Some (OrderBase (LoopCompareZero R0))
 else if pc =? 8 then Some (OrderBranch SignedGT 0) else None.
Definition countdown_file := register_write round_test_zero R0 3.
Definition countdown_state := OrderState (LoopState 0 countdown_file false) false false.
Definition countdown_core := machine_round_initial round_test_model countdown_file 0.
Definition countdown_idle core := forallb (fun slot=>match slot with RoundReusable _=>true | _=>false end)
 (machine_round_slot_list (round_core_slots core)).
Definition countdown_done state core := Z.eqb (order_pc state) 12 && countdown_idle core.
Fixpoint cfg_test_run program exit fuel state core :=
 if Z.eqb (order_pc state) exit && countdown_idle core then RoundCoreSuccess (state,core) else
 match fuel with
 | O=>RoundCoreUnknown RoundInvalidTask
 | S n=>match cfg_prepare program round_test_model state core with
   | RoundCoreSuccess (next,p)=>cfg_test_run program exit n next (machine_round_prepared_after p)
   | RoundCoreUnknown reason=>RoundCoreUnknown reason end end.
Definition countdown_run := cfg_test_run countdown_program 12.
Definition countdown_observe result := match result with
 | RoundCoreSuccess (state,core)=>Some (order_pc state,register_read (loop_registers (order_core state)) R0,
 round_core_fetch_pc core,round_core_next_issue core,countdown_idle core)
 | _=>None end.
Example countdown_executes_backedges_and_exits :
 countdown_observe (countdown_run 80 countdown_state countdown_core) = Some (12,0,12,9%nat,true).
Proof. vm_compute. reflexivity. Qed.

Example countdown_one_iteration_uses_same_round_function :
 countdown_observe (countdown_run 80
 (OrderState (LoopState 0 (register_write round_test_zero R0 1) false) false false)
 (machine_round_initial round_test_model (register_write round_test_zero R0 1) 0)) =
 Some (12,0,12,3%nat,true).
Proof. vm_compute. reflexivity. Qed.
Definition forward_program pc := if pc =? 8 then Some (OrderBranch SignedLE 16) else countdown_program pc.
Example complementary_forward_branch_uses_same_round_function :
 countdown_observe (cfg_test_run forward_program 16 80
 (OrderState (LoopState 0 (register_write round_test_zero R0 1) false) false false)
 (machine_round_initial round_test_model (register_write round_test_zero R0 1) 0)) =
 Some (16,0,16,3%nat,true).
Proof. vm_compute. reflexivity. Qed.
Fixpoint countdown_retirements fuel state core :=
 if countdown_done state core then Some [] else match fuel with
 | O=>None
 | S n=>match cfg_prepare countdown_program round_test_model state core with
   | RoundCoreUnknown _=>None
   | RoundCoreSuccess (next,p)=>option_map (fun rest=>
     flat_map (fun event=>match event with RoundRetireObservation _ pc _=>[pc] | _=>[] end)
     (machine_round_prepared_events p) ++ rest)
     (countdown_retirements n next (machine_round_prepared_after p)) end end.
Example countdown_observed_retirements_include_backedges :
 countdown_retirements 80 countdown_state countdown_core = Some [4;8;0;4;8;0;4;8;12].
Proof. vm_compute. reflexivity. Qed.

Example countdown_invalid_numeric_buffer_is_detected :
 cfg_prepare countdown_program round_test_model countdown_state
 (round_test_core countdown_file (MachineRoundSlots
 (RoundActive (round_test_task RoundMEM 0 0 countdown_file [(R0,99)]))
 (RoundReusable RoundReady) (RoundReusable RoundReady)) 1 4) = RoundCoreUnknown RoundInvalidTask.
Proof. vm_compute. reflexivity. Qed.
Example countdown_stale_branch_target_is_detected :
 cfg_prepare countdown_program round_test_model
 (OrderState (LoopState 8 (register_write round_test_zero R0 2) false) false false)
 (round_test_core (register_write round_test_zero R0 2) (MachineRoundSlots
 (RoundActive (round_test_task RoundMEM 2 8 round_test_zero [(R15,12)]))
 (RoundReusable RoundReady) (RoundReusable RoundReady)) 3 12) = RoundCoreUnknown RoundInvalidTask.
Proof. vm_compute. reflexivity. Qed.
Example countdown_control_selection_cannot_discard_older_work :
 cfg_prepare countdown_program round_test_model
 (OrderState (LoopState 8 countdown_file false) false false)
 (round_test_core countdown_file (MachineRoundSlots
 (RoundActive (round_test_task RoundEX 0 0 countdown_file []))
 (RoundActive (round_test_task RoundDI 1 8 countdown_file []))
 (RoundReusable RoundReady)) 2 12) = RoundCoreUnknown RoundInvalidTask.
Proof. vm_compute. reflexivity. Qed.
