(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List ZArith QArith.
From WcetProof Require Import RegisterIdentity Word32 MachineInstructions AssemblyValues
 AssemblyOrderValues MachineRoundCore CollectingSlots CollectingRound CollectingFinite
 CollectingReification CfgRound CfgCollecting CfgLocalClosure CfgCountdownTests.
Import ListNotations.
Definition cfg_demo_registers := register_write (fun _=>SignedInterval 0 0) R0 (SignedInterval 1 3).
Definition cfg_demo_value := OrderValue (ValueState 0 cfg_demo_registers false) (Some false) (Some false).
(* Three instruction lines fit. Request identities are retained, not erased. *)
Definition cfg_demo_model := MachineRoundModel (fun _=>None) 3 0 1 1.
Definition cfg_demo_core := CollectingCore cfg_demo_registers 0
 (CollectingSlots (CollectingReusable RoundReady) (CollectingReusable RoundReady)
 (CollectingReusable RoundReady)) 0 0 (fun _=>None).
Definition cfg_demo := CfgLocalProblem countdown_program cfg_demo_model [0%Z;4%Z;8%Z] 12
 (cfg_demo_value,collecting_reify [0%Z;4%Z;8%Z] cfg_demo_core).
Example cfg_unknown_cache_keeps_two_successors :
 option_map (@length (option cfg_annotation)) (cfg_local_successors cfg_demo (cfg_local_entry cfg_demo)) = Some 2%nat.
Proof. vm_compute. reflexivity. Qed.
Example cfg_no_retirement_preserves_architecture :
 match acfg_prepare countdown_program cfg_demo_model cfg_demo_value cfg_demo_core with
 | RoundCoreSuccess outputs=>forallb (fun p=>AssemblyOrderInvariant.order_included (fst p) cfg_demo_value) outputs
 | _=>false end = true.
Proof. vm_compute. reflexivity. Qed.

(* A deliberately nonterminating loop witnesses that stabilization is not a
   traversal bound. The unchanged positive interval makes the backedge recur. *)
Definition cfg_stationary_program pc :=
 if Z.eqb pc 0 then Some (AssemblyOrderSemantics.OrderBase
   (AssemblyValueSemantics.LoopSub R0 R0 0)) else countdown_program pc.
Definition cfg_stationary_demo := CfgLocalProblem cfg_stationary_program cfg_demo_model
 [0%Z;4%Z;8%Z] 12 (cfg_local_entry cfg_demo).

(* A represented, not producer-originated, numeric retirement may have extra
   buffered keys. Coverage must follow the concrete commit on those keys. *)
From WcetProof Require Import MachineRoundCoreTests CfgCollectingSound.
Definition cfg_private_task := CollectingTask (InstructionOccurrence 0 0) 4 RoundMEM
 cfg_demo_registers [(R0,SignedInterval 2 2);(CPSR,SignedInterval 7 7)] (fun _=>None).
Definition cfg_private_core := CollectingCore cfg_demo_registers 4
 (CollectingSlots (CollectingActive cfg_private_task) (CollectingReusable RoundReady)
 (CollectingReusable RoundReady)) 1 0 (fun _=>None).
Example cfg_numeric_retirement_covers_private_buffer :
 match acfg_retirements countdown_program cfg_demo_value cfg_private_core 0 with
 | RoundCoreSuccess [(next,retired)]=>register_read (collecting_retired_registers retired) CPSR
 | _=>SignedInterval 0 0 end = SignedInterval 7 7.
Proof. vm_compute. reflexivity. Qed.
Example cfg_concrete_numeric_retirement_publishes_private_buffer :
 match cfg_retirement countdown_program (ComparisonRound.comparison_round_model countdown_program round_test_model)
 countdown_state (round_test_core countdown_file (MachineRoundSlots
 (RoundActive (round_test_task RoundMEM 0 0 countdown_file [(R0,2%Z);(CPSR,7%Z)]))
 (RoundReusable RoundReady) (RoundReusable RoundReady)) 1 4) 0 with
 | Some (_,retired)=>Some (register_read (machine_round_retired_registers retired) CPSR)
 | None=>None end = Some 7%Z.
Proof. vm_compute. reflexivity. Qed.
