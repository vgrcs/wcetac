(* SPDX-License-Identifier: BSD-3-Clause
   Unconditional control uses the existing CFG transfer and collecting domain. *)
From Stdlib Require Import List String ZArith Bool.
From WcetProof Require Import RegisterIdentity AssemblyValueSemantics AssemblyOrderSemantics
 AssemblyValues AssemblyOrderValues AssemblyOrderSource AssemblyOrderTests AssemblyOrderTermination
 MachineRoundCore MachineRoundCoreTests CfgCountdownTests CfgCollectingTests CfgLocalClosure
 CfgInputAdmission.
Import ListNotations.
Open Scope Z_scope.
Theorem cfg_unconditional_guard_true zero signed unsigned :
 order_condition_test Always zero signed unsigned=true.
Proof. reflexivity. Qed.
Theorem cfg_unconditional_architecture file pc target zero signed unsigned :
 order_next (fun _=>Some (OrderBranch Always target))
 (OrderState (LoopState pc file zero) signed unsigned)=
 Some (OrderState (LoopState target file zero) signed unsigned).
Proof. reflexivity. Qed.
Example cfg_unconditional_unknown_flags_all_target :
 option_map (map (fun a=>value_pc (order_value_core a)))
 (order_successors (fun _=>Some (OrderBranch Always 12)) (order_test_initial 0 0))=
 Some [12;12;12;12].
Proof. vm_compute; reflexivity. Qed.
Example cfg_source_unconditional_decodes :
 order_load_source "b done;add r0,r0,#100;done:;add r0,r0,#1"=
 Some [(0,OrderBranch Always 8);(4,OrderBase (LoopAdd R0 R0 100));(8,OrderBase (LoopAdd R0 R0 1))].
Proof. vm_compute; reflexivity. Qed.
Definition cfg_unconditional_forward pc :=
 if pc =? 0 then Some (OrderBranch Always 8) else
 if pc =? 4 then Some (OrderBase (LoopAdd R0 R0 100)) else
 if pc =? 8 then Some (OrderBase (LoopAdd R0 R0 1)) else None.
Example cfg_unconditional_skips_architectural_effect :
 countdown_observe (cfg_test_run cfg_unconditional_forward 12 40
 (OrderState (LoopState 0 round_test_zero false) false false)
 (machine_round_initial round_test_model round_test_zero 0))=
 Some (12,1,12,2%nat,true).
Proof. vm_compute; reflexivity. Qed.
Definition cfg_unconditional_self pc := if pc =? 0 then Some (OrderBranch Always 0) else None.
Definition cfg_unconditional_demo := CfgLocalProblem cfg_unconditional_self cfg_demo_model [0] 4 (cfg_local_entry cfg_demo).
Example cfg_unconditional_infinite_loop_false_count_rejected :
 order_total_check cfg_unconditional_self 4 (order_test_initial 0 0)
 [order_test_initial 0 0] [0] [] [(0,10)] 10 [] 0=false.
Proof. vm_compute; reflexivity. Qed.
Example cfg_unconditional_supported_image : cfg_code_supported [(0,OrderBranch Always 0)]=true.
Proof. vm_compute; reflexivity. Qed.
