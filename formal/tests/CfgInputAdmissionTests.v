(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List ZArith.
From WcetProof Require Import RegisterIdentity Word32 AssemblyValues AssemblyValueSemantics
 AssemblyOrderSemantics AssemblyOrderTests CollectingFinite CfgCollectingTests CfgProgressAccountingTests
 CfgInputAdmission CfgInputBound.
Import ListNotations.
Definition cfg_input_up_code :=
 [(0%Z,OrderBase (LoopAdd R0 R0 1));(4%Z,OrderBase (LoopCompareImmediate R0 5));(8%Z,OrderBranch SignedLT 0)].
Definition cfg_input_up_registers := repeat (SignedInterval 0 0) 16.
Definition cfg_input_up_problem := cfg_input_problem cfg_input_up_code cfg_demo_model 12
 cfg_input_up_registers 0 false (Some false) (Some false).
Definition cfg_input_up_check_with code registers evidence delay graph witness project dimensions_at :=
 cfg_input_bound_check code cfg_demo_model 12 registers 0 false (Some false) (Some false)
 evidence delay graph witness project dimensions_at (order_test_initial 0 0) order_up_rows
 [0%Z] [(R0,(-1)%Z)] order_up_offsets 5 cfg_up_progress_ranks 2.
Definition cfg_input_up_bound_check := cfg_input_up_check_with cfg_input_up_code cfg_input_up_registers.
Example cfg_input_up_source_admitted : cfg_code_supported cfg_input_up_code=true.
Proof. vm_compute; reflexivity. Qed.
Example cfg_input_invalid_fetch_address_rejected :
 cfg_code_supported [(4294967292%Z,OrderBase (LoopAdd R0 R0 1))]=false.
Proof. vm_compute; reflexivity. Qed.
Example cfg_input_unsupported_pc_destination_rejected :
 cfg_code_supported [(0%Z,OrderBase (LoopAdd PC R0 1))]=false.
Proof. vm_compute; reflexivity. Qed.
Example cfg_input_unknown_registers_admitted : collecting_finite_registers_admitb (repeat value_top 16)=true.
Proof. vm_compute; reflexivity. Qed.
Example cfg_input_count_cannot_narrow_unknown_initial_values :
 cfg_input_count_initial_ok (repeat value_top 16) 0 false None None (order_test_initial 0 0)=false.
Proof. vm_compute; reflexivity. Qed.
Example cfg_input_count_may_preserve_unknown_initial_values :
 cfg_input_count_initial_ok (repeat value_top 16) 0 false None None
 (order_test_initial word_minimum word_maximum)=true.
Proof. vm_compute; reflexivity. Qed.
