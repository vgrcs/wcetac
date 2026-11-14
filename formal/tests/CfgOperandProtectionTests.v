(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List ZArith.
From WcetProof Require Import RegisterIdentity MachineRoundCore MachineRoundCoreTests
 AssemblyValueSemantics AssemblyOrderSemantics ComparisonRound CfgRound
 CfgOperandProtection.
Import ListNotations.
Open Scope Z_scope.
Definition protection_file := register_write (register_write round_test_zero R0 3) R2 7.
Definition protection_state := OrderState (LoopState 0 protection_file false) false false.
Definition protection_program source pc :=
 if Z.eqb pc 0 then Some (OrderBase (LoopSub R0 R0 1))
 else if Z.eqb pc 4 then Some (OrderBase (LoopAdd R1 source 1)) else None.
Definition protection_core := round_test_core protection_file (MachineRoundSlots
 (RoundActive (round_test_task RoundMEM 0 0 protection_file [(R0,2)]))
 (RoundActive (round_test_task RoundDI 1 4 round_test_zero []))
 (RoundReusable RoundReady)) 2 8.
Definition protection_observe result := match result with
 | RoundCoreUnknown _=>None
 | RoundCoreSuccess (next,prepared)=>let after:=machine_round_prepared_after prepared in
 Some (order_pc next,round_core_registers after (register_key R0),
 round_test_phase (round_core_slot1 (round_core_slots after)),
 round_test_operand (round_core_slot1 (round_core_slots after)) R2)
 end.
Example cfg_independent_decode_and_retirement_share_round :
 protection_observe (cfg_prepare (protection_program R2) round_test_model protection_state protection_core)=
 Some (4,2,Some RoundEX,Some 7).
Proof. vm_compute. reflexivity. Qed.
Example cfg_dependent_decode_waits_during_retirement :
 protection_observe (cfg_prepare (protection_program R0) round_test_model protection_state protection_core)=
 Some (4,2,Some RoundDI,Some 0).
Proof. vm_compute. reflexivity. Qed.
Example cfg_dependency_check_blocks_reserved_source :
 comparison_round_clear (protection_program R0) protection_core [register_key R0]=false.
Proof. vm_compute. reflexivity. Qed.
Definition protection_cmp_program pc := if Z.eqb pc 4 then Some (OrderBase (LoopCompareZero R2))
 else protection_program R2 pc.
Example cfg_comparison_captures_protected_source_in_same_round :
 protection_observe (cfg_prepare protection_cmp_program round_test_model protection_state protection_core)=
 Some (4,2,Some RoundEX,Some 7).
Proof. vm_compute. reflexivity. Qed.

Definition protection_alias_program pc := if Z.eqb pc 0 then
 Some (OrderBase (LoopSub R10 R10 1)) else None.
Example cfg_dependency_check_handles_aliases :
 comparison_round_clear protection_alias_program protection_core [register_key SL]=false.
Proof. vm_compute. reflexivity. Qed.
