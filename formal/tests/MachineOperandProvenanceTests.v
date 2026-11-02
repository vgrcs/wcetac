(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Simultaneous decode/retirement preserves used operands while irrelevant
   captured registers may stay stale. Alias collisions must stall decode. *)
From Stdlib Require Import List ZArith QArith Bool.
From WcetProof Require Import RegisterIdentity Word32 MachineInstructions MachineRetirement
  LRSemantics MachineRoundCore MachineOperandProvenance.
Import ListNotations.
Local Open Scope Z_scope.

Definition mop_registers : register_file Z := fun key=>
  if Nat.eqb key 1 then 5 else if Nat.eqb key 10 then 3 else if Nat.eqb key 15 then 900 else 0.
Definition mop_old := MachineMove SL (MachineConstant 7).
Definition mop_new := MachineBinary MachineAdd R0 R1 (MachineConstant 1).
Definition mop_model instruction := MachineRoundModel
  (fun address=>if Z.eqb address 0 then Some(RetirementNumeric mop_old)
    else if Z.eqb address 4 then Some(RetirementNumeric instruction) else None) 2 1 1 1.
Definition mop_mem := MachineRoundTask (InstructionOccurrence 0 0) 4 RoundMEM
  mop_registers [(SL,7)] (fun _=>None).
Definition mop_di := MachineRoundTask (InstructionOccurrence 1 4) 8 RoundDI
  (fun _=>123) [] (fun _=>None).
Definition mop_core := MachineRoundCore mop_registers 8
  (MachineRoundSlots (RoundActive mop_mem) (RoundActive mop_di) (RoundReusable RoundReady))
  2 0 (fun _=>None) (lr_service_initial 1).
Definition mop_prepared instruction := match machine_prepare_round (mop_model instruction) mop_core with
  | RoundCoreSuccess prepared=>prepared | _=>MachineRoundPrepared mop_core mop_core None [] end.
Definition mop_after instruction := machine_round_prepared_after(mop_prepared instruction).
Definition mop_after_operands instruction := match round_core_slot1(round_core_slots(mop_after instruction)) with
  | RoundActive task=>round_core_task_operands task | _=>fun _=>0 end.

Example mop_real_simultaneous_prepare :
  machine_round_core_admitted (mop_model mop_new) mop_core=true /\
  machine_prepare_round (mop_model mop_new) mop_core=RoundCoreSuccess(mop_prepared mop_new).
Proof. vm_compute; split; reflexivity. Qed.

Example mop_relevant_source_preserved_by_actual_retirement :
  register_read (round_core_registers(mop_after mop_new)) R1=register_read mop_registers R1.
Proof.
  eapply machine_prepare_round_dependency_frame with
    (model:=mop_model mop_new) (core:=mop_core) (instruction:=mop_new);
    vm_compute; reflexivity || auto || discriminate.
Qed.

Example mop_irrelevant_captured_value_may_differ :
  register_read (mop_after_operands mop_new) R1=5 /\
  register_read (mop_after_operands mop_new) SL=3 /\
  register_read (round_core_registers(mop_after mop_new)) R10=7.
Proof. vm_compute; repeat split; reflexivity. Qed.

Example mop_capture_evaluates_like_postretirement_sources :
  machine_eval_concrete (Some(InstructionOccurrence 1 4))
    (machine_round_capture mop_core (InstructionOccurrence 1 4)) mop_new =
  machine_eval_concrete (Some(InstructionOccurrence 1 4))
    (round_core_registers(mop_after mop_new)) mop_new.
Proof.
  eapply machine_round_capture_postretirement_evaluation with
    (model:=mop_model mop_new); vm_compute; reflexivity.
Qed.

Example mop_captured_result_uses_fresh_sources :
  machine_eval_concrete (Some(InstructionOccurrence 1 4)) (mop_after_operands mop_new) mop_new=
    Some[(R0,6)].
Proof. vm_compute; reflexivity. Qed.

Definition mop_alias_read := MachineMove R0 (MachineRegister R10).
Example mop_alias_collision_blocks_decode_without_losing_the_live_task :
  machine_round_dependencies_clear (mop_model mop_alias_read) mop_core mop_alias_read=false /\
  round_core_slot1(round_core_slots(mop_after mop_alias_read))=RoundActive mop_di /\
  register_read (round_core_registers(mop_after mop_alias_read)) SL=7.
Proof. vm_compute; repeat split; reflexivity. Qed.

Definition mop_pc_read := MachineMove R0 (MachineRegister PC).
Example mop_pc_operand_uses_occurrence_not_retired_pc :
  register_read (round_core_registers(mop_after mop_pc_read)) PC=4 /\
  register_read (mop_after_operands mop_pc_read) PC=8 /\
  machine_eval_concrete (Some(InstructionOccurrence 1 4)) (mop_after_operands mop_pc_read) mop_pc_read=
    Some[(R0,8)] /\
  machine_eval_concrete (Some(InstructionOccurrence 1 4))
    (round_core_registers(mop_after mop_pc_read)) mop_pc_read=Some[(R0,8)].
Proof. vm_compute; repeat split; reflexivity. Qed.

Example mop_missing_hazard_premise_would_allow_wrong_operand :
  machine_eval_concrete (Some(InstructionOccurrence 1 4))
    (machine_round_capture mop_core (InstructionOccurrence 1 4)) mop_alias_read=Some[(R0,3)] /\
  machine_eval_concrete (Some(InstructionOccurrence 1 4))
    (round_core_registers(mop_after mop_alias_read)) mop_alias_read=Some[(R0,7)].
Proof. vm_compute; split; reflexivity. Qed.

Print Assumptions mop_relevant_source_preserved_by_actual_retirement.
Print Assumptions mop_capture_evaluates_like_postretirement_sources.
