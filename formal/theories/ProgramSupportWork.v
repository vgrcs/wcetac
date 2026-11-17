(* SPDX-License-Identifier: BSD-3-Clause
   Program-support scans charge each reached instruction predicate. Address and
   instruction predicate internals retain their separate operation costs. *)
From Stdlib Require Import List Bool.
From WcetProof Require Import InvariantShapeWork CfgInputAdmission MemoryPipelineInput
 ComparisonRound MemoryPipelineRound MachineInstructions RegisterIdentity.
Definition cfg_code_supported_work code :=
 admission_list_work (fun item=>
 comparison_round_fetch_supported(snd item) &&
 match occurrence_pc(Some(InstructionOccurrence 0 (fst item))) with
 |PcOperand _=>true|_=>false end) code.
Definition memory_code_supported_work code :=
 admission_list_work (fun item=>
 memory_pipeline_supported(snd item) &&
 match occurrence_pc(Some(InstructionOccurrence 0 (fst item))) with
 |PcOperand _=>true|_=>false end) code.
Theorem cfg_code_supported_work_reference code :
 fst(cfg_code_supported_work code)=cfg_code_supported code.
Proof. apply admission_list_reference. Qed.
Theorem memory_code_supported_work_reference code :
 fst(memory_code_supported_work code)=memory_code_supported code.
Proof. apply admission_list_reference. Qed.
Theorem cfg_code_supported_work_bound code :
 snd(cfg_code_supported_work code)<=2*List.length code+1.
Proof. apply admission_list_bound. Qed.
Theorem memory_code_supported_work_bound code :
 snd(memory_code_supported_work code)<=2*List.length code+1.
Proof. apply admission_list_bound. Qed.
Print Assumptions cfg_code_supported_work_reference.
Print Assumptions memory_code_supported_work_reference.
