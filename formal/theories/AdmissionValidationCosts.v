(* SPDX-License-Identifier: BSD-3-Clause
   Entry/support admission allowances connected to actual prepared consumers.
   Nested admission operation costs are supplied by the common admission price. *)
From Stdlib Require Import Arith Lia Bool ZArith.
From WcetProof Require Import AdmissionCalculationCosts ValidationWork
 CfgValidationWork MemoryValidationWork CfgFiniteCertificate MemoryPipelineFinite
 ProgramSupportWork ModelPreparationWork CollectingFinite CfgInputAdmission
 CfgLocalClosure MemoryPipelineClosure MemoryPipelineInput AssemblyMemoryCFG.
Lemma validation_admission_charge price A work(result:A*validation_work) :
 validation_admission_cost price(snd(validation_charge work result))=
 validation_admission_cost price work+validation_admission_cost price(snd result).
Proof. apply validation_admission_cost_add. Qed.
Lemma validation_admission_charge_lower price A work(result:A*validation_work) :
 validation_admission_cost price work<=
 validation_admission_cost price(snd(validation_charge work result)).
Proof. rewrite validation_admission_charge;lia. Qed.
Definition cfg_entry_calculations price input :=
 cfg_support_calculations price(cfg_input_code input)+
 initial_admission_allowance price(fst(cfg_code_supported_work(cfg_input_code input))).
Theorem cfg_entry_calculations_covered price input certificate evidence project dimensions :
 cfg_entry_calculations price input<=
 validation_admission_cost price(snd(cfg_validation_prepared input certificate evidence project dimensions)).
Proof.
 pose proof(cfg_support_calculations_covered price(cfg_input_code input))as Hs.
 unfold cfg_entry_calculations,cfg_validation_prepared;cbn zeta.
 rewrite validation_admission_charge.
 destruct(fst(cfg_code_supported_work(cfg_input_code input)));
 cbn [initial_admission_allowance].
 - destruct(collecting_finite_registers_admitb _ && cfg_input_count_initial_ok _ _ _ _ _ _).
   + eapply Nat.le_trans;[|apply Nat.add_le_mono_l;apply validation_admission_charge_lower].
     unfold validation_admission_cost;cbn [ValidationWork validation_shape validation_preparation validation_entry_checks];nia.
   + unfold validation_admission_cost;cbn [ValidationWork validation_shape validation_preparation validation_entry_checks snd];nia.
 - unfold validation_admission_cost;cbn [ValidationWork validation_shape validation_preparation validation_entry_checks snd];nia.
Qed.
Definition memory_entry_calculations price input :=
 memory_support_calculations price(memory_input_code input)+
 initial_admission_allowance price(fst(memory_code_supported_work(memory_input_code input))).
Theorem memory_entry_calculations_covered price input certificate evidence values project dimensions :
 memory_entry_calculations price input<=
 validation_admission_cost price(snd(memory_validation_prepared input certificate evidence values project dimensions)).
Proof.
 pose proof(memory_support_calculations_covered price(memory_input_code input))as Hs.
 unfold memory_entry_calculations,memory_validation_prepared;cbn zeta.
 rewrite validation_admission_charge.
 destruct(fst(memory_code_supported_work(memory_input_code input)));
 cbn [initial_admission_allowance].
 - destruct(collecting_finite_registers_admitb _ && Z.eqb _ _).
   + eapply Nat.le_trans;[|apply Nat.add_le_mono_l;apply validation_admission_charge_lower].
     unfold validation_admission_cost;cbn [ValidationWork validation_shape validation_preparation validation_entry_checks];nia.
   + unfold validation_admission_cost;cbn [ValidationWork validation_shape validation_preparation validation_entry_checks snd];nia.
 - unfold validation_admission_cost;cbn [ValidationWork validation_shape validation_preparation validation_entry_checks snd];nia.
Qed.
Print Assumptions cfg_entry_calculations_covered.
Print Assumptions memory_entry_calculations_covered.
