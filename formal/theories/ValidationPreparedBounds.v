(* SPDX-License-Identifier: BSD-3-Clause
   Composed bounds for the retained prepared-validation counters. Bounds are
   stated over explicit invariant references and local successor obligations. *)
From WcetProof Require Import ProgramSupportWork ModelPreparationWork.
From Stdlib Require Import List Bool Arith Lia ZArith.
From WcetProof Require Import ValidationWork ValidationComponentBounds
 CfgValidationWork MemoryValidationWork CfgFiniteCertificate MemoryPipelineFinite
 CfgLocalClosure MemoryPipelineClosure MemoryPipelineDiagnostic MemoryPipelineInput
 CfgInputAdmission CollectingFinite LocalMachineProgram Invariant InvariantDetailedWork Flow.
Local Open Scope nat_scope.
Definition validation_invariant_budget {A} (evidence:invariant_evidence A) :=
 3+5*annotation_count evidence+3*coverage_slots_for evidence(seq 0(annotation_count evidence)).
Definition cfg_prepared_budget input certificate (evidence:invariant_evidence cfg_annotation) dimensions :=
 (cfg_problem_budget input+2*length(cfg_input_code input)+1)+(
 3+(validation_invariant_budget evidence+
 (cfg_validation_count_budget input certificate+
 (cfg_problem_budget input+validation_timing_budget(cfg_certificate_flow certificate)evidence dimensions+
 (flow_size(cfg_certificate_flow certificate)+validation_lp_budget(cfg_certificate_flow certificate)(cfg_certificate_lp certificate)))))).
Theorem cfg_validation_prepared_units_bound input certificate evidence project dimensions :
 validation_units(snd(cfg_validation_prepared input certificate evidence project dimensions))<=
 cfg_prepared_budget input certificate evidence dimensions.
Proof.
 unfold cfg_validation_prepared;cbn zeta.
 rewrite validation_charge_units,cfg_code_supported_work_reference,cfg_problem_work_reference,cfg_problem_work_exact.
 pose proof(cfg_code_supported_work_bound(cfg_input_code input)) as Hsupport.
 unfold cfg_prepared_budget.
 apply Nat.add_le_mono;[unfold validation_units;cbn -[cfg_code_supported_work cfg_problem_budget];lia|].
 destruct(cfg_code_supported(cfg_input_code input));[|unfold validation_units;cbn;lia].
 destruct(collecting_finite_registers_admitb _ && cfg_input_count_initial_ok _ _ _ _ _ _);
 [|unfold validation_units;cbn;lia].
 rewrite validation_charge_units.
 apply Nat.add_le_mono;[reflexivity|].
 apply cfg_validation_next_bounded.
 - cbn [validation_record_invariants ValidationWork fst snd];unfold validation_units;cbn.
   rewrite !Nat.add_0_r;pose proof (invariant_detailed_bound _ _ (cfg_local_interface(cfg_finite_problem input)) tt evidence) as H;lia.
 - cbn beta. apply cfg_validation_next_bounded;[apply cfg_validation_count_units_bound|].
   cbn beta. apply cfg_validation_next_bounded;[apply cfg_validation_timing_units_bound|].
   cbn beta. apply cfg_validation_next_bounded.
   + rewrite cfg_validation_capacity_units;reflexivity.
   + apply cfg_validation_lp_units_bound.
Qed.
Definition memory_prepared_budget input certificate (evidence:invariant_evidence memory_annotation) values dimensions :=
 (memory_problem_budget input+2*length(memory_input_code input)+1)+(
 3+(validation_invariant_budget evidence+
 (memory_problem_budget input+validation_timing_budget(memory_certificate_flow certificate)evidence dimensions+
 (memory_validation_count_budget input certificate values+
 (flow_size(memory_certificate_flow certificate)+validation_lp_budget(memory_certificate_flow certificate)(memory_certificate_lp certificate)))))).
Theorem memory_validation_prepared_units_bound input certificate evidence values project dimensions :
 validation_units(snd(memory_validation_prepared input certificate evidence values project dimensions))<=
 memory_prepared_budget input certificate evidence values dimensions.
Proof.
 unfold memory_validation_prepared;cbn zeta.
 rewrite validation_charge_units,memory_code_supported_work_reference,memory_problem_work_reference,memory_problem_work_exact.
 pose proof(memory_code_supported_work_bound(memory_input_code input)) as Hsupport.
 unfold memory_prepared_budget.
 apply Nat.add_le_mono;[unfold validation_units;cbn -[memory_code_supported_work memory_problem_budget];lia|].
 destruct(memory_code_supported(memory_input_code input));[|unfold validation_units;cbn;lia].
 destruct(collecting_finite_registers_admitb _ && Z.eqb _ _);
 [|unfold validation_units;cbn;lia].
 rewrite validation_charge_units.
 apply Nat.add_le_mono;[reflexivity|].
 apply cfg_validation_next_bounded.
 - cbn [validation_record_invariants ValidationWork fst snd];unfold validation_units;cbn.
   rewrite !Nat.add_0_r;pose proof (invariant_detailed_bound _ _ (memory_local_interface(memory_diagnostic_problem input)) tt evidence) as H;lia.
 - cbn beta. apply cfg_validation_next_bounded;[apply memory_validation_timing_units_bound|].
   cbn beta. apply cfg_validation_next_bounded;[apply memory_validation_count_units_bound|].
   cbn beta. apply cfg_validation_next_bounded.
   + rewrite memory_validation_capacity_units;reflexivity.
   + apply memory_validation_lp_units_bound.
Qed.
Print Assumptions cfg_validation_prepared_units_bound.
Print Assumptions memory_validation_prepared_units_bound.
