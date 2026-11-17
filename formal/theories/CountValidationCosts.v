(* SPDX-License-Identifier: BSD-3-Clause
   The retained count-row counter pays for calculation operations as well as
   structural/query work. Coverage theorems below justify this conservative
   pricing for the actual prepared count checker, including failed evidence. *)
From Stdlib Require Import Arith Lia.
From WcetProof Require Import CountCalculationCoverage CountCalculationRows
 CountQueryPreparation ModelPreparationWork ArrayConstructionWork
 CfgValidationWork MemoryValidationWork ValidationWork CfgFiniteCertificate
 CfgInputAdmission CfgLocalClosure MemoryPipelineFinite MemoryPipelineClosure.
Definition validation_count_calculation_cost price w := price*validation_count_rows w.
Lemma validation_count_calculation_add price a b :
 validation_count_calculation_cost price(validation_add a b)=
 validation_count_calculation_cost price a+validation_count_calculation_cost price b.
Proof. unfold validation_count_calculation_cost,validation_add;cbn;lia. Qed.
Definition cfg_validation_calculations prices validity upper_price input certificate :=
 let p:=fst(cfg_problem_work input)in
 cfg_count_calculation_cost prices validity upper_price
 (cfg_local_program p)(cfg_local_exit p)
 (cfg_finite_value_meaning(cfg_certificate_value_initial certificate))
 (fst(construction_map cfg_finite_value_meaning(cfg_certificate_value_rows certificate)))
 (cfg_certificate_value_entry certificate)(cfg_certificate_value_coverage certificate)
 (cfg_certificate_sites certificate)(cfg_certificate_terms certificate)(cfg_certificate_offsets certificate)
 (cfg_certificate_upper certificate)(cfg_certificate_ranks certificate)(cfg_certificate_rank_cap certificate).
Theorem cfg_validation_calculations_covered prices validity upper_price input certificate :
 cfg_validation_calculations prices validity upper_price input certificate<=
 validation_count_calculation_cost(count_calculation_price prices 0 validity upper_price)
 (snd(cfg_validation_count input certificate)).
Proof.
 unfold cfg_validation_calculations,cfg_validation_count,validation_count_calculation_cost;cbn zeta.
 cbn [fst snd validation_record_invariants ValidationWork validation_count_rows].
 eapply Nat.le_trans;[apply cfg_count_calculation_coverage|].
 apply Nat.mul_le_mono_l;apply Nat.le_add_r.
Qed.
Definition memory_validation_calculations prices admission validity upper_price input certificate values :=
 memory_count_calculation_cost prices admission validity upper_price
 (memory_local_program(fst(memory_problem_work input)))values
 (memory_certificate_sites certificate)(memory_certificate_terms certificate)(memory_certificate_offsets certificate)
 (memory_certificate_upper certificate)(memory_certificate_ranks certificate)(memory_certificate_rank_cap certificate).
Theorem memory_validation_calculations_covered prices admission validity upper_price input certificate values :
 memory_validation_calculations prices admission validity upper_price input certificate values<=
 validation_count_calculation_cost(count_calculation_price prices admission validity upper_price)
 (snd(memory_validation_count input certificate values)).
Proof.
 unfold memory_validation_calculations,memory_validation_count,validation_count_calculation_cost;cbn zeta.
 cbn [fst snd validation_record_invariants ValidationWork validation_count_rows].
 eapply Nat.le_trans;[apply memory_count_calculation_coverage|].
 apply Nat.mul_le_mono_l;apply Nat.le_add_r.
Qed.
Print Assumptions cfg_validation_calculations_covered.
Print Assumptions memory_validation_calculations_covered.
