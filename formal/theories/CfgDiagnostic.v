From WcetProof Require Import InvariantShapeWork.
(* SPDX-License-Identifier: BSD-3-Clause
   Diagnostic finite consumer. Every accepting component refines the established
   checker; classification never substitutes for its semantic computations. *)
From Stdlib Require Import List Bool QArith Arith.
From WcetProof Require Import CfgComponentResult InvariantDetailedWork InvariantResultWork InvariantResult Invariant InvariantArray FiniteTable
 CollectingFinite LocalMachineProgram CfgFiniteCertificate CfgLocalClosure CfgInputAdmission
 CfgIndexedBound CfgFlowCapacity AssemblyOrderImage Flow FlowCheckWork.
From WcetProof Require Import TableConstructionWork InvariantPreparationWork.
Definition cfg_diagnostic_prepared_detailed input certificate evidence project dimensions :=
 let p:=cfg_finite_problem input in let region:=cfg_input_region input in
 let initial:=cfg_finite_value_meaning (cfg_certificate_value_initial certificate) in
 if cfg_code_supported (cfg_input_code input) then
 if collecting_finite_registers_admitb (cfg_value_registers region) &&
 cfg_input_count_initial_ok (cfg_value_registers region) (cfg_value_pc region) (cfg_value_zero region)
 (cfg_value_signed region) (cfg_value_unsigned region) initial then
 let measured:=invariant_detailed (cfg_local_interface p) tt evidence in
 (match fst measured with
 | InvariantInvalid=>CfgComponentInvalid CfgInvariant
 | InvariantUnsupported=>CfgComponentUnknown CfgInvariant
 | InvariantValid=>match cfg_count_result (cfg_local_program p) (cfg_local_exit p) initial
 (map cfg_finite_value_meaning (cfg_certificate_value_rows certificate))
 (cfg_certificate_value_entry certificate) (cfg_certificate_value_coverage certificate)
 (cfg_certificate_sites certificate) (cfg_certificate_terms certificate) (cfg_certificate_offsets certificate)
 (cfg_certificate_upper certificate) (cfg_certificate_ranks certificate) (cfg_certificate_rank_cap certificate) with
 | CfgComponentValid=>match cfg_timing_result p evidence (local_machine_delay (cfg_input_parameters input))
 (cfg_certificate_flow certificate) project dimensions with
 | CfgComponentValid=>if cfg_flow_capacities_ok (cfg_certificate_flow certificate)
 (cfg_certificate_upper certificate) (cfg_certificate_rank_cap certificate) then
 cfg_lp_result (cfg_certificate_flow certificate) (cfg_certificate_lp certificate)
 else CfgComponentInvalid CfgCapacity
 | other=>other end
 | other=>other end end,snd measured)
 else (CfgComponentInvalid CfgInitial,local_work_zero) else (CfgComponentUnknown CfgInput,local_work_zero).
(* Retain the public row statistic; detailed accounting is computed on the
   same invocation and is available to whole-consumer composition. *)
Definition cfg_diagnostic_prepared_work input certificate evidence project dimensions :=
 let result := cfg_diagnostic_prepared_detailed input certificate evidence project dimensions in
 (fst result,local_rows (snd result)).
Definition cfg_diagnostic_prepared input certificate evidence project dimensions :=
 fst (cfg_diagnostic_prepared_work input certificate evidence project dimensions).
Theorem cfg_diagnostic_prepared_refines input certificate evidence project dimensions :
 cfg_diagnostic_prepared input certificate evidence project dimensions=CfgComponentValid ->
 cfg_finite_indexed_check_with input certificate evidence project dimensions=true.
Proof.
 unfold cfg_diagnostic_prepared,cfg_diagnostic_prepared_work,cfg_diagnostic_prepared_detailed; cbn zeta.
 destruct (cfg_code_supported (cfg_input_code input)) eqn:Hsupport; [|discriminate].
 destruct (collecting_finite_registers_admitb (cfg_value_registers (cfg_input_region input)) &&
 cfg_input_count_initial_ok (cfg_value_registers (cfg_input_region input)) (cfg_value_pc (cfg_input_region input))
 (cfg_value_zero (cfg_input_region input)) (cfg_value_signed (cfg_input_region input))
 (cfg_value_unsigned (cfg_input_region input)) (cfg_finite_value_meaning (cfg_certificate_value_initial certificate))) eqn:Hinitial; [|discriminate].
 cbn [fst]. rewrite invariant_detailed_refines.
 destruct (check_invariant_result (cfg_local_interface (cfg_finite_problem input)) tt evidence) eqn:Hinv; try discriminate.
 destruct (cfg_count_result _ _ _ _ _ _ _ _ _ _ _ _) eqn:Hcount; try discriminate.
 destruct (cfg_timing_result _ _ _ _ _ _) eqn:Htiming; try discriminate.
 destruct (cfg_flow_capacities_ok _ _ _) eqn:Hcaps; [|discriminate]. intro Hlp.
 apply cfg_count_result_refines in Hcount; apply cfg_timing_result_refines in Htiming; apply cfg_lp_result_refines in Hlp.
 assert (Hi:cfg_local_check (cfg_finite_problem input) evidence=true).
 { unfold cfg_local_check. rewrite <-check_invariant_result_refines,Hinv; reflexivity. }
 apply andb_true_iff in Hinitial as [Hr Hinitial].
 unfold cfg_finite_indexed_check_with,cfg_input_indexed_bound_check.
 cbn zeta. fold (cfg_finite_problem input).
 rewrite flow_complete_check_refines.
 rewrite Hsupport,Hr,Hinitial,Hi,Htiming,Hcount,Hcaps,Hlp; reflexivity.
Qed.
Inductive cfg_result := CfgAccepted (bound:Q) | CfgInvalidEvidence (part:cfg_component) | CfgUnknown (part:cfg_component).
Definition cfg_diagnostic_finite input certificate :=
 if fst(cfg_finite_shape_work input certificate) then
 match (fst(cfg_finite_arrays_work certificate)),(fst(finite_table_build_work (cfg_certificate_projection certificate))),
 (fst(finite_table_build_work (cfg_certificate_dimensions certificate))) with
 | Some arrays,Some project,Some dimensions=>
 match cfg_diagnostic_prepared input certificate (invariant_array_evidence arrays)
 (finite_table_value 0%nat project) (finite_table_lookup dimensions) with
 | CfgComponentValid=>CfgAccepted (flow_claimed (cfg_certificate_lp certificate))
 | CfgComponentInvalid part=>CfgInvalidEvidence part
 | CfgComponentUnknown part=>CfgUnknown part end
 | _,_,_=>CfgUnknown CfgAllocation end
 else CfgInvalidEvidence CfgShape.
Theorem cfg_diagnostic_finite_refines input certificate bound :
 cfg_diagnostic_finite input certificate=CfgAccepted bound -> cfg_check_finite input certificate=Some bound.
Proof.
 unfold cfg_diagnostic_finite,cfg_check_finite.
 rewrite ?cfg_finite_shape_work_reference, ?memory_finite_shape_work_reference.
 rewrite ?cfg_finite_arrays_work_reference, ?memory_finite_arrays_work_reference, ?memory_finite_value_arrays_work_reference, !finite_table_build_work_reference.
 destruct (cfg_finite_shape input certificate) eqn:Hs; [|discriminate].
 unfold cfg_finite_indexed_check.
 destruct (cfg_finite_arrays certificate) as [arrays|]; [|discriminate].
 destruct (finite_table_build (cfg_certificate_projection certificate)) as [project|]; [|discriminate].
 destruct (finite_table_build (cfg_certificate_dimensions certificate)) as [dimensions|]; [|discriminate].
 destruct (cfg_diagnostic_prepared input certificate (invariant_array_evidence arrays)
 (finite_table_value 0%nat project) (finite_table_lookup dimensions)) eqn:Hcheck; try discriminate.
 apply cfg_diagnostic_prepared_refines in Hcheck. rewrite Hcheck. intro H; inversion H; reflexivity.
Qed.

(* This accounts for the pipeline-invariant component only. Count/value,
   timing, capacity and LP costs are composed separately. *)
Theorem cfg_diagnostic_pipeline_work_bound input certificate evidence project dimensions :
 (local_work_units (snd (cfg_diagnostic_prepared_detailed input certificate evidence project dimensions)) <=
 3 + 5 * annotation_count evidence +
 3 * coverage_slots_for evidence (seq 0 (annotation_count evidence)))%nat.
Proof.
 unfold cfg_diagnostic_prepared_detailed; cbn zeta.
 destruct (cfg_code_supported (cfg_input_code input)); [|apply Nat.le_0_l].
 destruct (collecting_finite_registers_admitb (cfg_value_registers (cfg_input_region input)) &&
 cfg_input_count_initial_ok (cfg_value_registers (cfg_input_region input))
 (cfg_value_pc (cfg_input_region input)) (cfg_value_zero (cfg_input_region input))
 (cfg_value_signed (cfg_input_region input)) (cfg_value_unsigned (cfg_input_region input))
 (cfg_finite_value_meaning (cfg_certificate_value_initial certificate))); [|apply Nat.le_0_l].
 cbn [snd]; apply invariant_detailed_bound.
Qed.
