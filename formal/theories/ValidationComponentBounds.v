From WcetProof Require Import TimingDetailedPreparation.
From WcetProof Require Import CountQueryPreparation.
(* SPDX-License-Identifier: BSD-3-Clause
   Sum of retained component metrics. Domain operations and numerical bit costs
   retain their separate model; these budgets do not execute in the consumer. *)
From WcetProof Require Import ModelPreparationWork.
From Stdlib Require Import List Arith Lia.
From WcetProof Require Import ValidationWork CfgValidationWork MemoryValidationWork
 CountComponentBounds ValidationPreparationBounds CountDiagnosticPreparation CountLookupPreparation
 TimingDiagnosticPreparation TimingResultBounds InvariantDetailedWork InvariantArray Invariant
 CfgFiniteCertificate MemoryPipelineFinite CfgLocalClosure MemoryPipelineDiagnostic MemoryPipelineClosure
 PotentialLookup CfgFlowCapacity Flow FlowCheckWork FlowConversionWork CfgComponentResult
 ArrayConstructionWork.
Local Open Scope nat_scope.
Definition cfg_validation_count_budget input certificate :=
 (cfg_problem_budget input+snd(indexed_site_work (cfg_certificate_sites certificate))+snd(indexed_offset_work (cfg_certificate_offsets certificate))+snd(indexed_offset_work (cfg_certificate_ranks certificate))+8*List.length(cfg_certificate_value_rows certificate)+7*List.length(cfg_certificate_value_coverage certificate)+13)+(3+5*List.length(cfg_certificate_value_rows certificate)+3*invariant_list_coverage_slots(cfg_certificate_value_coverage certificate))+order_count_rows_budget (cfg_local_program(cfg_finite_problem input)) (indexed_site (cfg_certificate_sites certificate)) (cfg_certificate_terms certificate) (map cfg_finite_value_meaning(cfg_certificate_value_rows certificate))+cfg_count_query_budget (cfg_local_program(cfg_finite_problem input)) (map cfg_finite_value_meaning(cfg_certificate_value_rows certificate)) (cfg_certificate_sites certificate) (cfg_certificate_terms certificate) (cfg_certificate_offsets certificate) (cfg_certificate_ranks certificate).
Theorem cfg_validation_count_units_bound input certificate :
 validation_units(snd(cfg_validation_count input certificate))<=cfg_validation_count_budget input certificate.
Proof.
 pose proof(cfg_validation_count_preparation_bound input certificate) as Hp.
 pose proof(cfg_count_invariant_bound (cfg_local_program(cfg_finite_problem input)) (cfg_local_exit(cfg_finite_problem input)) (cfg_finite_value_meaning(cfg_certificate_value_initial certificate)) (map cfg_finite_value_meaning(cfg_certificate_value_rows certificate)) (cfg_certificate_value_entry certificate) (cfg_certificate_value_coverage certificate) (cfg_certificate_sites certificate) (cfg_certificate_terms certificate) (cfg_certificate_offsets certificate) (cfg_certificate_upper certificate) (cfg_certificate_ranks certificate) (cfg_certificate_rank_cap certificate)) as Hi.
 pose proof(cfg_count_rows_bound (cfg_local_program(cfg_finite_problem input)) (cfg_local_exit(cfg_finite_problem input)) (cfg_finite_value_meaning(cfg_certificate_value_initial certificate)) (map cfg_finite_value_meaning(cfg_certificate_value_rows certificate)) (cfg_certificate_value_entry certificate) (cfg_certificate_value_coverage certificate) (cfg_certificate_sites certificate) (cfg_certificate_terms certificate) (cfg_certificate_offsets certificate) (cfg_certificate_upper certificate) (cfg_certificate_ranks certificate) (cfg_certificate_rank_cap certificate)) as Hr.
 pose proof(cfg_count_queries_bound (cfg_local_program(cfg_finite_problem input)) (cfg_local_exit(cfg_finite_problem input)) (cfg_finite_value_meaning(cfg_certificate_value_initial certificate)) (map cfg_finite_value_meaning(cfg_certificate_value_rows certificate)) (cfg_certificate_value_entry certificate) (cfg_certificate_value_coverage certificate) (cfg_certificate_sites certificate) (cfg_certificate_terms certificate) (cfg_certificate_offsets certificate) (cfg_certificate_upper certificate) (cfg_certificate_ranks certificate) (cfg_certificate_rank_cap certificate)) as Hq.
 rewrite length_map in Hi.
 unfold cfg_validation_count in Hp |- *;rewrite !construction_map_exact in Hp |- *;cbn [validation_record_timing validation_record_invariants ValidationWork fst snd validation_preparation] in Hp |- *.
 unfold validation_units;cbn [validation_record_timing validation_record_invariants ValidationWork validation_shape validation_preparation validation_entry_checks validation_pipeline validation_values validation_count_rows validation_timing_rows validation_capacity_edges validation_lp].
 rewrite cfg_problem_work_reference,cfg_problem_work_exact in Hp |- *.
 rewrite cfg_count_queries_result,cfg_count_result_prepared_reference.
 unfold cfg_validation_count_budget.
 lia.
Qed.
Print Assumptions cfg_validation_count_units_bound.
Definition memory_validation_count_budget input certificate values :=
 (memory_problem_budget input+snd(indexed_site_work (memory_certificate_sites certificate))+snd(indexed_offset_work (memory_certificate_offsets certificate))+snd(indexed_offset_work (memory_certificate_ranks certificate))+2*annotation_count values+2)+(3+5*annotation_count values+3*coverage_slots_for values(seq 0(annotation_count values)))+memory_count_rows_budget (memory_local_program(memory_diagnostic_problem input)) values (indexed_site (memory_certificate_sites certificate)) (memory_certificate_terms certificate)+memory_count_query_budget (memory_local_program(memory_diagnostic_problem input)) values (memory_certificate_sites certificate) (memory_certificate_terms certificate) (memory_certificate_offsets certificate) (memory_certificate_ranks certificate).
Theorem memory_validation_count_units_bound input certificate values :
 validation_units(snd(memory_validation_count input certificate values))<=memory_validation_count_budget input certificate values.
Proof.
 pose proof(memory_validation_count_preparation_bound input certificate values) as Hp.
 pose proof(memory_count_invariant_bound (memory_local_program(memory_diagnostic_problem input)) values (memory_certificate_sites certificate) (memory_certificate_terms certificate) (memory_certificate_offsets certificate) (memory_certificate_upper certificate) (memory_certificate_ranks certificate) (memory_certificate_rank_cap certificate)) as Hi.
 pose proof(memory_count_rows_bound (memory_local_program(memory_diagnostic_problem input)) values (memory_certificate_sites certificate) (memory_certificate_terms certificate) (memory_certificate_offsets certificate) (memory_certificate_upper certificate) (memory_certificate_ranks certificate) (memory_certificate_rank_cap certificate)) as Hr.
 pose proof(memory_count_queries_bound (memory_local_program(memory_diagnostic_problem input)) values (memory_certificate_sites certificate) (memory_certificate_terms certificate) (memory_certificate_offsets certificate) (memory_certificate_upper certificate) (memory_certificate_ranks certificate) (memory_certificate_rank_cap certificate)) as Hq.
 unfold memory_validation_count in Hp |- *;cbn [validation_record_timing validation_record_invariants ValidationWork fst snd validation_preparation] in Hp |- *.
 unfold validation_units;cbn [validation_record_timing validation_record_invariants ValidationWork validation_shape validation_preparation validation_entry_checks validation_pipeline validation_values validation_count_rows validation_timing_rows validation_capacity_edges validation_lp].
 rewrite memory_problem_work_reference,memory_problem_work_exact in Hp |- *.
 rewrite memory_count_queries_result,memory_count_result_prepared_reference.
 unfold memory_validation_count_budget.
 rewrite !Nat.add_0_r;cbn [validation_record_timing validation_record_invariants ValidationWork Nat.add].
 cbv [AssemblyMemoryCFG.memory_cfg_annotation WordMemoryFinite.finite_word_memory] in *;lia.
Qed.
Print Assumptions memory_validation_count_units_bound.
From WcetProof Require Import TimingRowsWork CfgInputAdmission CollectingFinite LocalMachineProgram FlowShapeWork.
Definition validation_timing_budget {A} graph (evidence:invariant_evidence A) dimensions :=
 5*flow_size graph+11*annotation_count evidence+6+
 8*fold_right(fun source total=>timing_dimensions_size dimensions source+total) 0(seq 0(annotation_count evidence)).
Definition validation_lp_budget graph witness :=5*flow_size graph+12*flow_conversion_input_size witness+29.
Theorem cfg_validation_timing_units_bound input certificate evidence project dimensions :
 validation_units(snd(cfg_validation_timing input certificate evidence project dimensions))<=
 cfg_problem_budget input+validation_timing_budget (cfg_certificate_flow certificate) evidence dimensions.
Proof.
 pose proof(cfg_validation_timing_preparation_bound input certificate evidence project dimensions) as Hp.
 pose proof(cfg_timing_result_work_bound (cfg_finite_problem input) evidence
 (local_machine_delay(cfg_input_parameters input))(cfg_certificate_flow certificate) project dimensions) as Hr.
 unfold cfg_validation_timing in Hp |- *;cbn [validation_record_timing validation_record_invariants ValidationWork snd validation_preparation] in Hp |- *.
 unfold validation_units;cbn [validation_record_timing validation_record_invariants ValidationWork validation_shape validation_preparation validation_entry_checks validation_pipeline validation_values validation_count_rows validation_timing_rows validation_capacity_edges validation_lp].
 rewrite cfg_problem_work_reference,cfg_problem_work_exact,cfg_timing_detailed_reference in Hp |- *.
 rewrite cfg_timing_result_prepared_reference;unfold validation_timing_budget;lia.
Qed.
Theorem memory_validation_timing_units_bound input certificate evidence project dimensions :
 validation_units(snd(memory_validation_timing input certificate evidence project dimensions))<=
 memory_problem_budget input+validation_timing_budget (memory_certificate_flow certificate) evidence dimensions.
Proof.
 pose proof(memory_validation_timing_preparation_bound input certificate evidence project dimensions) as Hp.
 pose proof(memory_timing_result_work_bound (memory_diagnostic_problem input) evidence
 (local_machine_delay(memory_input_parameters input))(memory_certificate_flow certificate) project dimensions) as Hr.
 unfold memory_validation_timing in Hp |- *;cbn [validation_record_timing validation_record_invariants ValidationWork snd validation_preparation] in Hp |- *.
 unfold validation_units;cbn [validation_record_timing validation_record_invariants ValidationWork validation_shape validation_preparation validation_entry_checks validation_pipeline validation_values validation_count_rows validation_timing_rows validation_capacity_edges validation_lp].
 rewrite memory_problem_work_reference,memory_problem_work_exact,memory_timing_detailed_reference in Hp |- *.
 rewrite memory_timing_result_prepared_reference;unfold validation_timing_budget;lia.
Qed.
Theorem cfg_validation_capacity_units input :
 validation_units(snd(cfg_validation_capacity input))=flow_size(cfg_certificate_flow input).
Proof. unfold cfg_validation_capacity;cbn [validation_record_timing validation_record_invariants ValidationWork snd];unfold validation_units;cbn;rewrite Nat.add_0_r;apply cfg_flow_capacities_visits. Qed.
Theorem memory_validation_capacity_units input :
 validation_units(snd(memory_validation_capacity input))=flow_size(memory_certificate_flow input).
Proof. unfold memory_validation_capacity;cbn [validation_record_timing validation_record_invariants ValidationWork snd];unfold validation_units;cbn;rewrite Nat.add_0_r;apply cfg_flow_capacities_visits. Qed.
Theorem cfg_validation_lp_units_bound certificate :
 validation_units(snd(cfg_validation_lp certificate))<=validation_lp_budget(cfg_certificate_flow certificate)(cfg_certificate_lp certificate).
Proof.
 unfold cfg_validation_lp;cbn [validation_record_timing validation_record_invariants ValidationWork snd];unfold validation_units;cbn.
 unfold cfg_lp_result_work;destruct(flow_complete_check_work _ _) eqn:E;cbn.
 pose proof(flow_check_work_bound (cfg_certificate_flow certificate)(cfg_certificate_lp certificate)) as H.
 rewrite E in H;exact H.
Qed.
Theorem memory_validation_lp_units_bound certificate :
 validation_units(snd(memory_validation_lp certificate))<=validation_lp_budget(memory_certificate_flow certificate)(memory_certificate_lp certificate).
Proof.
 unfold memory_validation_lp;cbn [validation_record_timing validation_record_invariants ValidationWork snd];unfold validation_units;cbn.
 unfold cfg_lp_result_work;destruct(flow_complete_check_work _ _) eqn:E;cbn.
 pose proof(flow_check_work_bound (memory_certificate_flow certificate)(memory_certificate_lp certificate)) as H.
 rewrite E in H;exact H.
Qed.
Lemma cfg_validation_next_units_bound measured next :
 validation_units(snd(cfg_validation_next measured next))<=
 validation_units(snd measured)+validation_units(snd(next tt)).
Proof.
 unfold cfg_validation_next;destruct(fst measured).
 - rewrite validation_charge_units;lia.
 - apply Nat.le_add_r.
 - apply Nat.le_add_r.
Qed.
Lemma cfg_validation_next_bounded measured next M N :
 validation_units(snd measured)<=M -> validation_units(snd(next tt))<=N ->
 validation_units(snd(cfg_validation_next measured next))<=M+N.
Proof. intros;pose proof(cfg_validation_next_units_bound measured next);lia. Qed.
