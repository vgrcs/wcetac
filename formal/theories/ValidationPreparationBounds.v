From WcetProof Require Import TimingDetailedPreparation.
From WcetProof Require Import CountQueryPreparation.
(* SPDX-License-Identifier: BSD-3-Clause
   Preparation bounds for the counters retained by executable validation. *)
From WcetProof Require Import ModelPreparationWork.
From Stdlib Require Import List Arith Lia.
From WcetProof Require Import ValidationWork CfgValidationWork MemoryValidationWork
 CountDiagnosticPreparation CountLookupPreparation TimingDiagnosticPreparation
 ArrayConstructionWork CfgFiniteCertificate MemoryPipelineFinite CfgLocalClosure
 MemoryPipelineDiagnostic Invariant Flow LocalMachineProgram.
Local Open Scope nat_scope.
Theorem cfg_validation_count_preparation_bound input certificate :
 validation_preparation(snd(cfg_validation_count input certificate))<=
 cfg_problem_budget input+(
 snd(indexed_site_work(cfg_certificate_sites certificate))+
 snd(indexed_offset_work(cfg_certificate_offsets certificate))+
 snd(indexed_offset_work(cfg_certificate_ranks certificate))+
 8*List.length(cfg_certificate_value_rows certificate)+
 7*List.length(cfg_certificate_value_coverage certificate)+13).
Proof.
 unfold cfg_validation_count;rewrite construction_map_exact;cbn [validation_record_timing validation_record_invariants ValidationWork fst snd validation_preparation];rewrite cfg_problem_work_reference,cfg_problem_work_exact.
 pose proof(cfg_count_preparation_bound
 (cfg_local_program(cfg_finite_problem input))(cfg_local_exit(cfg_finite_problem input))
 (cfg_finite_value_meaning(cfg_certificate_value_initial certificate))
 (map cfg_finite_value_meaning(cfg_certificate_value_rows certificate))
 (cfg_certificate_value_entry certificate)(cfg_certificate_value_coverage certificate)
 (cfg_certificate_sites certificate)(cfg_certificate_terms certificate)(cfg_certificate_offsets certificate)
 (cfg_certificate_upper certificate)(cfg_certificate_ranks certificate)(cfg_certificate_rank_cap certificate)) as H.
 rewrite cfg_count_queries_preparation;rewrite length_map in H;lia.
Qed.
Theorem memory_validation_count_preparation_bound input certificate values :
 validation_preparation(snd(memory_validation_count input certificate values))<=
 memory_problem_budget input+(
 snd(indexed_site_work(memory_certificate_sites certificate))+
 snd(indexed_offset_work(memory_certificate_offsets certificate))+
 snd(indexed_offset_work(memory_certificate_ranks certificate))+2*annotation_count values+2).
Proof. unfold memory_validation_count;cbn [validation_record_timing validation_record_invariants ValidationWork snd validation_preparation];rewrite memory_problem_work_reference,memory_problem_work_exact;rewrite memory_count_queries_preparation;apply Nat.add_le_mono_l;apply memory_count_preparation_bound. Qed.
Theorem cfg_validation_timing_preparation_bound input certificate evidence project dimensions :
 validation_preparation(snd(cfg_validation_timing input certificate evidence project dimensions))<=
 cfg_problem_budget input+(
 5*flow_size(cfg_certificate_flow certificate)+annotation_count evidence+4).
Proof. unfold cfg_validation_timing;cbn [validation_record_timing validation_record_invariants ValidationWork snd validation_preparation];rewrite cfg_problem_work_reference,cfg_problem_work_exact,cfg_timing_detailed_reference;apply Nat.add_le_mono_l;apply cfg_timing_preparation_bound. Qed.
Theorem memory_validation_timing_preparation_bound input certificate evidence project dimensions :
 validation_preparation(snd(memory_validation_timing input certificate evidence project dimensions))<=
 memory_problem_budget input+(
 5*flow_size(memory_certificate_flow certificate)+annotation_count evidence+4).
Proof. unfold memory_validation_timing;cbn [validation_record_timing validation_record_invariants ValidationWork snd validation_preparation];rewrite memory_problem_work_reference,memory_problem_work_exact,memory_timing_detailed_reference;apply Nat.add_le_mono_l;apply memory_timing_preparation_bound. Qed.
Print Assumptions cfg_validation_count_preparation_bound.
Print Assumptions memory_validation_count_preparation_bound.
Print Assumptions cfg_validation_timing_preparation_bound.
Print Assumptions memory_validation_timing_preparation_bound.
