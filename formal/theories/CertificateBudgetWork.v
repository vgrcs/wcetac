(* SPDX-License-Identifier: BSD-3-Clause
   Exact structural-budget scans for register and memory certificates. *)
From Stdlib Require Import List Arith Bool Lia.
From WcetProof Require Import BudgetScanWork ArrayConstructionWork CollectingBudget
 CfgBudget MemoryPipelineBudget CfgFiniteCertificate MemoryPipelineFinite Flow.
Definition cfg_structural_size_work (c:cfg_finite_certificate) : nat*nat :=
 let annotations : nat*nat :=construction_length (cfg_certificate_annotations c) in
 let coverage : nat*nat :=construction_length (cfg_certificate_coverage c) in
 let dimensions : nat*nat :=construction_length (cfg_certificate_dimensions c) in
 let projection : nat*nat :=construction_length (cfg_certificate_projection c) in
 let value_rows : nat*nat :=construction_length (cfg_certificate_value_rows c) in
 let value_coverage : nat*nat :=construction_length (cfg_certificate_value_coverage c) in
 let sites : nat*nat :=construction_length (cfg_certificate_sites c) in
 let terms : nat*nat :=construction_length (cfg_certificate_terms c) in
 let offsets : nat*nat :=construction_length (cfg_certificate_offsets c) in
 let ranks : nat*nat :=construction_length (cfg_certificate_ranks c) in
 let coverage_inner : nat*nat :=budget_nested_work (fun row=>row) (cfg_certificate_coverage c) in
 let dimensions_inner : nat*nat :=budget_nested_work (fun row=>row) (cfg_certificate_dimensions c) in
 let value_coverage_inner : nat*nat :=budget_nested_work (fun row=>row) (cfg_certificate_value_coverage c) in
 let edges : nat*nat :=construction_length (flow_edges (cfg_certificate_flow c)) in
 let columns : nat*nat :=construction_length (flow_columns (cfg_certificate_lp c)) in
 let primal : nat*nat :=construction_length (flow_primal (cfg_certificate_lp c)) in
 let potential : nat*nat :=construction_length (flow_potential (cfg_certificate_lp c)) in
 let lower : nat*nat :=construction_length (flow_lower (cfg_certificate_lp c)) in
 let upper : nat*nat :=construction_length (flow_upper (cfg_certificate_lp c)) in
 (fst annotations+fst coverage+fst dimensions+fst projection+fst value_rows+fst value_coverage+fst sites+fst terms+fst offsets+fst ranks+fst coverage_inner+fst dimensions_inner+fst value_coverage_inner+fst edges+fst columns+fst primal+fst potential+fst lower+fst upper+flow_vertices (cfg_certificate_flow c),
 snd annotations+snd coverage+snd dimensions+snd projection+snd value_rows+snd value_coverage+snd sites+snd terms+snd offsets+snd ranks+snd coverage_inner+snd dimensions_inner+snd value_coverage_inner+snd edges+snd columns+snd primal+snd potential+snd lower+snd upper+19).
Theorem cfg_structural_size_work_reference c :
 fst(cfg_structural_size_work c)=cfg_structural_size c.
Proof.
 unfold cfg_structural_size_work,cfg_structural_size,collecting_rows_size,flow_size.
 rewrite !construction_length_exact,!budget_nested_exact;cbn [fst snd];lia.
Qed.
Theorem cfg_structural_size_work_bound c :
 snd(cfg_structural_size_work c)<=3*cfg_structural_size c+38.
Proof.
 unfold cfg_structural_size_work,cfg_structural_size,collecting_rows_size,flow_size.
 rewrite !construction_length_exact,!budget_nested_exact;cbn [fst snd];lia.
Qed.
Definition cfg_work_within_work limits c :=
 let measured : nat*nat :=cfg_structural_size_work c in
 (Nat.leb (fst measured) (collecting_obligation_limit limits),S(snd measured)).
Theorem cfg_work_within_work_reference limits c :
 fst(cfg_work_within_work limits c)=cfg_work_within limits c.
Proof. unfold cfg_work_within_work,cfg_work_within;cbn [fst];now rewrite cfg_structural_size_work_reference. Qed.
Theorem cfg_work_within_work_bound limits c :
 snd(cfg_work_within_work limits c)<=3*cfg_structural_size c+39.
Proof. unfold cfg_work_within_work;cbn [snd];pose proof(cfg_structural_size_work_bound c);lia. Qed.
Print Assumptions cfg_work_within_work_reference.
Print Assumptions cfg_work_within_work_bound.
Definition memory_structural_size_work (c:memory_finite_certificate) : nat*nat :=
 let annotations : nat*nat :=construction_length (memory_certificate_annotations c) in
 let coverage : nat*nat :=construction_length (memory_certificate_coverage c) in
 let dimensions : nat*nat :=construction_length (memory_certificate_dimensions c) in
 let projection : nat*nat :=construction_length (memory_certificate_projection c) in
 let value_rows : nat*nat :=construction_length (memory_certificate_value_rows c) in
 let value_coverage : nat*nat :=construction_length (memory_certificate_value_coverage c) in
 let sites : nat*nat :=construction_length (memory_certificate_sites c) in
 let terms : nat*nat :=construction_length (memory_certificate_terms c) in
 let offsets : nat*nat :=construction_length (memory_certificate_offsets c) in
 let ranks : nat*nat :=construction_length (memory_certificate_ranks c) in
 let coverage_inner : nat*nat :=budget_nested_work (fun row=>row) (memory_certificate_coverage c) in
 let dimensions_inner : nat*nat :=budget_nested_work (fun row=>row) (memory_certificate_dimensions c) in
 let value_coverage_inner : nat*nat :=budget_nested_work (fun row=>row) (memory_certificate_value_coverage c) in
 let annotation_cells : nat*nat :=budget_nested_work (fun a=>snd(fst a)) (memory_certificate_annotations c) in
 let value_cells : nat*nat :=budget_nested_work (fun a=>snd a) (memory_certificate_value_rows c) in
 let edges : nat*nat :=construction_length (flow_edges (memory_certificate_flow c)) in
 let columns : nat*nat :=construction_length (flow_columns (memory_certificate_lp c)) in
 let primal : nat*nat :=construction_length (flow_primal (memory_certificate_lp c)) in
 let potential : nat*nat :=construction_length (flow_potential (memory_certificate_lp c)) in
 let lower : nat*nat :=construction_length (flow_lower (memory_certificate_lp c)) in
 let upper : nat*nat :=construction_length (flow_upper (memory_certificate_lp c)) in
 (fst annotations+fst coverage+fst dimensions+fst projection+fst value_rows+fst value_coverage+fst sites+fst terms+fst offsets+fst ranks+fst coverage_inner+fst dimensions_inner+fst value_coverage_inner+fst annotation_cells+fst value_cells+fst edges+fst columns+fst primal+fst potential+fst lower+fst upper+flow_vertices (memory_certificate_flow c),
 snd annotations+snd coverage+snd dimensions+snd projection+snd value_rows+snd value_coverage+snd sites+snd terms+snd offsets+snd ranks+snd coverage_inner+snd dimensions_inner+snd value_coverage_inner+snd annotation_cells+snd value_cells+snd edges+snd columns+snd primal+snd potential+snd lower+snd upper+21).
Theorem memory_structural_size_work_reference c :
 fst(memory_structural_size_work c)=memory_structural_size c.
Proof.
 unfold memory_structural_size_work,memory_structural_size,collecting_rows_size,flow_size.
 rewrite !construction_length_exact,!budget_nested_exact;cbn [fst snd];lia.
Qed.
Theorem memory_structural_size_work_bound c :
 snd(memory_structural_size_work c)<=3*memory_structural_size c+42.
Proof.
 unfold memory_structural_size_work,memory_structural_size,collecting_rows_size,flow_size.
 rewrite !construction_length_exact,!budget_nested_exact;cbn [fst snd].
 cbv [memory_finite_value WordMemoryFinite.finite_word_memory] in *.
 lia.
Qed.
Definition memory_work_within_work limits c :=
 let measured : nat*nat :=memory_structural_size_work c in
 (Nat.leb (fst measured) (collecting_obligation_limit limits),S(snd measured)).
Theorem memory_work_within_work_reference limits c :
 fst(memory_work_within_work limits c)=memory_work_within limits c.
Proof. unfold memory_work_within_work,memory_work_within;cbn [fst];now rewrite memory_structural_size_work_reference. Qed.
Theorem memory_work_within_work_bound limits c :
 snd(memory_work_within_work limits c)<=3*memory_structural_size c+43.
Proof. unfold memory_work_within_work;cbn [snd];pose proof(memory_structural_size_work_bound c);lia. Qed.
Print Assumptions memory_work_within_work_reference.
Print Assumptions memory_work_within_work_bound.
