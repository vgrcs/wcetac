(* SPDX-License-Identifier: BSD-3-Clause
   Shape scans and admission invocations. Admission internals, scalar comparison
   and arithmetic bit costs are separate; no constant-time domain claim. *)
From Stdlib Require Import List Bool Arith Lia.
From WcetProof Require Import CountListWork ArrayConstructionWork
 CfgFiniteCertificate MemoryPipelineFinite LocalMachineProgram.
Definition admission_list_work {A} (predicate:A->bool) rows :=
 count_list_check_work (fun row=>(predicate row,1)) rows.
Lemma admission_list_reference A (predicate:A->bool) rows :
 fst(admission_list_work predicate rows)=forallb predicate rows.
Proof. apply count_list_check_reference. Qed.
Lemma admission_list_bound A (predicate:A->bool) rows :
 snd(admission_list_work predicate rows)<=2*List.length rows+1.
Proof.
 unfold admission_list_work. pose proof(count_list_check_bound (fun row=>(predicate row,1)) rows) as H.
 assert(count_list_local_work (fun row=>(predicate row,1)) rows=List.length rows).
 { clear H. induction rows; cbn in *; lia. } rewrite H0 in H; lia.
Qed.
Definition cfg_finite_shape_work input c :=
 let annotations:=construction_length (cfg_certificate_annotations c) in
 let coverage:=construction_length (cfg_certificate_coverage c) in
 let dimensions:=construction_length (cfg_certificate_dimensions c) in
 let projection:=construction_length (cfg_certificate_projection c) in
 let admitted:=admission_list_work (fun a=>cfg_finite_value_admitted (fst a)) (cfg_certificate_annotations c) in
 let values_admitted:=admission_list_work cfg_finite_value_admitted (cfg_certificate_value_rows c) in
 (Nat.eqb (fst coverage) (fst annotations) &&
  Nat.eqb (fst dimensions) (fst annotations) &&
  Nat.eqb (fst projection) (fst annotations) &&
  Nat.ltb (cfg_certificate_entry c) (fst annotations) &&
  fst admitted &&
  cfg_finite_value_admitted (cfg_input_region input) &&
  cfg_finite_value_admitted (cfg_certificate_value_initial c) &&
  fst values_admitted &&
  local_machine_parameters_admitted (cfg_input_parameters input),
  snd annotations + snd coverage + snd dimensions + snd projection + snd admitted + snd values_admitted + 18).
Theorem cfg_finite_shape_work_reference input c :
 fst(cfg_finite_shape_work input c)=cfg_finite_shape input c.
Proof.
 unfold cfg_finite_shape_work,cfg_finite_shape.
 rewrite !construction_length_exact, !admission_list_reference; reflexivity.
Qed.
Theorem cfg_finite_shape_work_bound input c :
 snd(cfg_finite_shape_work input c)<= List.length (cfg_certificate_annotations c) + List.length (cfg_certificate_coverage c) + List.length (cfg_certificate_dimensions c) + List.length (cfg_certificate_projection c) + 2*List.length (cfg_certificate_annotations c) + 2*List.length (cfg_certificate_value_rows c) + 24.
Proof.
 unfold cfg_finite_shape_work; rewrite !construction_length_exact; cbn [fst snd].
 pose proof(admission_list_bound _ (fun a=>cfg_finite_value_admitted (fst a)) (cfg_certificate_annotations c)).
 pose proof(admission_list_bound _ cfg_finite_value_admitted (cfg_certificate_value_rows c)). lia.
Qed.
Print Assumptions cfg_finite_shape_work_reference.
Print Assumptions cfg_finite_shape_work_bound.
Definition memory_finite_shape_work input c :=
 let annotations:=construction_length (memory_certificate_annotations c) in
 let coverage:=construction_length (memory_certificate_coverage c) in
 let dimensions:=construction_length (memory_certificate_dimensions c) in
 let projection:=construction_length (memory_certificate_projection c) in
 let value_rows:=construction_length (memory_certificate_value_rows c) in
 let value_coverage:=construction_length (memory_certificate_value_coverage c) in
 let admitted:=admission_list_work (fun a=>memory_finite_value_admitted (fst a)) (memory_certificate_annotations c) in
 let values_admitted:=admission_list_work memory_finite_value_admitted (memory_certificate_value_rows c) in
 (Nat.eqb (fst coverage) (fst annotations) &&
  Nat.eqb (fst dimensions) (fst annotations) &&
  Nat.eqb (fst projection) (fst annotations) &&
  Nat.ltb (memory_certificate_entry c) (fst annotations) &&
  Nat.eqb (fst value_coverage) (fst value_rows) &&
  Nat.ltb (memory_certificate_value_entry c) (fst value_rows) &&
  fst admitted &&
  memory_finite_value_admitted (memory_input_region input) &&
  fst values_admitted &&
  local_machine_parameters_admitted (memory_input_parameters input),
  snd annotations + snd coverage + snd dimensions + snd projection + snd value_rows + snd value_coverage + snd admitted + snd values_admitted + 20).
Theorem memory_finite_shape_work_reference input c :
 fst(memory_finite_shape_work input c)=memory_finite_shape input c.
Proof.
 unfold memory_finite_shape_work,memory_finite_shape.
 rewrite !construction_length_exact, !admission_list_reference; reflexivity.
Qed.
Theorem memory_finite_shape_work_bound input c :
 snd(memory_finite_shape_work input c)<= List.length (memory_certificate_annotations c) + List.length (memory_certificate_coverage c) + List.length (memory_certificate_dimensions c) + List.length (memory_certificate_projection c) + List.length (memory_certificate_value_rows c) + List.length (memory_certificate_value_coverage c) + 2*List.length (memory_certificate_annotations c) + 2*List.length (memory_certificate_value_rows c) + 28.
Proof.
 unfold memory_finite_shape_work; rewrite !construction_length_exact; cbn [fst snd].
 pose proof(admission_list_bound _ (fun a=>memory_finite_value_admitted (fst a)) (memory_certificate_annotations c)).
 pose proof(admission_list_bound _ memory_finite_value_admitted (memory_certificate_value_rows c)). lia.
Qed.
Print Assumptions memory_finite_shape_work_reference.
Print Assumptions memory_finite_shape_work_bound.
