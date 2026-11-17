(* SPDX-License-Identifier: BSD-3-Clause
   Concrete preparation adapters. Translation callback internals remain domain
   costs; list traversal, table initialization and writes are counted here. *)
From Stdlib Require Import List.
From WcetProof Require Import TableConstructionWork CfgFiniteCertificate MemoryPipelineFinite.
Definition cfg_finite_arrays_work certificate :=
 translated_invariant_array_work (fun a=>(cfg_finite_value_meaning(fst a),snd a))
 (cfg_certificate_entry certificate) (cfg_certificate_annotations certificate) (cfg_certificate_coverage certificate).
Definition memory_finite_arrays_work certificate :=
 translated_invariant_array_work (fun a=>(memory_finite_value_meaning(fst a),snd a))
 (memory_certificate_entry certificate) (memory_certificate_annotations certificate) (memory_certificate_coverage certificate).
Definition memory_finite_value_arrays_work certificate :=
 translated_invariant_array_work memory_finite_value_meaning
 (memory_certificate_value_entry certificate) (memory_certificate_value_rows certificate) (memory_certificate_value_coverage certificate).
Theorem cfg_finite_arrays_work_reference c : fst(cfg_finite_arrays_work c)=cfg_finite_arrays c.
Proof. apply translated_invariant_array_work_reference. Qed.
Theorem memory_finite_arrays_work_reference c : fst(memory_finite_arrays_work c)=memory_finite_arrays c.
Proof. apply translated_invariant_array_work_reference. Qed.
Theorem memory_finite_value_arrays_work_reference c : fst(memory_finite_value_arrays_work c)=memory_finite_value_arrays c.
Proof. apply translated_invariant_array_work_reference. Qed.
Theorem cfg_finite_arrays_work_bound c :
 snd(cfg_finite_arrays_work c)<=7*List.length(cfg_certificate_annotations c)+6*List.length(cfg_certificate_coverage c)+10.
Proof. apply translated_invariant_array_work_bound. Qed.
Theorem memory_finite_arrays_work_bound c :
 snd(memory_finite_arrays_work c)<=7*List.length(memory_certificate_annotations c)+6*List.length(memory_certificate_coverage c)+10.
Proof. apply translated_invariant_array_work_bound. Qed.
Theorem memory_finite_value_arrays_work_bound c :
 snd(memory_finite_value_arrays_work c)<=7*List.length(memory_certificate_value_rows c)+6*List.length(memory_certificate_value_coverage c)+10.
Proof. apply translated_invariant_array_work_bound. Qed.
