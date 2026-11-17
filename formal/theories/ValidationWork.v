(* SPDX-License-Identifier: BSD-3-Clause
   Retained component counters. Each field records the existing component's
   documented structural/invocation metric; domain and bit costs are separate. *)
From Stdlib Require Import Arith Lia.
From WcetProof Require Import InvariantDetailedWork TimingOperationWork.
Record validation_work := ValidationWorkDetails {
 validation_shape : nat;
 validation_preparation : nat;
 validation_entry_checks : nat;
 validation_pipeline : nat;
 validation_values : nat;
 validation_count_rows : nat;
 validation_timing_rows : nat;
 validation_capacity_edges : nat;
 validation_lp : nat;
 validation_pipeline_detail : invariant_local_work;
 validation_values_detail : invariant_local_work;
 validation_timing_detail : timing_operation_work
}.
(* Compatibility constructor for work with no invariant invocations. *)
Definition ValidationWork shape preparation entry pipeline values count timing capacity lp :=
 ValidationWorkDetails shape preparation entry pipeline values count timing capacity lp
 local_work_zero local_work_zero timing_operation_zero.
Definition validation_record_invariants pipeline values w :=
 ValidationWorkDetails (validation_shape w)(validation_preparation w)
 (validation_entry_checks w)(validation_pipeline w)(validation_values w)
 (validation_count_rows w)(validation_timing_rows w)(validation_capacity_edges w)(validation_lp w)
 pipeline values (validation_timing_detail w).
Definition validation_record_timing timing w :=
 ValidationWorkDetails (validation_shape w)(validation_preparation w)
 (validation_entry_checks w)(validation_pipeline w)(validation_values w)
 (validation_count_rows w)(validation_timing_rows w)(validation_capacity_edges w)(validation_lp w)
 (validation_pipeline_detail w)(validation_values_detail w)timing.
Definition validation_zero := ValidationWork 0 0 0 0 0 0 0 0 0.
Definition validation_add a b := ValidationWorkDetails
 (validation_shape a+validation_shape b)
 (validation_preparation a+validation_preparation b)
 (validation_entry_checks a+validation_entry_checks b)
 (validation_pipeline a+validation_pipeline b)
 (validation_values a+validation_values b)
 (validation_count_rows a+validation_count_rows b)
 (validation_timing_rows a+validation_timing_rows b)
 (validation_capacity_edges a+validation_capacity_edges b)
 (validation_lp a+validation_lp b)
 (local_work_add(validation_pipeline_detail a)(validation_pipeline_detail b))
 (local_work_add(validation_values_detail a)(validation_values_detail b))
 (timing_operation_add(validation_timing_detail a)(validation_timing_detail b)).
Definition validation_units w :=
 validation_shape w+validation_preparation w+validation_entry_checks w+
 validation_pipeline w+validation_values w+validation_count_rows w+
 validation_timing_rows w+validation_capacity_edges w+validation_lp w.
Lemma validation_add_units a b :
 validation_units(validation_add a b)=validation_units a+validation_units b.
Proof. unfold validation_units,validation_add;cbn;lia. Qed.
Definition validation_charge {A} work (result:A*validation_work) :=
 (fst result,validation_add work(snd result)).
Lemma validation_charge_reference A work (result:A*validation_work) :
 fst(validation_charge work result)=fst result.
Proof. reflexivity. Qed.
Lemma validation_charge_units A work (result:A*validation_work) :
 validation_units(snd(validation_charge work result))=
 validation_units work+validation_units(snd result).
Proof. apply validation_add_units. Qed.

Lemma validation_record_units pipeline values w :
 validation_units(validation_record_invariants pipeline values w)=validation_units w.
Proof. reflexivity. Qed.
