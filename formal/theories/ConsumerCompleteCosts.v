(* SPDX-License-Identifier: BSD-3-Clause
   Complete parameterized operation model. Count/admission prices pay for
   callback calculations using proved conservative retained-counter bounds.
   This is not a theorem about arithmetic bit complexity or OCaml wall time. *)
From Stdlib Require Import Arith Lia.
From WcetProof Require Import CountValidationCosts AdmissionCalculationCosts AdmissionValidationCosts
 TimingValidationCosts ValidationCostModel ValidationWork ConsumerWork.
Definition consumer_complete_units pp vp tp count_price admission_price w :=
 consumer_all_priced_units pp vp tp w+
 validation_count_calculation_cost count_price(consumer_validation w)+
 validation_admission_cost admission_price(consumer_validation w).
Lemma consumer_residual_cost_bound cp ap w :
 validation_count_calculation_cost cp(consumer_validation w)+
 validation_admission_cost ap(consumer_validation w)<=
 (cp+ap)*consumer_units w.
Proof.
 unfold validation_count_calculation_cost,validation_admission_cost,
 consumer_units,validation_units;nia.
Qed.
Theorem consumer_complete_lift pp vp tp cp ap w structural domains :
 consumer_units w<=structural ->
 consumer_all_priced_units pp vp tp w<=structural+domains ->
 consumer_complete_units pp vp tp cp ap w<=
 (1+cp+ap)*structural+domains.
Proof.
 intros Hs Hd;pose proof(consumer_residual_cost_bound cp ap w).
 unfold consumer_complete_units;nia.
Qed.
Lemma consumer_complete_add pp vp tp cp ap a b :
 consumer_complete_units pp vp tp cp ap(consumer_add a b)=
 consumer_complete_units pp vp tp cp ap a+consumer_complete_units pp vp tp cp ap b.
Proof.
 unfold consumer_complete_units,consumer_all_priced_units,consumer_priced_units,
 consumer_timing_cost;cbn [consumer_add consumer_validation].
 rewrite validation_count_calculation_add,validation_admission_cost_add,
 validation_invariant_cost_add,validation_timing_cost_add.
 unfold consumer_units;cbn [consumer_add consumer_documents consumer_decoding
 consumer_budget consumer_binding consumer_validation];rewrite validation_add_units;lia.
Qed.
Print Assumptions consumer_complete_lift.
