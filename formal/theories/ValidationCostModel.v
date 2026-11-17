(* SPDX-License-Identifier: BSD-3-Clause
   Explicit additional prices for invariant operations retained on the executed
   consumer path. Prices are supplied cost-model parameters, not an assertion
   that domain operations or arbitrary-precision arithmetic are constant time. *)
From Stdlib Require Import Arith Lia.
From WcetProof Require Import InvariantDetailedWork InvariantCostModel
 ValidationWork ConsumerWork.
Definition validation_invariant_cost pipeline_prices value_prices w :=
 invariant_weighted_cost pipeline_prices(validation_pipeline_detail w)+
 invariant_weighted_cost value_prices(validation_values_detail w).
Definition validation_priced_units pipeline_prices value_prices w :=
 validation_units w+validation_invariant_cost pipeline_prices value_prices w.
Definition consumer_priced_units pipeline_prices value_prices w :=
 consumer_units w+validation_invariant_cost pipeline_prices value_prices(consumer_validation w).
Lemma invariant_zero_cost prices : invariant_weighted_cost prices local_work_zero=0.
Proof. unfold invariant_weighted_cost,local_work_zero;cbn;lia. Qed.
Lemma validation_plain_cost pp vp a b c d e f g h i :
 validation_invariant_cost pp vp(ValidationWork a b c d e f g h i)=0.
Proof. unfold validation_invariant_cost;cbn [ValidationWork validation_pipeline_detail validation_values_detail];rewrite !invariant_zero_cost;reflexivity. Qed.
Lemma validation_invariant_cost_add pp vp a b :
 validation_invariant_cost pp vp(validation_add a b)=
 validation_invariant_cost pp vp a+validation_invariant_cost pp vp b.
Proof. unfold validation_invariant_cost;cbn [validation_add validation_pipeline_detail validation_values_detail];rewrite !invariant_weighted_add;lia. Qed.
Lemma validation_priced_add pp vp a b :
 validation_priced_units pp vp(validation_add a b)=
 validation_priced_units pp vp a+validation_priced_units pp vp b.
Proof. unfold validation_priced_units;rewrite validation_add_units,validation_invariant_cost_add;lia. Qed.
Lemma validation_priced_charge pp vp A work (result:A*validation_work) :
 validation_priced_units pp vp(snd(validation_charge work result))=
 validation_priced_units pp vp work+validation_priced_units pp vp(snd result).
Proof. apply validation_priced_add. Qed.
Lemma consumer_priced_charge pp vp A work (result:A*consumer_work) :
 consumer_priced_units pp vp(snd(consumer_charge work result))=
 consumer_priced_units pp vp work+consumer_priced_units pp vp(snd result).
Proof.
 unfold consumer_priced_units;rewrite consumer_charge_units.
 cbn [consumer_charge consumer_add snd consumer_validation];rewrite validation_invariant_cost_add;lia.
Qed.
Lemma validation_record_cost pp vp pipeline values w :
 validation_invariant_cost pp vp(validation_record_invariants pipeline values w)=
 invariant_weighted_cost pp pipeline+invariant_weighted_cost vp values.
Proof. reflexivity. Qed.
Print Assumptions consumer_priced_charge.

Lemma validation_timing_preserves_invariant_cost pp vp timing w :
 validation_invariant_cost pp vp(validation_record_timing timing w)=validation_invariant_cost pp vp w.
Proof. reflexivity. Qed.
