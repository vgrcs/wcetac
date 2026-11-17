(* SPDX-License-Identifier: BSD-3-Clause
   Outer finite-consumer composition. The prepared budget is supplied as a
   specification bound, never as certificate authority or executable evidence.
   Domain callback internals and arithmetic bit costs remain separate. *)
From Stdlib Require Import List Arith Lia.
From WcetProof Require Import ValidationWork ValidationPreparedBounds
 CfgValidationWork MemoryValidationWork CfgFiniteCertificate MemoryPipelineFinite
 InvariantArray FiniteTable InvariantShapeWork InvariantPreparationWork
 TableConstructionWork.
Local Open Scope nat_scope.
Definition cfg_finite_overhead c :=
 10*length(cfg_certificate_annotations c)+7*length(cfg_certificate_coverage c)+
 6*length(cfg_certificate_dimensions c)+6*length(cfg_certificate_projection c)+
 2*length(cfg_certificate_value_rows c)+40.
Definition memory_finite_overhead c :=
 10*length(memory_certificate_annotations c)+7*length(memory_certificate_coverage c)+
 6*length(memory_certificate_dimensions c)+6*length(memory_certificate_projection c)+
 10*length(memory_certificate_value_rows c)+7*length(memory_certificate_value_coverage c)+54.
Theorem cfg_validation_finite_units_bound input c budget :
 (forall a d,
  fst(cfg_finite_arrays_work c)=Some a ->
  fst(finite_table_build_work(cfg_certificate_dimensions c))=Some d ->
  cfg_prepared_budget input c (invariant_array_evidence a)(finite_table_lookup d)<=budget) ->
 validation_units(snd(cfg_validation_finite input c))<=cfg_finite_overhead c+budget.
Proof.
 intros Hbudget.
 pose proof(cfg_finite_shape_work_bound input c) as Hshape.
 pose proof(cfg_finite_arrays_work_bound c) as Harrays.
 pose proof(finite_table_build_work_bound _ (cfg_certificate_projection c)) as Hproject.
 pose proof(finite_table_build_work_bound _ (cfg_certificate_dimensions c)) as Hdimensions.
 unfold cfg_validation_finite;cbn zeta;rewrite validation_charge_units.
 destruct(fst(cfg_finite_shape_work input c));
 [rewrite validation_charge_units|unfold validation_units,validation_zero,cfg_finite_overhead;cbn -[cfg_finite_shape_work memory_finite_shape_work cfg_finite_arrays_work memory_finite_arrays_work memory_finite_value_arrays_work finite_table_build_work];lia].
 destruct(fst(cfg_finite_arrays_work c)) as [a|] eqn:Ha;
 destruct(fst(finite_table_build_work(cfg_certificate_projection c))) as [p|] eqn:Hp;
 destruct(fst(finite_table_build_work(cfg_certificate_dimensions c))) as [d|] eqn:Hd;
 try (unfold validation_units,validation_zero,cfg_finite_overhead;cbn -[cfg_finite_shape_work memory_finite_shape_work cfg_finite_arrays_work memory_finite_arrays_work memory_finite_value_arrays_work finite_table_build_work];lia).
 cbn [snd].
 pose proof(cfg_validation_prepared_units_bound input c (invariant_array_evidence a)
  (finite_table_value 0 p)(finite_table_lookup d)) as Hprepared.
 specialize(Hbudget a d eq_refl eq_refl).
 unfold validation_units at 1 2;cbn -[cfg_finite_shape_work memory_finite_shape_work cfg_finite_arrays_work memory_finite_arrays_work memory_finite_value_arrays_work finite_table_build_work cfg_validation_prepared memory_validation_prepared];unfold cfg_finite_overhead;lia.
Qed.
Theorem memory_validation_finite_units_bound input c budget :
 (forall a v d,
  fst(memory_finite_arrays_work c)=Some a ->
  fst(memory_finite_value_arrays_work c)=Some v ->
  fst(finite_table_build_work(memory_certificate_dimensions c))=Some d ->
  memory_prepared_budget input c (invariant_array_evidence a)(invariant_array_evidence v)
   (finite_table_lookup d)<=budget) ->
 validation_units(snd(memory_validation_finite input c))<=memory_finite_overhead c+budget.
Proof.
 intros Hbudget.
 pose proof(memory_finite_shape_work_bound input c) as Hshape.
 pose proof(memory_finite_arrays_work_bound c) as Harrays.
 pose proof(memory_finite_value_arrays_work_bound c) as Hvalues.
 pose proof(finite_table_build_work_bound _ (memory_certificate_projection c)) as Hproject.
 pose proof(finite_table_build_work_bound _ (memory_certificate_dimensions c)) as Hdimensions.
 unfold memory_validation_finite;cbn zeta;rewrite validation_charge_units.
 destruct(fst(memory_finite_shape_work input c));
 [rewrite validation_charge_units|unfold validation_units,validation_zero,memory_finite_overhead;cbn -[cfg_finite_shape_work memory_finite_shape_work cfg_finite_arrays_work memory_finite_arrays_work memory_finite_value_arrays_work finite_table_build_work];lia].
 destruct(fst(memory_finite_arrays_work c)) as [a|] eqn:Ha;
 destruct(fst(memory_finite_value_arrays_work c)) as [v|] eqn:Hv;
 destruct(fst(finite_table_build_work(memory_certificate_projection c))) as [p|] eqn:Hp;
 destruct(fst(finite_table_build_work(memory_certificate_dimensions c))) as [d|] eqn:Hd;
 try (unfold validation_units,validation_zero,memory_finite_overhead;cbn -[cfg_finite_shape_work memory_finite_shape_work cfg_finite_arrays_work memory_finite_arrays_work memory_finite_value_arrays_work finite_table_build_work];lia).
 cbn [snd].
 pose proof(memory_validation_prepared_units_bound input c (invariant_array_evidence a)
  (invariant_array_evidence v)(finite_table_value 0 p)(finite_table_lookup d)) as Hprepared.
 specialize(Hbudget a v d eq_refl eq_refl eq_refl).
 unfold validation_units at 1 2;cbn -[cfg_finite_shape_work memory_finite_shape_work cfg_finite_arrays_work memory_finite_arrays_work memory_finite_value_arrays_work finite_table_build_work cfg_validation_prepared memory_validation_prepared];unfold memory_finite_overhead;lia.
Qed.
Print Assumptions cfg_validation_finite_units_bound.
Print Assumptions memory_validation_finite_units_bound.
