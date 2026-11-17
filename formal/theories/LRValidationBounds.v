(* SPDX-License-Identifier: BSD-3-Clause
   LR accounting reuses the local structural-validation budget. LR service
   assumptions justify analyzed time, not the checking-operation count. *)
From Stdlib Require Import List Arith Lia QArith.
From WcetProof Require Import ValidationWork ValidationPreparedBounds ValidationFiniteBounds
 LRValidationWork CfgLRBound CfgLRFinite LRLabelCharges CfgValidationWork MemoryValidationWork
 CfgFiniteCertificate MemoryPipelineFinite InvariantArray FiniteTable
 InvariantShapeWork InvariantPreparationWork TableConstructionWork.
Local Open Scope nat_scope.
Lemma cfg_lr_prepared_units_bound input theta rho c evidence project dimensions :
 validation_units(snd(cfg_lr_validation_prepared input theta rho c evidence project dimensions))<=
 1+cfg_prepared_budget(cfg_lr_validation_input input theta rho)c evidence dimensions.
Proof.
 unfold cfg_lr_validation_prepared;destruct(lr_parameters_validb theta rho 1).
 - rewrite validation_charge_units;cbn [snd].
   pose proof(cfg_validation_prepared_units_bound (cfg_lr_validation_input input theta rho)c evidence project dimensions).
   unfold validation_units at 1;cbn -[cfg_validation_prepared memory_validation_prepared cfg_prepared_budget memory_prepared_budget];lia.
 - unfold validation_units;cbn;lia.
Qed.
Lemma memory_lr_prepared_units_bound input theta rho c evidence values project dimensions :
 validation_units(snd(memory_lr_validation_prepared input theta rho c evidence values project dimensions))<=
 1+memory_prepared_budget(memory_lr_validation_input input theta rho)c evidence values dimensions.
Proof.
 unfold memory_lr_validation_prepared;destruct(lr_parameters_validb theta rho 1).
 - rewrite validation_charge_units;cbn [snd].
   pose proof(memory_validation_prepared_units_bound (memory_lr_validation_input input theta rho)c evidence values project dimensions).
   unfold validation_units at 1;cbn -[cfg_validation_prepared memory_validation_prepared cfg_prepared_budget memory_prepared_budget];lia.
 - unfold validation_units;cbn;lia.
Qed.
Theorem cfg_lr_finite_units_bound input theta rho c budget :
 (forall a d,
  fst(cfg_finite_arrays_work c)=Some a ->
  fst(finite_table_build_work(cfg_certificate_dimensions c))=Some d ->
  cfg_prepared_budget (cfg_lr_validation_input input theta rho) c (invariant_array_evidence a)(finite_table_lookup d)<=budget) ->
 validation_units(snd(cfg_lr_validation_finite input theta rho c))<=cfg_finite_overhead c+1+budget.
Proof.
 intros Hbudget.
 pose proof(cfg_finite_shape_work_bound (cfg_lr_shape_input input) c) as Hshape.
 pose proof(cfg_finite_arrays_work_bound c) as Harrays.
 pose proof(finite_table_build_work_bound _ (cfg_certificate_projection c)) as Hproject.
 pose proof(finite_table_build_work_bound _ (cfg_certificate_dimensions c)) as Hdimensions.
 unfold cfg_lr_validation_finite;cbn zeta;rewrite validation_charge_units.
 destruct(fst(cfg_finite_shape_work (cfg_lr_shape_input input) c));
 [rewrite validation_charge_units|unfold validation_units,validation_zero,cfg_finite_overhead;cbn -[cfg_finite_shape_work memory_finite_shape_work cfg_finite_arrays_work memory_finite_arrays_work memory_finite_value_arrays_work finite_table_build_work];lia].
 destruct(fst(cfg_finite_arrays_work c)) as [a|] eqn:Ha;
 destruct(fst(finite_table_build_work(cfg_certificate_projection c))) as [p|] eqn:Hp;
 destruct(fst(finite_table_build_work(cfg_certificate_dimensions c))) as [d|] eqn:Hd;
 try (unfold validation_units,validation_zero,cfg_finite_overhead;cbn -[cfg_finite_shape_work memory_finite_shape_work cfg_finite_arrays_work memory_finite_arrays_work memory_finite_value_arrays_work finite_table_build_work];lia).
 cbn [snd].
 pose proof(cfg_lr_prepared_units_bound input theta rho c (invariant_array_evidence a)
  (finite_table_value 0 p)(finite_table_lookup d)) as Hprepared.
 specialize(Hbudget a d eq_refl eq_refl).
 unfold validation_units at 1 2;cbn -[cfg_finite_shape_work memory_finite_shape_work cfg_finite_arrays_work memory_finite_arrays_work memory_finite_value_arrays_work finite_table_build_work cfg_lr_validation_prepared memory_lr_validation_prepared];unfold cfg_finite_overhead;lia.
Qed.
Theorem memory_lr_finite_units_bound input theta rho c budget :
 (forall a v d,
  fst(memory_finite_arrays_work c)=Some a ->
  fst(memory_finite_value_arrays_work c)=Some v ->
  fst(finite_table_build_work(memory_certificate_dimensions c))=Some d ->
  memory_prepared_budget (memory_lr_validation_input input theta rho) c (invariant_array_evidence a)(invariant_array_evidence v)
   (finite_table_lookup d)<=budget) ->
 validation_units(snd(memory_lr_validation_finite input theta rho c))<=memory_finite_overhead c+1+budget.
Proof.
 intros Hbudget.
 pose proof(memory_finite_shape_work_bound (memory_lr_shape_input input) c) as Hshape.
 pose proof(memory_finite_arrays_work_bound c) as Harrays.
 pose proof(memory_finite_value_arrays_work_bound c) as Hvalues.
 pose proof(finite_table_build_work_bound _ (memory_certificate_projection c)) as Hproject.
 pose proof(finite_table_build_work_bound _ (memory_certificate_dimensions c)) as Hdimensions.
 unfold memory_lr_validation_finite;cbn zeta;rewrite validation_charge_units.
 destruct(fst(memory_finite_shape_work (memory_lr_shape_input input) c));
 [rewrite validation_charge_units|unfold validation_units,validation_zero,memory_finite_overhead;cbn -[cfg_finite_shape_work memory_finite_shape_work cfg_finite_arrays_work memory_finite_arrays_work memory_finite_value_arrays_work finite_table_build_work];lia].
 destruct(fst(memory_finite_arrays_work c)) as [a|] eqn:Ha;
 destruct(fst(memory_finite_value_arrays_work c)) as [v|] eqn:Hv;
 destruct(fst(finite_table_build_work(memory_certificate_projection c))) as [p|] eqn:Hp;
 destruct(fst(finite_table_build_work(memory_certificate_dimensions c))) as [d|] eqn:Hd;
 try (unfold validation_units,validation_zero,memory_finite_overhead;cbn -[cfg_finite_shape_work memory_finite_shape_work cfg_finite_arrays_work memory_finite_arrays_work memory_finite_value_arrays_work finite_table_build_work];lia).
 cbn [snd].
 pose proof(memory_lr_prepared_units_bound input theta rho c (invariant_array_evidence a)
  (invariant_array_evidence v)(finite_table_value 0 p)(finite_table_lookup d)) as Hprepared.
 specialize(Hbudget a v d eq_refl eq_refl eq_refl).
 unfold validation_units at 1 2;cbn -[cfg_finite_shape_work memory_finite_shape_work cfg_finite_arrays_work memory_finite_arrays_work memory_finite_value_arrays_work finite_table_build_work cfg_lr_validation_prepared memory_lr_validation_prepared];unfold memory_finite_overhead;lia.
Qed.
Print Assumptions cfg_lr_finite_units_bound.
Print Assumptions memory_lr_finite_units_bound.
From WcetProof Require Import ValidationListBounds MemoryValidationListBounds LRDiagnostic.
Theorem cfg_lr_explicit_evidence_bound input theta rho c :
 validation_units(snd(cfg_lr_validation_finite input theta rho c))<=
 cfg_finite_overhead c+1+cfg_certificate_validation_budget(cfg_lr_validation_input input theta rho)c.
Proof. apply cfg_lr_finite_units_bound;intros;now apply cfg_prepared_explicit_bound. Qed.
Theorem memory_lr_explicit_evidence_bound input theta rho c :
 validation_units(snd(memory_lr_validation_finite input theta rho c))<=
 memory_finite_overhead c+1+memory_certificate_validation_budget(memory_lr_validation_input input theta rho)c.
Proof. apply memory_lr_finite_units_bound;intros;now apply memory_prepared_explicit_bound. Qed.
Definition cfg_lr_diagnostic_budget input theta rho c :=
 cfg_finite_overhead c+1+cfg_certificate_validation_budget(cfg_lr_validation_input input theta rho)c+
 cfg_certificate_validation_budget(cfg_lr_diagnostic_input input theta rho)c.
Definition memory_lr_diagnostic_budget input theta rho c :=
 memory_finite_overhead c+1+memory_certificate_validation_budget(memory_lr_validation_input input theta rho)c+
 memory_certificate_validation_budget(memory_lr_diagnostic_input input theta rho)c.
Theorem cfg_lr_diagnostic_units_bound input theta rho c :
 validation_units(snd(cfg_lr_diagnostic_finite_work input theta rho c))<=cfg_lr_diagnostic_budget input theta rho c.
Proof.
 pose proof(cfg_lr_explicit_evidence_bound input theta rho c) as Ha.
 pose proof(cfg_validation_explicit_evidence_bound (cfg_lr_diagnostic_input input theta rho)c) as Hf.
 unfold cfg_lr_diagnostic_finite_work;cbn zeta;rewrite validation_charge_units.
 destruct(fst(cfg_lr_validation_finite input theta rho c));cbn [snd];unfold cfg_lr_diagnostic_budget;
 [change (validation_units validation_zero) with 0|];lia.
Qed.
Theorem memory_lr_diagnostic_units_bound input theta rho c :
 validation_units(snd(memory_lr_diagnostic_finite_work input theta rho c))<=memory_lr_diagnostic_budget input theta rho c.
Proof.
 pose proof(memory_lr_explicit_evidence_bound input theta rho c) as Ha.
 pose proof(memory_validation_explicit_evidence_bound (memory_lr_diagnostic_input input theta rho)c) as Hf.
 unfold memory_lr_diagnostic_finite_work;cbn zeta;rewrite validation_charge_units.
 destruct(fst(memory_lr_validation_finite input theta rho c));cbn [snd];unfold memory_lr_diagnostic_budget;
 [change (validation_units validation_zero) with 0|];lia.
Qed.
Print Assumptions cfg_lr_diagnostic_units_bound.
Print Assumptions memory_lr_diagnostic_units_bound.
