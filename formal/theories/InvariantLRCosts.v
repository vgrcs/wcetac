(* SPDX-License-Identifier: BSD-3-Clause
   LR reuses the local structural checks. Failed LR validation may execute
   a second diagnostic pass; its invariant invocations are retained too. *)
From Stdlib Require Import List Arith Lia QArith.
From WcetProof Require Import InvariantFiniteCosts InvariantInstanceCosts
 InvariantCostModel ValidationCostModel ValidationWork CfgValidationWork MemoryValidationWork
 CfgFiniteCertificate MemoryPipelineFinite Invariant InvariantArray InvariantPreparationWork
 InvariantShapeWork TableConstructionWork FiniteTable LRValidationWork LRLabelCharges
 CfgLRBound CfgLRFinite MemoryLRIndexed LRDiagnostic CfgComponentResult.
Theorem cfg_lr_prepared_invariant_cost_bound pp vp input theta rho certificate evidence project dimensions :
 validation_invariant_cost pp vp(snd(cfg_lr_validation_prepared input theta rho certificate evidence project dimensions))<=
 invariant_priced_budget pp evidence+cfg_value_priced_budget vp certificate.
Proof.
 unfold cfg_lr_validation_prepared;destruct(lr_parameters_validb theta rho 1%Q).
 - rewrite validation_charge_invariant_cost,validation_plain_cost;cbn [Nat.add snd].
   apply cfg_prepared_invariant_cost_bound.
 - cbn [snd];rewrite validation_plain_cost;apply Nat.le_0_l.
Qed.
Theorem cfg_lr_finite_invariant_cost_bound pp vp input theta rho c :
 validation_invariant_cost pp vp(snd(cfg_lr_validation_finite input theta rho c))<=cfg_certificate_invariant_budget pp vp c.
Proof.
 unfold cfg_lr_validation_finite;cbn zeta;rewrite validation_charge_invariant_cost,validation_plain_cost;cbn [Nat.add].
 destruct(fst(cfg_finite_shape_work (cfg_lr_shape_input input) c));
 [rewrite validation_charge_invariant_cost,validation_plain_cost;cbn [Nat.add]|cbn [snd];unfold validation_zero;rewrite validation_plain_cost;apply Nat.le_0_l].
 destruct(fst(cfg_finite_arrays_work c))as[a|]eqn:Ha;
 destruct(fst(finite_table_build_work(cfg_certificate_projection c)))as[p|]eqn:Hp;
 destruct(fst(finite_table_build_work(cfg_certificate_dimensions c)))as[d|]eqn:Hd;
 try(cbn [snd];unfold validation_zero;rewrite validation_plain_cost;apply Nat.le_0_l).
 cbn [snd].
 eapply Nat.le_trans;[apply cfg_lr_prepared_invariant_cost_bound|].
 unfold cfg_certificate_invariant_budget.
 cbv [CfgLocalClosure.cfg_annotation MemoryPipelineClosure.memory_annotation AssemblyMemoryCFG.memory_cfg_annotation WordMemoryFinite.finite_word_memory].
 rewrite (translated_invariant_priced_budget pp _ _ _ _ _ _ _ Ha);reflexivity.
Qed.
Theorem memory_lr_prepared_invariant_cost_bound pp vp input theta rho certificate evidence values project dimensions :
 validation_invariant_cost pp vp(snd(memory_lr_validation_prepared input theta rho certificate evidence values project dimensions))<=
 invariant_priced_budget pp evidence+invariant_priced_budget vp values.
Proof.
 unfold memory_lr_validation_prepared;destruct(lr_parameters_validb theta rho 1%Q).
 - rewrite validation_charge_invariant_cost,validation_plain_cost;cbn [Nat.add snd].
   apply memory_prepared_invariant_cost_bound.
 - cbn [snd];rewrite validation_plain_cost;apply Nat.le_0_l.
Qed.
Theorem memory_lr_finite_invariant_cost_bound pp vp input theta rho c :
 validation_invariant_cost pp vp(snd(memory_lr_validation_finite input theta rho c))<=memory_certificate_invariant_budget pp vp c.
Proof.
 unfold memory_lr_validation_finite;cbn zeta;rewrite validation_charge_invariant_cost,validation_plain_cost;cbn [Nat.add].
 destruct(fst(memory_finite_shape_work (memory_lr_shape_input input) c));
 [rewrite validation_charge_invariant_cost,validation_plain_cost;cbn [Nat.add]|cbn [snd];unfold validation_zero;rewrite validation_plain_cost;apply Nat.le_0_l].
 destruct(fst(memory_finite_arrays_work c))as[a|]eqn:Ha;
 destruct(fst(memory_finite_value_arrays_work c))as[v|]eqn:Hv;
 destruct(fst(finite_table_build_work(memory_certificate_projection c)))as[p|]eqn:Hp;
 destruct(fst(finite_table_build_work(memory_certificate_dimensions c)))as[d|]eqn:Hd;
 try(cbn [snd];unfold validation_zero;rewrite validation_plain_cost;apply Nat.le_0_l).
 cbn [snd].
 eapply Nat.le_trans;[apply memory_lr_prepared_invariant_cost_bound|].
 unfold memory_certificate_invariant_budget.
 pose proof(translated_invariant_priced_budget pp _ _ _ _ _ _ _ Ha)as Hpa.
 pose proof(translated_invariant_priced_budget vp _ _ _ _ _ _ _ Hv)as Hpv.
 cbv [CfgLocalClosure.cfg_annotation MemoryPipelineClosure.memory_annotation AssemblyMemoryCFG.memory_cfg_annotation WordMemoryFinite.finite_word_memory] in Hpa,Hpv |- *.
 rewrite Hpa,Hpv;reflexivity.
Qed.

Theorem cfg_lr_diagnostic_invariant_cost_bound pp vp input theta rho c :
 validation_invariant_cost pp vp(snd(cfg_lr_diagnostic_finite_work input theta rho c))<=
 2*cfg_certificate_invariant_budget pp vp c.
Proof.
 pose proof(cfg_lr_finite_invariant_cost_bound pp vp input theta rho c)as Ha.
 pose proof(cfg_finite_invariant_cost_bound pp vp(cfg_lr_diagnostic_input input theta rho)c)as Hb.
 unfold cfg_lr_diagnostic_finite_work;cbn zeta;rewrite validation_charge_invariant_cost.
 destruct(fst(cfg_lr_validation_finite input theta rho c));cbn [snd];
 [unfold validation_zero;rewrite validation_plain_cost|];lia.
Qed.
Print Assumptions cfg_lr_diagnostic_invariant_cost_bound.

Theorem memory_lr_diagnostic_invariant_cost_bound pp vp input theta rho c :
 validation_invariant_cost pp vp(snd(memory_lr_diagnostic_finite_work input theta rho c))<=
 2*memory_certificate_invariant_budget pp vp c.
Proof.
 pose proof(memory_lr_finite_invariant_cost_bound pp vp input theta rho c)as Ha.
 pose proof(memory_finite_invariant_cost_bound pp vp(memory_lr_diagnostic_input input theta rho)c)as Hb.
 unfold memory_lr_diagnostic_finite_work;cbn zeta;rewrite validation_charge_invariant_cost.
 destruct(fst(memory_lr_validation_finite input theta rho c));cbn [snd];
 [unfold validation_zero;rewrite validation_plain_cost|];lia.
Qed.
Print Assumptions memory_lr_diagnostic_invariant_cost_bound.
