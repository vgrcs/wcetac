(* SPDX-License-Identifier: BSD-3-Clause
   Invariant invocation prices through immutable array construction and every
   failure branch of the finite consumers. Budgets use explicit evidence. *)
From Stdlib Require Import List Arith Lia.
From WcetProof Require Import InvariantInstanceCosts InvariantCostModel ValidationCostModel
 ValidationWork CfgValidationWork MemoryValidationWork CfgFiniteCertificate MemoryPipelineFinite
 Invariant InvariantArray InvariantPreparationWork InvariantShapeWork
 TableConstructionWork FiniteTable CollectingFinite CountArray.
Lemma translated_invariant_priced_budget prices A B (translate:A->B) entry rows refs arrays :
 fst(translated_invariant_array_work translate entry rows refs)=Some arrays ->
 invariant_priced_budget prices(invariant_array_evidence arrays)=invariant_list_priced_budget prices rows refs.
Proof.
 rewrite translated_invariant_array_work_reference;intro H.
 pose proof(@invariant_array_of_lists_lengths B entry(map translate rows)refs arrays H)as[Hl _].
 pose proof(@invariant_array_of_lists_slots B entry(map translate rows)refs arrays H)as Hs.
 unfold invariant_priced_budget,invariant_list_priced_budget.
 change (invariant_initial_price prices+invariant_row_price prices*count_array_length(invariant_array_annotations arrays)+
 invariant_reference_price prices*invariant_array_coverage_slots arrays=
 invariant_initial_price prices+invariant_row_price prices*length rows+invariant_reference_price prices*invariant_list_coverage_slots refs).
 rewrite Hl,Hs,length_map;reflexivity.
Qed.
Definition cfg_certificate_invariant_budget pp vp c :=
 invariant_list_priced_budget pp(cfg_certificate_annotations c)(cfg_certificate_coverage c)+
 cfg_value_priced_budget vp c.
Definition memory_certificate_invariant_budget pp vp c :=
 invariant_list_priced_budget pp(memory_certificate_annotations c)(memory_certificate_coverage c)+
 invariant_list_priced_budget vp(memory_certificate_value_rows c)(memory_certificate_value_coverage c).
Theorem cfg_finite_invariant_cost_bound pp vp input c :
 validation_invariant_cost pp vp(snd(cfg_validation_finite input c))<=cfg_certificate_invariant_budget pp vp c.
Proof.
 unfold cfg_validation_finite;cbn zeta;rewrite validation_charge_invariant_cost,validation_plain_cost;cbn [Nat.add].
 destruct(fst(cfg_finite_shape_work input c));
 [rewrite validation_charge_invariant_cost,validation_plain_cost;cbn [Nat.add]|cbn [snd];unfold validation_zero;rewrite validation_plain_cost;apply Nat.le_0_l].
 destruct(fst(cfg_finite_arrays_work c))as[a|]eqn:Ha;
 destruct(fst(finite_table_build_work(cfg_certificate_projection c)))as[p|]eqn:Hp;
 destruct(fst(finite_table_build_work(cfg_certificate_dimensions c)))as[d|]eqn:Hd;
 try(cbn [snd];unfold validation_zero;rewrite validation_plain_cost;apply Nat.le_0_l).
 cbn [snd].
 eapply Nat.le_trans;[apply cfg_prepared_invariant_cost_bound|].
 unfold cfg_certificate_invariant_budget.
 cbv [CfgLocalClosure.cfg_annotation MemoryPipelineClosure.memory_annotation AssemblyMemoryCFG.memory_cfg_annotation WordMemoryFinite.finite_word_memory].
 rewrite (translated_invariant_priced_budget pp _ _ _ _ _ _ _ Ha);reflexivity.
Qed.
Theorem memory_finite_invariant_cost_bound pp vp input c :
 validation_invariant_cost pp vp(snd(memory_validation_finite input c))<=memory_certificate_invariant_budget pp vp c.
Proof.
 unfold memory_validation_finite;cbn zeta;rewrite validation_charge_invariant_cost,validation_plain_cost;cbn [Nat.add].
 destruct(fst(memory_finite_shape_work input c));
 [rewrite validation_charge_invariant_cost,validation_plain_cost;cbn [Nat.add]|cbn [snd];unfold validation_zero;rewrite validation_plain_cost;apply Nat.le_0_l].
 destruct(fst(memory_finite_arrays_work c))as[a|]eqn:Ha;
 destruct(fst(memory_finite_value_arrays_work c))as[v|]eqn:Hv;
 destruct(fst(finite_table_build_work(memory_certificate_projection c)))as[p|]eqn:Hp;
 destruct(fst(finite_table_build_work(memory_certificate_dimensions c)))as[d|]eqn:Hd;
 try(cbn [snd];unfold validation_zero;rewrite validation_plain_cost;apply Nat.le_0_l).
 cbn [snd].
 eapply Nat.le_trans;[apply memory_prepared_invariant_cost_bound|].
 unfold memory_certificate_invariant_budget.
 pose proof(translated_invariant_priced_budget pp _ _ _ _ _ _ _ Ha)as Hpa.
 pose proof(translated_invariant_priced_budget vp _ _ _ _ _ _ _ Hv)as Hpv.
 cbv [CfgLocalClosure.cfg_annotation MemoryPipelineClosure.memory_annotation AssemblyMemoryCFG.memory_cfg_annotation WordMemoryFinite.finite_word_memory] in Hpa,Hpv |- *.
 rewrite Hpa,Hpv;reflexivity.
Qed.
Print Assumptions cfg_finite_invariant_cost_bound.
Print Assumptions memory_finite_invariant_cost_bound.
