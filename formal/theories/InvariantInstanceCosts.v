(* SPDX-License-Identifier: BSD-3-Clause
   Domain-cost instances for the invariant checks actually used by CFG
   validation. All annotation states and invalid evidence are covered. *)
From Stdlib Require Import List Arith Lia.
From WcetProof Require Import InvariantCostModel ValidationCostModel
 InvariantDetailedWork InvariantArray Invariant CountArray TableConstructionWork
 CfgComponentResult CountQueryPreparation CountDiagnosticPreparation
 AssemblyOrderIndexed CfgValidationWork MemoryValidationWork
 CfgFiniteCertificate MemoryPipelineFinite CfgLocalClosure MemoryPipelineClosure
 MemoryPipelineDiagnostic AssemblyMemoryCFG ModelPreparationWork ArrayConstructionWork
 ValidationWork.
Definition invariant_priced_budget prices {A} (evidence:invariant_evidence A) :=
 invariant_initial_price prices+invariant_row_price prices*annotation_count evidence+
 invariant_reference_price prices*coverage_slots_for evidence(seq 0(annotation_count evidence)).
Definition invariant_list_priced_budget prices {A} (rows:list A) refs :=
 invariant_initial_price prices+invariant_row_price prices*length rows+
 invariant_reference_price prices*invariant_list_coverage_slots refs.
Lemma invariant_array_priced_bound prices P A (ops:invariant_interface P A)p arrays :
 invariant_weighted_cost prices(snd(invariant_array_detailed ops p arrays))<=
 invariant_priced_budget prices(invariant_array_evidence arrays).
Proof.
 unfold invariant_array_detailed;destruct(invariant_array_shape_ok arrays);
 [apply invariant_weighted_bound|rewrite invariant_zero_cost;apply Nat.le_0_l].
Qed.
Lemma cfg_count_invariant_priced_bound prices program exit initial rows entry refs sites terms offsets upper ranks cap :
 invariant_weighted_cost prices(snd(fst(cfg_count_queries_prepared program exit initial rows entry refs sites terms offsets upper ranks cap)))<=
 invariant_list_priced_budget prices rows refs.
Proof.
 rewrite cfg_count_queries_result,cfg_count_result_prepared_reference.
 unfold cfg_count_result_detailed;cbn zeta.
 rewrite invariant_array_of_lists_work_reference.
 destruct(Nat.eqb _ _);[|rewrite invariant_zero_cost;apply Nat.le_0_l].
 destruct(invariant_array_of_lists entry rows refs)as[arrays|]eqn:Ha;
 [|rewrite invariant_zero_cost;apply Nat.le_0_l].
 cbn [snd].
 pose proof(invariant_array_priced_bound prices _ _ (order_indexed_ops program exit initial)tt arrays)as H.
 change (invariant_weighted_cost prices(snd(invariant_array_detailed(order_indexed_ops program exit initial)tt arrays))<=
 invariant_initial_price prices+invariant_row_price prices*count_array_length(invariant_array_annotations arrays)+
 invariant_reference_price prices*invariant_array_coverage_slots arrays) in H.
 destruct(@invariant_array_of_lists_lengths _ entry rows refs arrays Ha)as[Hl _].
 rewrite Hl,(@invariant_array_of_lists_slots _ entry rows refs arrays Ha)in H;exact H.
Qed.
Lemma memory_count_invariant_priced_bound prices p evidence sites terms offsets upper ranks cap :
 invariant_weighted_cost prices(snd(fst(memory_count_queries_prepared p evidence sites terms offsets upper ranks cap)))<=
 invariant_priced_budget prices evidence.
Proof.
 rewrite memory_count_queries_result,memory_count_result_prepared_reference.
 unfold memory_count_result_detailed;cbn [snd];apply invariant_weighted_bound.
Qed.
Definition cfg_value_priced_budget prices certificate :=
 invariant_list_priced_budget prices(cfg_certificate_value_rows certificate)(cfg_certificate_value_coverage certificate).
Theorem cfg_validation_count_invariant_cost_bound pp vp input certificate :
 validation_invariant_cost pp vp(snd(cfg_validation_count input certificate))<=cfg_value_priced_budget vp certificate.
Proof.
 unfold cfg_validation_count;cbn zeta.
 cbn [snd];rewrite validation_record_cost,invariant_zero_cost;cbn [Nat.add].
 rewrite cfg_problem_work_reference,construction_map_exact;cbn [fst].
 eapply Nat.le_trans;[apply cfg_count_invariant_priced_bound|].
 unfold cfg_value_priced_budget,invariant_list_priced_budget;rewrite length_map;reflexivity.
Qed.
Theorem memory_validation_count_invariant_cost_bound pp vp input certificate values :
 validation_invariant_cost pp vp(snd(memory_validation_count input certificate values))<=invariant_priced_budget vp values.
Proof.
 unfold memory_validation_count;cbn zeta.
 cbn [snd];rewrite validation_record_cost,invariant_zero_cost;cbn [Nat.add].
 apply memory_count_invariant_priced_bound.
Qed.
Print Assumptions cfg_validation_count_invariant_cost_bound.
Print Assumptions memory_validation_count_invariant_cost_bound.
From Stdlib Require Import Bool ZArith.
From WcetProof Require Import ProgramSupportWork CfgInputAdmission CollectingFinite
 MemoryPipelineInput LocalMachineProgram.
Lemma cfg_validation_next_invariant_cost_bounded pp vp measured next a b :
 validation_invariant_cost pp vp(snd measured)<=a ->
 validation_invariant_cost pp vp(snd(next tt))<=b ->
 validation_invariant_cost pp vp(snd(cfg_validation_next measured next))<=a+b.
Proof.
 intros Ha Hb;unfold cfg_validation_next;destruct(fst measured);cbn [validation_charge snd];
 try rewrite validation_invariant_cost_add;lia.
Qed.
Lemma validation_charge_invariant_cost pp vp A work (result:A*validation_work) :
 validation_invariant_cost pp vp(snd(validation_charge work result))=
 validation_invariant_cost pp vp work+validation_invariant_cost pp vp(snd result).
Proof. apply validation_invariant_cost_add. Qed.
Lemma cfg_timing_invariant_cost_zero pp vp input certificate evidence project dimensions :
 validation_invariant_cost pp vp(snd(cfg_validation_timing input certificate evidence project dimensions))=0.
Proof. unfold cfg_validation_timing;cbn zeta;cbn [snd];rewrite validation_timing_preserves_invariant_cost;apply validation_plain_cost. Qed.
Lemma memory_timing_invariant_cost_zero pp vp input certificate evidence project dimensions :
 validation_invariant_cost pp vp(snd(memory_validation_timing input certificate evidence project dimensions))=0.
Proof. unfold memory_validation_timing;cbn zeta;cbn [snd];rewrite validation_timing_preserves_invariant_cost;apply validation_plain_cost. Qed.
Lemma cfg_capacity_invariant_cost_zero pp vp certificate :
 validation_invariant_cost pp vp(snd(cfg_validation_capacity certificate))=0.
Proof. unfold cfg_validation_capacity;cbn zeta;cbn [snd];apply validation_plain_cost. Qed.
Lemma memory_capacity_invariant_cost_zero pp vp certificate :
 validation_invariant_cost pp vp(snd(memory_validation_capacity certificate))=0.
Proof. unfold memory_validation_capacity;cbn zeta;cbn [snd];apply validation_plain_cost. Qed.
Lemma cfg_lp_invariant_cost_zero pp vp certificate :
 validation_invariant_cost pp vp(snd(cfg_validation_lp certificate))=0.
Proof. unfold cfg_validation_lp;cbn zeta;cbn [snd];apply validation_plain_cost. Qed.
Lemma memory_lp_invariant_cost_zero pp vp certificate :
 validation_invariant_cost pp vp(snd(memory_validation_lp certificate))=0.
Proof. unfold memory_validation_lp;cbn zeta;cbn [snd];apply validation_plain_cost. Qed.
Theorem cfg_prepared_invariant_cost_bound pp vp input certificate evidence project dimensions :
 validation_invariant_cost pp vp(snd(cfg_validation_prepared input certificate evidence project dimensions))<=
 invariant_priced_budget pp evidence+cfg_value_priced_budget vp certificate.
Proof.
 unfold cfg_validation_prepared;cbn zeta.
 rewrite validation_charge_invariant_cost,validation_plain_cost;cbn [Nat.add].
 destruct(fst(cfg_code_supported_work _));[|cbn [snd];rewrite validation_plain_cost;apply Nat.le_0_l].
 destruct(collecting_finite_registers_admitb _ && cfg_input_count_initial_ok _ _ _ _ _ _);
 [|cbn [snd];rewrite validation_plain_cost;apply Nat.le_0_l].
 rewrite validation_charge_invariant_cost,validation_plain_cost;cbn [Nat.add].
 apply cfg_validation_next_invariant_cost_bounded.
 - cbn [snd];rewrite validation_record_cost,invariant_zero_cost,Nat.add_0_r.
   apply invariant_weighted_bound.
 - cbn beta.
   replace (cfg_value_priced_budget vp certificate)with(cfg_value_priced_budget vp certificate+0)by lia.
   apply cfg_validation_next_invariant_cost_bounded;[apply cfg_validation_count_invariant_cost_bound|].
   cbn beta;replace 0 with (0+0) by reflexivity.
   apply cfg_validation_next_invariant_cost_bounded;[rewrite cfg_timing_invariant_cost_zero;reflexivity|].
   cbn beta;apply (cfg_validation_next_invariant_cost_bounded pp vp _ _ 0 0);
   [rewrite cfg_capacity_invariant_cost_zero|rewrite cfg_lp_invariant_cost_zero];reflexivity.
Qed.
Theorem memory_prepared_invariant_cost_bound pp vp input certificate evidence values project dimensions :
 validation_invariant_cost pp vp(snd(memory_validation_prepared input certificate evidence values project dimensions))<=
 invariant_priced_budget pp evidence+invariant_priced_budget vp values.
Proof.
 unfold memory_validation_prepared;cbn zeta.
 rewrite validation_charge_invariant_cost,validation_plain_cost;cbn [Nat.add].
 destruct(fst(memory_code_supported_work _));[|cbn [snd];rewrite validation_plain_cost;apply Nat.le_0_l].
 destruct(collecting_finite_registers_admitb _ && Z.eqb _ _);
 [|cbn [snd];rewrite validation_plain_cost;apply Nat.le_0_l].
 rewrite validation_charge_invariant_cost,validation_plain_cost;cbn [Nat.add].
 apply cfg_validation_next_invariant_cost_bounded.
 - cbn [snd];rewrite validation_record_cost,invariant_zero_cost,Nat.add_0_r.
   apply invariant_weighted_bound.
 - cbn beta.
   replace (invariant_priced_budget vp values)with(0+(invariant_priced_budget vp values+0))by lia.
   apply cfg_validation_next_invariant_cost_bounded;[rewrite memory_timing_invariant_cost_zero;reflexivity|].
   cbn beta;apply cfg_validation_next_invariant_cost_bounded;[apply memory_validation_count_invariant_cost_bound|].
   cbn beta;replace 0 with (0+0)by reflexivity.
   apply (cfg_validation_next_invariant_cost_bounded pp vp _ _ 0 0);
   [rewrite memory_capacity_invariant_cost_zero|rewrite memory_lp_invariant_cost_zero];reflexivity.
Qed.
Print Assumptions cfg_prepared_invariant_cost_bound.
Print Assumptions memory_prepared_invariant_cost_bound.
