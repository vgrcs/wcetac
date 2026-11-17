(* SPDX-License-Identifier: BSD-3-Clause
   Prices for successor generation, terminal predicates and timing charges on
   the executed consumer path. Callback body/bit costs remain explicit. *)
From Stdlib Require Import List Arith Lia Bool ZArith.
From WcetProof Require Import TimingOperationWork TimingDetailedPreparation
 ValidationWork ValidationCostModel ConsumerWork CfgValidationWork MemoryValidationWork
 CfgComponentResult CfgFiniteCertificate MemoryPipelineFinite CfgLocalClosure
 MemoryPipelineClosure ModelPreparationWork InvariantDetailedWork ProgramSupportWork
 CfgInputAdmission CollectingFinite LocalMachineProgram MemoryPipelineInput.
Local Open Scope nat_scope.
Definition validation_timing_cost prices w:=timing_operation_cost prices(validation_timing_detail w).
Definition consumer_timing_cost prices w:=validation_timing_cost prices(consumer_validation w).
Definition consumer_all_priced_units pp vp tp w:=consumer_priced_units pp vp w+consumer_timing_cost tp w.
Lemma validation_plain_timing_cost prices a b c d e f g h i :
 validation_timing_cost prices(ValidationWork a b c d e f g h i)=0.
Proof. apply timing_operation_cost_zero. Qed.
Lemma validation_timing_cost_add prices a b :
 validation_timing_cost prices(validation_add a b)=validation_timing_cost prices a+validation_timing_cost prices b.
Proof. apply timing_operation_cost_add. Qed.
Lemma validation_charge_timing_cost prices A work(result:A*validation_work) :
 validation_timing_cost prices(snd(validation_charge work result))=
 validation_timing_cost prices work+validation_timing_cost prices(snd result).
Proof. apply validation_timing_cost_add. Qed.
Lemma validation_record_timing_cost prices work base :
 validation_timing_cost prices(validation_record_timing work base)=timing_operation_cost prices work.
Proof. reflexivity. Qed.
Lemma validation_invariants_preserve_timing_cost prices p v base :
 validation_timing_cost prices(validation_record_invariants p v base)=validation_timing_cost prices base.
Proof. reflexivity. Qed.
Lemma cfg_next_timing_cost_bounded prices measured next a b :
 validation_timing_cost prices(snd measured)<=a ->
 validation_timing_cost prices(snd(next tt))<=b ->
 validation_timing_cost prices(snd(cfg_validation_next measured next))<=a+b.
Proof.
 intros Ha Hb;unfold cfg_validation_next;destruct(fst measured);cbn [validation_charge snd];
 try rewrite validation_timing_cost_add;lia.
Qed.
Theorem cfg_validation_timing_cost_bound prices input c evidence project dimensions :
 validation_timing_cost prices(snd(cfg_validation_timing input c evidence project dimensions))<=
 timing_operation_budget prices evidence dimensions.
Proof.
 unfold cfg_validation_timing;cbn zeta;cbn [snd];rewrite validation_record_timing_cost.
 apply timing_result_detailed_cost_bound.
Qed.
Theorem memory_validation_timing_cost_bound prices input c evidence project dimensions :
 validation_timing_cost prices(snd(memory_validation_timing input c evidence project dimensions))<=
 timing_operation_budget prices evidence dimensions.
Proof.
 unfold memory_validation_timing;cbn zeta;cbn [snd];rewrite validation_record_timing_cost.
 apply timing_result_detailed_cost_bound.
Qed.
Lemma cfg_count_timing_cost_zero prices input c :
 validation_timing_cost prices(snd(cfg_validation_count input c))=0.
Proof. unfold cfg_validation_count;cbn zeta;cbn [snd];
 rewrite validation_invariants_preserve_timing_cost;apply validation_plain_timing_cost. Qed.
Lemma cfg_capacity_timing_cost_zero prices c :
 validation_timing_cost prices(snd(cfg_validation_capacity c))=0.
Proof. unfold cfg_validation_capacity;cbn zeta;cbn [snd];
 apply validation_plain_timing_cost. Qed.
Lemma cfg_lp_timing_cost_zero prices c :
 validation_timing_cost prices(snd(cfg_validation_lp c))=0.
Proof. unfold cfg_validation_lp;cbn zeta;cbn [snd];
 apply validation_plain_timing_cost. Qed.
Lemma memory_count_timing_cost_zero prices input c values :
 validation_timing_cost prices(snd(memory_validation_count input c values))=0.
Proof. unfold memory_validation_count;cbn zeta;cbn [snd];
 rewrite validation_invariants_preserve_timing_cost;apply validation_plain_timing_cost. Qed.
Lemma memory_capacity_timing_cost_zero prices c :
 validation_timing_cost prices(snd(memory_validation_capacity c))=0.
Proof. unfold memory_validation_capacity;cbn zeta;cbn [snd];
 apply validation_plain_timing_cost. Qed.
Lemma memory_lp_timing_cost_zero prices c :
 validation_timing_cost prices(snd(memory_validation_lp c))=0.
Proof. unfold memory_validation_lp;cbn zeta;cbn [snd];
 apply validation_plain_timing_cost. Qed.
Theorem cfg_prepared_timing_cost_bound prices input c evidence project dimensions :
 validation_timing_cost prices(snd(cfg_validation_prepared input c evidence project dimensions))<=
 timing_operation_budget prices evidence dimensions.
Proof.
 unfold cfg_validation_prepared;cbn zeta.
 rewrite validation_charge_timing_cost,validation_plain_timing_cost;cbn [Nat.add].
 destruct(fst(cfg_code_supported_work _));[|cbn [snd];rewrite validation_plain_timing_cost;apply Nat.le_0_l].
 destruct(collecting_finite_registers_admitb _ && cfg_input_count_initial_ok _ _ _ _ _ _);
 [|cbn [snd];rewrite validation_plain_timing_cost;apply Nat.le_0_l].
 rewrite validation_charge_timing_cost,validation_plain_timing_cost;cbn [Nat.add].
 apply (cfg_next_timing_cost_bounded prices _ _ 0 _).
 - cbn [snd];rewrite validation_invariants_preserve_timing_cost,validation_plain_timing_cost;reflexivity.
 - cbn beta;apply (cfg_next_timing_cost_bounded prices _ _ 0 _).
   + rewrite cfg_count_timing_cost_zero;reflexivity.
   + cbn beta;match goal with |- ?lhs <= _ => change (lhs <= timing_operation_budget prices evidence dimensions) end;replace(timing_operation_budget prices evidence dimensions)with(timing_operation_budget prices evidence dimensions+0)by lia.
     apply(cfg_next_timing_cost_bounded prices _ _ (timing_operation_budget prices evidence dimensions) 0);[apply cfg_validation_timing_cost_bound|].
     cbn beta;apply(cfg_next_timing_cost_bounded prices _ _ 0 0);
     [rewrite cfg_capacity_timing_cost_zero|rewrite cfg_lp_timing_cost_zero];reflexivity.
Qed.
Theorem memory_prepared_timing_cost_bound prices input c evidence values project dimensions :
 validation_timing_cost prices(snd(memory_validation_prepared input c evidence values project dimensions))<=
 timing_operation_budget prices evidence dimensions.
Proof.
 unfold memory_validation_prepared;cbn zeta.
 rewrite validation_charge_timing_cost,validation_plain_timing_cost;cbn [Nat.add].
 destruct(fst(memory_code_supported_work _));[|cbn [snd];rewrite validation_plain_timing_cost;apply Nat.le_0_l].
 destruct(collecting_finite_registers_admitb _ && Z.eqb _ _);
 [|cbn [snd];rewrite validation_plain_timing_cost;apply Nat.le_0_l].
 rewrite validation_charge_timing_cost,validation_plain_timing_cost;cbn [Nat.add].
 apply(cfg_next_timing_cost_bounded prices _ _ 0 _).
 - cbn [snd];rewrite validation_invariants_preserve_timing_cost,validation_plain_timing_cost;reflexivity.
 - cbn beta;match goal with |- ?lhs <= _ => change (lhs <= timing_operation_budget prices evidence dimensions) end;replace(timing_operation_budget prices evidence dimensions)with(timing_operation_budget prices evidence dimensions+0)by lia.
   apply(cfg_next_timing_cost_bounded prices _ _ (timing_operation_budget prices evidence dimensions) 0);[apply memory_validation_timing_cost_bound|].
   cbn beta;apply(cfg_next_timing_cost_bounded prices _ _ 0 0);[rewrite memory_count_timing_cost_zero;reflexivity|].
   cbn beta;apply(cfg_next_timing_cost_bounded prices _ _ 0 0);
   [rewrite memory_capacity_timing_cost_zero|rewrite memory_lp_timing_cost_zero];reflexivity.
Qed.
Print Assumptions cfg_prepared_timing_cost_bound.
Print Assumptions memory_prepared_timing_cost_bound.
