(* SPDX-License-Identifier: BSD-3-Clause
   Timing callback prices bounded by explicit annotation and dimension lists.
   No count bound or producer convergence appears in this calculation. *)
From Stdlib Require Import List Arith Lia QArith.
From WcetProof Require Import TimingValidationCosts TimingOperationWork TimingDetailedPreparation
 TimingRowsWork ValidationListBounds ValidationWork CfgValidationWork MemoryValidationWork
 CfgFiniteCertificate MemoryPipelineFinite Invariant InvariantArray InvariantPreparationWork
 InvariantShapeWork TableConstructionWork FiniteTable CountArray LRValidationWork
 CfgLRBound CfgLRFinite MemoryLRIndexed LRDiagnostic.
Local Open Scope nat_scope.
Lemma timing_arrays_budget prices A B(translate:A->B) entry rows refs arrays dims table :
 fst(translated_invariant_array_work translate entry rows refs)=Some arrays ->
 fst(finite_table_build_work dims)=Some table ->
 timing_operation_budget prices(invariant_array_evidence arrays)(finite_table_lookup table)<=
 (timing_successors prices+timing_terminals prices)*length rows+timing_charges prices*dimension_list_size dims.
Proof.
 rewrite translated_invariant_array_work_reference;intros Ha Hd.
 pose proof(@invariant_array_of_lists_lengths B entry(map translate rows)refs arrays Ha)as[Hl _].
 pose proof(finite_dimensions_sum_bound dims table(annotation_count(invariant_array_evidence arrays))Hd)as Hdim.
 unfold timing_operation_budget.
 apply Nat.add_le_mono;[change ((timing_successors prices+timing_terminals prices)*count_array_length(invariant_array_annotations arrays)<=(timing_successors prices+timing_terminals prices)*length rows);rewrite Hl,length_map;reflexivity|apply Nat.mul_le_mono_l;exact Hdim].
Qed.
Definition cfg_certificate_timing_budget prices c :=
 (timing_successors prices+timing_terminals prices)*length(cfg_certificate_annotations c)+
 timing_charges prices*dimension_list_size(cfg_certificate_dimensions c).
Lemma cfg_lr_prepared_timing_cost_bound prices input theta rho c evidence project dimensions :
 validation_timing_cost prices(snd(cfg_lr_validation_prepared input theta rho c evidence project dimensions))<=timing_operation_budget prices evidence dimensions.
Proof.
 unfold cfg_lr_validation_prepared;destruct(lr_parameters_validb theta rho 1%Q).
 - rewrite validation_charge_timing_cost,validation_plain_timing_cost;cbn [Nat.add snd];apply cfg_prepared_timing_cost_bound.
 - cbn [snd];rewrite validation_plain_timing_cost;apply Nat.le_0_l.
Qed.
Theorem cfg_finite_timing_cost_bound prices input c :
 validation_timing_cost prices(snd(cfg_validation_finite input c))<=cfg_certificate_timing_budget prices c.
Proof.
 unfold cfg_validation_finite;cbn zeta;rewrite validation_charge_timing_cost,validation_plain_timing_cost;cbn [Nat.add].
 destruct(fst(cfg_finite_shape_work input c));
 [rewrite validation_charge_timing_cost,validation_plain_timing_cost;cbn [Nat.add]|cbn [snd];unfold validation_zero;rewrite validation_plain_timing_cost;apply Nat.le_0_l].
 destruct(fst(cfg_finite_arrays_work c))as[a|]eqn:Ha;
 destruct(fst(finite_table_build_work(cfg_certificate_projection c)))as[p|]eqn:Hp;
 destruct(fst(finite_table_build_work(cfg_certificate_dimensions c)))as[d|]eqn:Hd;
 try(cbn [snd];unfold validation_zero;rewrite validation_plain_timing_cost;apply Nat.le_0_l).
 cbn [snd].
 eapply Nat.le_trans;[apply cfg_prepared_timing_cost_bound|].
 unfold cfg_certificate_timing_budget.
 eapply timing_arrays_budget;[exact Ha|exact Hd].
Qed.
Theorem cfg_lr_finite_timing_cost_bound prices input theta rho c :
 validation_timing_cost prices(snd(cfg_lr_validation_finite input theta rho c))<=cfg_certificate_timing_budget prices c.
Proof.
 unfold cfg_lr_validation_finite;cbn zeta;rewrite validation_charge_timing_cost,validation_plain_timing_cost;cbn [Nat.add].
 destruct(fst(cfg_finite_shape_work (cfg_lr_shape_input input) c));
 [rewrite validation_charge_timing_cost,validation_plain_timing_cost;cbn [Nat.add]|cbn [snd];unfold validation_zero;rewrite validation_plain_timing_cost;apply Nat.le_0_l].
 destruct(fst(cfg_finite_arrays_work c))as[a|]eqn:Ha;
 destruct(fst(finite_table_build_work(cfg_certificate_projection c)))as[p|]eqn:Hp;
 destruct(fst(finite_table_build_work(cfg_certificate_dimensions c)))as[d|]eqn:Hd;
 try(cbn [snd];unfold validation_zero;rewrite validation_plain_timing_cost;apply Nat.le_0_l).
 cbn [snd].
 eapply Nat.le_trans;[apply cfg_lr_prepared_timing_cost_bound|].
 unfold cfg_certificate_timing_budget.
 eapply timing_arrays_budget;[exact Ha|exact Hd].
Qed.
Theorem cfg_lr_diagnostic_timing_cost_bound prices input theta rho c :
 validation_timing_cost prices(snd(cfg_lr_diagnostic_finite_work input theta rho c))<=2*cfg_certificate_timing_budget prices c.
Proof.
 pose proof(cfg_lr_finite_timing_cost_bound prices input theta rho c)as Ha.
 pose proof(cfg_finite_timing_cost_bound prices(cfg_lr_diagnostic_input input theta rho)c)as Hb.
 unfold cfg_lr_diagnostic_finite_work;cbn zeta;rewrite validation_charge_timing_cost.
 destruct(fst(cfg_lr_validation_finite input theta rho c));cbn [snd];
 [unfold validation_zero;rewrite validation_plain_timing_cost|];lia.
Qed.
Print Assumptions cfg_finite_timing_cost_bound.
Print Assumptions cfg_lr_diagnostic_timing_cost_bound.
Definition memory_certificate_timing_budget prices c :=
 (timing_successors prices+timing_terminals prices)*length(memory_certificate_annotations c)+
 timing_charges prices*dimension_list_size(memory_certificate_dimensions c).
Lemma memory_lr_prepared_timing_cost_bound prices input theta rho c evidence values project dimensions :
 validation_timing_cost prices(snd(memory_lr_validation_prepared input theta rho c evidence values project dimensions))<=timing_operation_budget prices evidence dimensions.
Proof.
 unfold memory_lr_validation_prepared;destruct(lr_parameters_validb theta rho 1%Q).
 - rewrite validation_charge_timing_cost,validation_plain_timing_cost;cbn [Nat.add snd];apply memory_prepared_timing_cost_bound.
 - cbn [snd];rewrite validation_plain_timing_cost;apply Nat.le_0_l.
Qed.
Theorem memory_finite_timing_cost_bound prices input c :
 validation_timing_cost prices(snd(memory_validation_finite input c))<=memory_certificate_timing_budget prices c.
Proof.
 unfold memory_validation_finite;cbn zeta;rewrite validation_charge_timing_cost,validation_plain_timing_cost;cbn [Nat.add].
 destruct(fst(memory_finite_shape_work input c));
 [rewrite validation_charge_timing_cost,validation_plain_timing_cost;cbn [Nat.add]|cbn [snd];unfold validation_zero;rewrite validation_plain_timing_cost;apply Nat.le_0_l].
 destruct(fst(memory_finite_arrays_work c))as[a|]eqn:Ha;
 destruct(fst(memory_finite_value_arrays_work c))as[v|]eqn:Hv;
 destruct(fst(finite_table_build_work(memory_certificate_projection c)))as[p|]eqn:Hp;
 destruct(fst(finite_table_build_work(memory_certificate_dimensions c)))as[d|]eqn:Hd;
 try(cbn [snd];unfold validation_zero;rewrite validation_plain_timing_cost;apply Nat.le_0_l).
 cbn [snd].
 eapply Nat.le_trans;[apply memory_prepared_timing_cost_bound|].
 unfold memory_certificate_timing_budget.
 eapply timing_arrays_budget;[exact Ha|exact Hd].
Qed.
Theorem memory_lr_finite_timing_cost_bound prices input theta rho c :
 validation_timing_cost prices(snd(memory_lr_validation_finite input theta rho c))<=memory_certificate_timing_budget prices c.
Proof.
 unfold memory_lr_validation_finite;cbn zeta;rewrite validation_charge_timing_cost,validation_plain_timing_cost;cbn [Nat.add].
 destruct(fst(memory_finite_shape_work (memory_lr_shape_input input) c));
 [rewrite validation_charge_timing_cost,validation_plain_timing_cost;cbn [Nat.add]|cbn [snd];unfold validation_zero;rewrite validation_plain_timing_cost;apply Nat.le_0_l].
 destruct(fst(memory_finite_arrays_work c))as[a|]eqn:Ha;
 destruct(fst(memory_finite_value_arrays_work c))as[v|]eqn:Hv;
 destruct(fst(finite_table_build_work(memory_certificate_projection c)))as[p|]eqn:Hp;
 destruct(fst(finite_table_build_work(memory_certificate_dimensions c)))as[d|]eqn:Hd;
 try(cbn [snd];unfold validation_zero;rewrite validation_plain_timing_cost;apply Nat.le_0_l).
 cbn [snd].
 eapply Nat.le_trans;[apply memory_lr_prepared_timing_cost_bound|].
 unfold memory_certificate_timing_budget.
 eapply timing_arrays_budget;[exact Ha|exact Hd].
Qed.
Theorem memory_lr_diagnostic_timing_cost_bound prices input theta rho c :
 validation_timing_cost prices(snd(memory_lr_diagnostic_finite_work input theta rho c))<=2*memory_certificate_timing_budget prices c.
Proof.
 pose proof(memory_lr_finite_timing_cost_bound prices input theta rho c)as Ha.
 pose proof(memory_finite_timing_cost_bound prices(memory_lr_diagnostic_input input theta rho)c)as Hb.
 unfold memory_lr_diagnostic_finite_work;cbn zeta;rewrite validation_charge_timing_cost.
 destruct(fst(memory_lr_validation_finite input theta rho c));cbn [snd];
 [unfold validation_zero;rewrite validation_plain_timing_cost|];lia.
Qed.
Print Assumptions memory_finite_timing_cost_bound.
Print Assumptions memory_lr_diagnostic_timing_cost_bound.
