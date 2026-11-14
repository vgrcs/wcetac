(* SPDX-License-Identifier: BSD-3-Clause
   Full source loop certificate using relational polynomial proof objects. *)
From Stdlib Require Import List String ZArith Bool Lia.
From WcetProof Require Import RegisterIdentity Word32 AssemblyValueSemantics AssemblyValues
 AssemblyOrderSemantics AssemblyOrderValues AssemblyOrderInvariant AssemblyOrderSource
 AssemblyOrderProgress AssemblyPotentialBase AssemblyOrderPotential AssemblyAffinePotential
 AssemblyPolynomial AssemblyPolynomialPotential AssemblyPolynomialTermination AssemblyPolynomialRewrite
 AssemblyPolynomialCertificate AssemblyPolynomialRelationalTermination AssemblyPolynomialRelationalSource.
Import ListNotations.
Open Scope string_scope.
Open Scope Z_scope.
Definition relational_test_source := "loop:;sub r3,r3,#1;cmp r3,#0;bne loop".
Definition relational_test_code := [(0,OrderBase (LoopSub R3 R3 1));
 (4,OrderBase (LoopCompareZero R3));(8,OrderBase (LoopBranchNE 0))].
Lemma relational_test_load : order_load_source relational_test_source=Some relational_test_code.
Proof. vm_compute; reflexivity. Qed.
Definition relational_test_program := order_code_image relational_test_code.
Definition relational_test_row pc lo hi flag := OrderValue (ValueState pc
 (register_write (register_write (fun _ => value_top) R3 (SignedInterval lo hi))
 R4 (SignedInterval 1 1000000)) flag) None None.
Definition relational_test_rows := [
 relational_test_row 0 1 1000000 false;relational_test_row 0 1 1000000 true;
 relational_test_row 4 0 999999 false;relational_test_row 4 0 999999 true;
 relational_test_row 8 0 0 true;relational_test_row 8 1 999999 false;
 relational_test_row 12 0 0 true].
Definition relational_test_product := PolyMultiply (PolyRegister R3) (PolyRegister R4).
Definition relational_test_forms := [(0,relational_test_product);(4,relational_test_product);
 (8,relational_test_product);(12,relational_test_product)].
Definition relational_test_remainder := RewriteInterval (PolyAdd (PolyRegister R4) (PolyConstant (-1))).
Definition relational_test_evidence := PolynomialTotalEvidence relational_test_rows relational_test_forms
 1000000000000 [(0,0);(4,2);(8,1);(12,0)] 2.
Lemma relational_test_values flag : order_check relational_test_program 12
 (relational_test_row 0 1 1000000 flag) relational_test_rows=true.
Proof. destruct flag; vm_compute; reflexivity. Qed.
Lemma relational_test_potential s : orders_gamma relational_test_rows s ->
 polynomial_potential relational_test_forms s = polynomial_eval relational_test_product (loop_registers (order_core s)).
Proof.
 intros [a [Ha Hg]]; unfold relational_test_rows in Ha; cbn in Ha.
 repeat destruct Ha as [Ha|Ha]; try contradiction; subst a;
 unfold polynomial_potential,order_pc; rewrite (proj1 (proj1 Hg)); reflexivity.
Qed.
Lemma relational_test_identity : polynomial_rewrite_identity relational_test_product
 (polynomial_substitute relational_test_product R3 (polynomial_shift_expression R3 (-1)))
 1 relational_test_remainder.
Proof. intro regs; cbn; ring. Qed.
Lemma relational_test_edges a : In a relational_test_rows -> forall s t,
 order_gamma a s -> order_step relational_test_program s t ->
 polynomial_potential relational_test_forms t+order_increment [0] s t<=polynomial_potential relational_test_forms s.
Proof.
 intros Ha s t Hg Hstep.
 assert (Hs : orders_gamma relational_test_rows s) by (exists a; auto).
 assert (Ht : orders_gamma relational_test_rows t).
 { eapply order_check_closed; [exact (relational_test_values false)|exact Hs|exact Hstep]. }
 rewrite (relational_test_potential _ Ht),(relational_test_potential _ Hs).
 unfold relational_test_rows in Ha; cbn in Ha.
 repeat destruct Ha as [Ha|Ha]; try contradiction; subst a;
 unfold order_step,order_next in Hstep; unfold order_pc in Hstep;
 rewrite (proj1 (proj1 Hg)) in Hstep;
 cbn [relational_test_program order_code_image] in Hstep;
 unfold order_increment,order_pc; rewrite (proj1 (proj1 Hg));
 cbn [relational_test_row order_value_core value_pc potential_charge existsb Z.eqb] in *.
 - inversion Hstep; subst t; cbn [order_after order_comparison order_core loop_next loop_registers] in *.
   replace (register_read (loop_registers (order_core s)) R3-1) with
    (register_read (loop_registers (order_core s)) R3+ -1) by lia.
   eapply polynomial_word_update_weakening with (a:=order_value_core (relational_test_row 0 1 1000000 false))
    (witness:=relational_test_remainder); try exact relational_test_identity; try exact (proj1 Hg); vm_compute; reflexivity.
 - inversion Hstep; subst t; cbn [order_after order_comparison order_core loop_next loop_registers] in *.
   replace (register_read (loop_registers (order_core s)) R3-1) with
    (register_read (loop_registers (order_core s)) R3+ -1) by lia.
   eapply polynomial_word_update_weakening with (a:=order_value_core (relational_test_row 0 1 1000000 true))
    (witness:=relational_test_remainder); try exact relational_test_identity; try exact (proj1 Hg); vm_compute; reflexivity.
 - inversion Hstep; subst t; cbn; unfold register_read; cbn; lia.
 - inversion Hstep; subst t; cbn; unfold register_read; cbn; lia.
 - inversion Hstep; subst t; cbn; unfold register_read; cbn; lia.
 - inversion Hstep; subst t; cbn; unfold register_read; cbn; lia.
 - discriminate.
Qed.
Lemma relational_test_certificate flag : relational_certificate relational_test_program 12
 (relational_test_row 0 1 1000000 flag) relational_test_rows [0] relational_test_forms 1000000000000.
Proof.
 constructor.
 - apply relational_test_values.
 - vm_compute; reflexivity.
 - destruct flag; vm_compute; discriminate.
 - vm_compute; reflexivity.
 - apply relational_test_edges.
Qed.
Example relational_test_source_certificate flag : relational_source_total_certificate relational_test_source
 (relational_test_row 0 1 1000000 flag) [0] relational_test_evidence.
Proof.
 unfold relational_source_total_certificate; split; [reflexivity|].
 rewrite relational_test_load.
 change (relational_total_check relational_test_program 12 (relational_test_row 0 1 1000000 flag)
 relational_test_rows [0] relational_test_forms 1000000000000 [(0,0);(4,2);(8,1);(12,0)] 2).
 split; [apply relational_test_certificate|vm_compute; reflexivity].
Qed.
Definition relational_test_source_guarantee flag := relational_source_total_sound _ _ _ _
 (relational_test_source_certificate flag).
Example relational_test_count_certificate flag : relational_source_count_certificate relational_test_source
 (relational_test_row 0 1 1000000 flag) [0] relational_test_evidence.
Proof. unfold relational_source_count_certificate; split; [reflexivity|].
 rewrite relational_test_load; apply relational_test_certificate. Qed.
Definition relational_test_prefix_guarantee flag := relational_source_count_sound _ _ _ _
 (relational_test_count_certificate flag).
Definition relational_test_symbolic_guarantee flag := relational_source_symbolic_count_sound _ _ _ _
 (relational_test_count_certificate flag).
Definition relational_test_no_progress := PolynomialTotalEvidence relational_test_rows relational_test_forms
 1000000000000 [] (-1).
Example relational_test_count_independent flag : relational_source_count_certificate relational_test_source
 (relational_test_row 0 1 1000000 flag) [0] relational_test_no_progress.
Proof.
 unfold relational_source_count_certificate; split; [reflexivity|].
 rewrite relational_test_load; apply relational_test_certificate.
Qed.
Example relational_test_total_rejects_invalid_progress flag :
 ~ relational_source_total_certificate relational_test_source
 (relational_test_row 0 1 1000000 flag) [0] relational_test_no_progress.
Proof.
 unfold relational_source_total_certificate; rewrite relational_test_load.
 intros [_ [_ Hprogress]]; vm_compute in Hprogress; discriminate.
Qed.
Example relational_test_no_omitted_rows flag :
 ~ relational_certificate relational_test_program 12 (relational_test_row 0 1 1000000 flag)
 [] [0] relational_test_forms 1000000000000.
Proof. intros [Hv]; discriminate. Qed.
Example relational_test_no_understated_bound flag :
 ~ relational_certificate relational_test_program 12 (relational_test_row 0 1 1000000 flag)
 relational_test_rows [0] relational_test_forms 999999999999.
Proof. intros [Hv Hf Hu]; vm_compute in Hu; congruence. Qed.
Example relational_test_old_interval_rule_fails flag : polynomial_potential_check relational_test_program 12
 (relational_test_row 0 1 1000000 flag) relational_test_rows [0] relational_test_forms 1000000000000=false.
Proof. destruct flag; vm_compute; reflexivity. Qed.
