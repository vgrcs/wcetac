(* SPDX-License-Identifier: BSD-3-Clause
   Executable relational checks with kernel-derived successors and reflected identities. *)
From Stdlib Require Import List ZArith Bool Lia.
From WcetProof Require Import RegisterIdentity Word32 AssemblyValueSemantics AssemblyValues
 AssemblyOrderSemantics AssemblyOrderValues AssemblyOrderInvariant AssemblyOrderPotential AssemblyPotentialBase
 AssemblyAffinePotential AssemblyPolynomial AssemblyPolynomialPotential AssemblyPolynomialRewrite
 AssemblyPolynomialIdentity AssemblyPolynomialCertificate.
Import ListNotations.
Open Scope Z_scope.
Definition polynomial_preexpression a ins after := match ins with
| OrderBase (LoopAdd rd rn k) =>
 if loop_regular rd && loop_regular rn && affine_nonwrap (order_value_core a) rn k then
 Some (polynomial_substitute after rd (polynomial_shift_expression rn k)) else None
| OrderBase (LoopSub rd rn k) =>
 if loop_regular rd && loop_regular rn && affine_nonwrap (order_value_core a) rn (-k) then
 Some (polynomial_substitute after rd (polynomial_shift_expression rn (-k))) else None
| _ => Some after end.
Lemma polynomial_preexpression_sound program a ins after pre s t :
 order_gamma a s -> program (value_pc (order_value_core a))=Some ins ->
 polynomial_preexpression a ins after=Some pre -> order_step program s t ->
 polynomial_eval after (loop_registers (order_core t))=polynomial_eval pre (loop_registers (order_core s)).
Proof.
 intros Hg Hi He Hstep.
 unfold order_step,order_next,order_pc in Hstep; rewrite (proj1 (proj1 Hg)),Hi in Hstep.
 destruct ins as [ins|cond target]; [destruct ins as [rd rn k|rd rn k|rn|target|rn k|target]|];
 cbn [polynomial_preexpression] in He.
 - destruct (loop_regular rd && loop_regular rn) eqn:E; cbn in He; [|discriminate].
   destruct (affine_nonwrap (order_value_core a) rn k) eqn:W; [|discriminate].
   inversion He; subst pre; cbn [loop_next] in Hstep; rewrite E in Hstep; inversion Hstep; subst t.
   cbn [option_map order_after order_comparison order_core loop_registers].
   apply andb_true_iff in E as [Hd Hn]; eapply polynomial_nonwrap_substitution; eauto using (proj1 Hg).
 - destruct (loop_regular rd && loop_regular rn) eqn:E; cbn in He; [|discriminate].
   destruct (affine_nonwrap (order_value_core a) rn (-k)) eqn:W; [|discriminate].
   inversion He; subst pre; cbn [loop_next] in Hstep; rewrite E in Hstep; inversion Hstep; subst t.
   cbn [option_map order_after order_comparison order_core loop_registers].
   replace (register_read (loop_registers (order_core s)) rn-k) with
     (register_read (loop_registers (order_core s)) rn+ -k) by lia.
   apply andb_true_iff in E as [Hd Hn]; eapply polynomial_nonwrap_substitution; eauto using (proj1 Hg).
 - inversion He; subst pre; cbn [loop_next] in Hstep; destruct (loop_regular rn); [|discriminate].
   inversion Hstep; reflexivity.
 - inversion He; subst pre; cbn [loop_next] in Hstep; inversion Hstep; reflexivity.
 - inversion He; subst pre; cbn [loop_next] in Hstep; destruct (loop_regular rn); [|discriminate].
   inversion Hstep; reflexivity.
 - inversion He; subst pre; cbn [loop_next] in Hstep; inversion Hstep; reflexivity.
 - inversion He; subst pre; inversion Hstep; reflexivity.
Qed.
Definition polynomial_edge_witnesses := list ((Z*Z)*polynomial_rewrite).
Fixpoint polynomial_edge_witness (ws : polynomial_edge_witnesses) from to := match ws with
| [] => None
| ((p,q),w)::rest => if (from=?p) && (to=?q) then Some w else polynomial_edge_witness rest from to end.
Definition reflected_edge_check forms witnesses a ins b :=
 let from:=value_pc (order_value_core a) in let to:=value_pc (order_value_core b) in
 match polynomial_preexpression a ins (polynomial_at forms to),polynomial_edge_witness witnesses from to with
 | Some pre,Some witness => Some (pre,witness)
 | _,_ => None end.
Definition reflected_row_check program sites forms witnesses a :=
 (0<=?fst (polynomial_row_bounds forms a)) &&
 match program (value_pc (order_value_core a)) with
 | None => true
 | Some ins => match order_successors program a with
   | None => false
   | Some outputs => forallb (fun b => match reflected_edge_check forms witnesses a ins b with
     | None => false
     | Some (pre,w) => polynomial_rewrite_check (order_value_core a) w &&
       polynomial_rewrite_identity_check (polynomial_at forms (value_pc (order_value_core a))) pre
        (potential_charge sites (value_pc (order_value_core a))) w end) outputs end end.
Definition reflected_potential_check program exit initial rows sites forms witnesses upper :=
 order_check program exit initial rows && polynomial_forms_valid forms &&
 (snd (polynomial_row_bounds forms initial)<=?upper) &&
 forallb (reflected_row_check program sites forms witnesses) rows.
Lemma reflected_row_local program sites forms witnesses a s t :
 reflected_row_check program sites forms witnesses a=true -> order_gamma a s -> order_step program s t ->
 polynomial_potential forms t+order_increment sites s t<=polynomial_potential forms s.
Proof.
 unfold reflected_row_check; rewrite andb_true_iff; intros [_ Hr] Hg Hstep.
 destruct (program (value_pc (order_value_core a))) as [ins|] eqn:E.
 - destruct (order_successors program a) as [outputs|] eqn:F; [|discriminate].
   destruct (order_successors_sound _ _ _ _ _ Hg F Hstep) as [b [Hb Hbg]].
   apply forallb_forall with (x:=b) in Hr; [|exact Hb].
   unfold reflected_edge_check in Hr.
   destruct (polynomial_preexpression a ins (polynomial_at forms (value_pc (order_value_core b)))) as [pre|] eqn:P; [|discriminate].
   destruct (polynomial_edge_witness witnesses (value_pc (order_value_core a)) (value_pc (order_value_core b))) as [w|] eqn:W; [|discriminate].
   apply andb_true_iff in Hr as [Hw Hid]; apply polynomial_rewrite_identity_check_sound in Hid.
   pose proof (polynomial_preexpression_sound _ _ _ _ _ _ _ Hg E P Hstep) as Hp.
   unfold polynomial_potential,order_increment,order_pc; rewrite (proj1 (proj1 Hg)),(proj1 (proj1 Hbg)).
   rewrite Hp; eapply polynomial_weakening_sound; eauto using (proj1 Hg).
 - unfold order_step,order_next,order_pc in Hstep; rewrite (proj1 (proj1 Hg)),E in Hstep; discriminate.
Qed.
Theorem reflected_potential_sound program exit initial rows sites forms witnesses upper :
 reflected_potential_check program exit initial rows sites forms witnesses upper=true ->
 relational_certificate program exit initial rows sites forms upper.
Proof.
 unfold reflected_potential_check; rewrite !andb_true_iff; intros [[[Hv Hf] Hu] Hr].
 constructor; try assumption.
 - now apply Z.leb_le in Hu.
 - apply forallb_forall; intros a Ha; apply forallb_forall with (x:=a) in Hr; [|exact Ha].
   unfold reflected_row_check in Hr; now apply andb_true_iff in Hr as [Hr _].
 - intros a Ha s t Hg Hstep; apply forallb_forall with (x:=a) in Hr; [|exact Ha].
   eapply reflected_row_local; eauto.
Qed.
