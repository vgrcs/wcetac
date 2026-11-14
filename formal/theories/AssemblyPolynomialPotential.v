(* SPDX-License-Identifier: BSD-3-Clause
   Arbitrary polynomial evidence and arbitrary supported programs.
   Interval-only local inequalities are sufficient, not complete. *)
From Stdlib Require Import List ZArith Bool Lia.
From WcetProof Require Import AssemblyValues AssemblyValueSemantics AssemblyOrderSemantics
 AssemblyOrderValues AssemblyOrderInvariant AssemblyPotentialBase AssemblyOrderPotential
 AssemblyPolynomial PotentialCount.
Import ListNotations.
Open Scope Z_scope.
Definition polynomial_potential forms s :=
 polynomial_eval (polynomial_at forms (order_pc s)) (loop_registers (order_core s)).
Definition polynomial_row_bounds forms a := polynomial_bounds
 (polynomial_at forms (value_pc (order_value_core a))) (value_registers (order_value_core a)).
Lemma polynomial_row_sound forms a s : polynomial_forms_valid forms=true -> order_gamma a s ->
 fst (polynomial_row_bounds forms a)<=polynomial_potential forms s<=snd (polynomial_row_bounds forms a).
Proof.
 intros Hv Hg; unfold polynomial_row_bounds,polynomial_potential,order_pc.
 rewrite (proj1 (proj1 Hg)); apply polynomial_bounds_sound; [now apply polynomial_at_valid|exact (proj1 Hg)].
Qed.
Definition polynomial_check_row program sites forms a :=
 (0<=?fst (polynomial_row_bounds forms a)) &&
 match program (value_pc (order_value_core a)) with
 | None => true
 | Some _ => match order_successors program a with
   | None => false
   | Some outputs => forallb (fun b => snd (polynomial_row_bounds forms b)+
       potential_charge sites (value_pc (order_value_core a)) <=?
       fst (polynomial_row_bounds forms a)) outputs end end.
Definition polynomial_potential_check program exit initial rows sites forms upper :=
 order_check program exit initial rows && polynomial_forms_valid forms &&
 (snd (polynomial_row_bounds forms initial)<=?upper) &&
 forallb (polynomial_check_row program sites forms) rows.
Lemma polynomial_checked_values program exit initial rows sites forms upper :
 polynomial_potential_check program exit initial rows sites forms upper=true -> order_check program exit initial rows=true.
Proof. unfold polynomial_potential_check; rewrite !andb_true_iff; tauto. Qed.
Lemma polynomial_potential_nonnegative program exit initial rows sites forms upper s :
 polynomial_potential_check program exit initial rows sites forms upper=true -> orders_gamma rows s ->
 0<=polynomial_potential forms s.
Proof.
 unfold polynomial_potential_check; rewrite !andb_true_iff; intros [[[Hv Hf] Hu] Hr] [a [Ha Hg]].
 apply forallb_forall with (x:=a) in Hr; [|exact Ha].
 unfold polynomial_check_row in Hr; apply andb_true_iff in Hr as [Hn _]; apply Z.leb_le in Hn.
 pose proof (polynomial_row_sound _ _ _ Hf Hg); lia.
Qed.
Lemma polynomial_checked_initial_upper program exit initial rows sites forms upper s :
 polynomial_potential_check program exit initial rows sites forms upper=true -> order_gamma initial s ->
 polynomial_potential forms s<=upper.
Proof.
 unfold polynomial_potential_check; rewrite !andb_true_iff; intros [[[Hv Hf] Hu] Hr] Hg.
 apply Z.leb_le in Hu; pose proof (polynomial_row_sound _ _ _ Hf Hg); lia.
Qed.
Lemma polynomial_potential_local program exit initial rows sites forms upper s t :
 polynomial_potential_check program exit initial rows sites forms upper=true -> orders_gamma rows s ->
 order_step program s t -> 0<=order_increment sites s t /\
 polynomial_potential forms t+order_increment sites s t<=polynomial_potential forms s.
Proof.
 unfold polynomial_potential_check; rewrite !andb_true_iff; intros [[[Hv Hf] Hu] Hr] [a [Ha Hg]] Hstep.
 apply forallb_forall with (x:=a) in Hr; [|exact Ha].
 unfold polynomial_check_row in Hr; apply andb_true_iff in Hr as [_ Hr].
 destruct (program (value_pc (order_value_core a))) eqn:E.
 - destruct (order_successors program a) as [outputs|] eqn:F; [|discriminate].
   destruct (order_successors_sound _ _ _ _ _ Hg F Hstep) as [b [Hb Hbg]].
   apply forallb_forall with (x:=b) in Hr; [|exact Hb]. apply Z.leb_le in Hr.
   pose proof (polynomial_row_sound _ _ _ Hf Hg); pose proof (polynomial_row_sound _ _ _ Hf Hbg).
   unfold order_increment,order_pc; rewrite (proj1 (proj1 Hg)).
   unfold potential_charge in *; destruct (existsb (Z.eqb (value_pc (order_value_core a))) sites); split; lia.
 - unfold order_step,order_next,order_pc in Hstep; rewrite (proj1 (proj1 Hg)),E in Hstep; discriminate.
Qed.
Theorem polynomial_potential_prefix_bound program exit initial rows sites forms upper s t count length :
 polynomial_potential_check program exit initial rows sites forms upper=true -> order_gamma initial s ->
 counted_path (order_step program) (order_increment sites) s t count length -> 0<=count<=upper.
Proof.
 intros Hc Hi Hpath; pose proof (polynomial_checked_values _ _ _ _ _ _ _ Hc) as Hv.
 eapply potential_prefix_bound with (invariant:=orders_gamma rows) (potential:=polynomial_potential forms)
   (s:=s) (t:=t) (length:=length).
 - intros x y Hx Hxy; eapply order_check_closed; eauto.
 - intros x y Hx Hxy; eapply polynomial_potential_local; eauto.
 - intros x Hx; eapply polynomial_potential_nonnegative; eauto.
 - unfold order_check in Hv; apply andb_true_iff in Hv as [Hinit _]; eapply order_covered_sound; eauto.
 - eapply polynomial_checked_initial_upper; eauto.
 - exact Hpath.
Qed.
