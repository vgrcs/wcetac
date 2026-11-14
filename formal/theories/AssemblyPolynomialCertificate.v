(* SPDX-License-Identifier: BSD-3-Clause
   Pastis-style proof-object certificates for arbitrary supported programs.
   Local identities are checked by Rocq; no Boolean producer answer replaces them. *)
From Stdlib Require Import List ZArith Bool Lia.
From WcetProof Require Import AssemblyValues AssemblyValueSemantics AssemblyOrderSemantics
 AssemblyOrderValues AssemblyOrderInvariant AssemblyPotentialBase AssemblyOrderPotential
 AssemblyPolynomial AssemblyPolynomialPotential PotentialCount.
Import ListNotations.
Open Scope Z_scope.
Record relational_certificate program exit initial rows sites forms upper : Prop := {
 relational_values : order_check program exit initial rows=true;
 relational_forms : polynomial_forms_valid forms=true;
 relational_initial_bound : snd (polynomial_row_bounds forms initial)<=upper;
 relational_nonnegative_rows : forallb (fun a => 0<=?fst (polynomial_row_bounds forms a)) rows=true;
 (* Every represented state and every actual successor, not just reachable states. *)
 relational_edges : forall a, In a rows -> forall s t, order_gamma a s -> order_step program s t ->
   polynomial_potential forms t+order_increment sites s t<=polynomial_potential forms s
}.
Lemma relational_initial program exit initial rows sites forms upper s :
 relational_certificate program exit initial rows sites forms upper -> order_gamma initial s -> orders_gamma rows s.
Proof.
 intros Hc Hi; destruct Hc as [Hv Hf Hu Hn He].
 unfold order_check in Hv; apply andb_true_iff in Hv as [Hv _]; eapply order_covered_sound; eauto.
Qed.
Lemma relational_closed program exit initial rows sites forms upper :
 relational_certificate program exit initial rows sites forms upper ->
 count_invariant_closed (order_step program) (orders_gamma rows).
Proof. intros Hc s t Hs Hstep; eapply order_check_closed; [exact (relational_values _ _ _ _ _ _ _ Hc)|exact Hs|exact Hstep]. Qed.
Lemma relational_nonnegative program exit initial rows sites forms upper s :
 relational_certificate program exit initial rows sites forms upper -> orders_gamma rows s ->
 0<=polynomial_potential forms s.
Proof.
 intros [Hv Hf Hu Hn He] [a [Ha Hg]].
 apply forallb_forall with (x:=a) in Hn; [|exact Ha]. apply Z.leb_le in Hn.
 pose proof (polynomial_row_sound _ _ _ Hf Hg); lia.
Qed.
Lemma relational_initial_upper program exit initial rows sites forms upper s :
 relational_certificate program exit initial rows sites forms upper -> order_gamma initial s ->
 polynomial_potential forms s<=upper.
Proof.
 intros [Hv Hf Hu Hn He] Hg; pose proof (polynomial_row_sound _ _ _ Hf Hg); lia.
Qed.
Lemma relational_local program exit initial rows sites forms upper s t :
 relational_certificate program exit initial rows sites forms upper -> orders_gamma rows s -> order_step program s t ->
 0<=order_increment sites s t /\ polynomial_potential forms t+order_increment sites s t<=polynomial_potential forms s.
Proof.
 intros [Hv Hf Hu Hn He] [a [Ha Hg]] Hstep; split.
 - unfold order_increment,potential_charge; destruct (existsb _ _); lia.
 - eapply He; eauto.
Qed.
Theorem relational_prefix_bound program exit initial rows sites forms upper s t count length :
 relational_certificate program exit initial rows sites forms upper -> order_gamma initial s ->
 counted_path (order_step program) (order_increment sites) s t count length -> 0<=count<=upper.
Proof.
 intros Hc Hi Hpath.
 eapply potential_prefix_bound with (invariant:=orders_gamma rows) (potential:=polynomial_potential forms)
 (s:=s) (t:=t) (length:=length).
 - eapply relational_closed; exact Hc.
 - intros x y Hx Hxy; eapply relational_local; eauto.
 - intros x Hx; eapply relational_nonnegative; eauto.
 - eapply relational_initial; eauto.
 - eapply relational_initial_upper; eauto.
 - exact Hpath.
Qed.

Theorem relational_prefix_initial program exit initial rows sites forms upper s t count length :
 relational_certificate program exit initial rows sites forms upper -> order_gamma initial s ->
 counted_path (order_step program) (order_increment sites) s t count length ->
 0<=count<=polynomial_potential forms s.
Proof.
 intros Hc Hi Hpath.
 eapply potential_prefix_bound with (invariant:=orders_gamma rows) (potential:=polynomial_potential forms)
 (s:=s) (t:=t) (length:=length).
 - eapply relational_closed; exact Hc.
 - intros x y Hx Hxy; eapply relational_local; eauto.
 - intros x Hx; eapply relational_nonnegative; eauto.
 - eapply relational_initial; eauto.
 - lia.
 - exact Hpath.
Qed.
