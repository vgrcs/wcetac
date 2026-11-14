(* SPDX-License-Identifier: BSD-3-Clause
   Immutable value-invariant validation for stored ordering flags.
   No count, progress rank, or producer convergence premise. *)
From Stdlib Require Import List ZArith Bool.
From WcetProof Require Import AssemblyValueSemantics AssemblyValues AssemblyValueAnalysis AssemblyOrderSemantics AssemblyOrderValues.
Import ListNotations.
Open Scope Z_scope.
Definition order_flag_included (a b : option bool) :=
  match a,b with _,None => true | Some x,Some y => Bool.eqb x y | None,Some _ => false end.
Lemma order_flag_included_sound a b x : order_flag_included a b=true ->
  order_flag_gamma a x -> order_flag_gamma b x.
Proof.
  destruct a as [a|], b as [b|]; cbn; auto; try discriminate.
  destruct a,b; cbn; congruence.
Qed.
Definition order_included a b :=
  value_included (order_value_core a) (order_value_core b) &&
  order_flag_included (order_value_signed a) (order_value_signed b) &&
  order_flag_included (order_value_unsigned a) (order_value_unsigned b).
Lemma order_included_sound a b s : order_included a b=true -> order_gamma a s -> order_gamma b s.
Proof.
  unfold order_included; rewrite !andb_true_iff.
  intros [[Hc Hs] Hu] [Hgc [Hgs Hgu]]; split.
  - eapply value_included_sound; eauto.
  - split; eapply order_flag_included_sound; eauto.
Qed.
Definition orders_gamma rows s := exists a, In a rows /\ order_gamma a s.
Definition order_covered rows a := existsb (order_included a) rows.
Lemma order_covered_sound rows a s : order_covered rows a=true -> order_gamma a s -> orders_gamma rows s.
Proof.
  unfold order_covered; rewrite existsb_exists; intros [b [Hb Hi]] Hs.
  exists b; split; [exact Hb|eapply order_included_sound; eauto].
Qed.
Definition order_check_row program exit rows a :=
  match program (value_pc (order_value_core a)) with
  | None => value_pc (order_value_core a) =? exit
  | Some _ => match order_successors program a with
      | None => false | Some outputs => forallb (order_covered rows) outputs end end.
Definition order_check program exit initial rows :=
  order_covered rows initial && forallb (order_check_row program exit rows) rows.
Theorem order_check_closed program exit initial rows s t :
  order_check program exit initial rows=true -> orders_gamma rows s ->
  order_step program s t -> orders_gamma rows t.
Proof.
  unfold order_check; rewrite andb_true_iff; intros [_ Hc] [a [Ha Hg]] Ht.
  apply forallb_forall with (x:=a) in Hc; [|exact Ha].
  unfold order_check_row in Hc.
  destruct (program (value_pc (order_value_core a))) eqn:E.
  - destruct (order_successors program a) as [xs|] eqn:F; [|discriminate].
    destruct (order_successors_sound _ _ _ _ _ Hg F Ht) as [b [Hb Hbg]].
    apply forallb_forall with (x:=b) in Hc; [|exact Hb].
    eapply order_covered_sound; eauto.
  - unfold order_step, order_next, order_pc in Ht.
    rewrite (proj1 (proj1 Hg)), E in Ht; discriminate.
Qed.
Inductive order_reachable program (initial : order_state) : order_state -> Prop :=
| OrderReachInitial : order_reachable program initial initial
| OrderReachStep s t : order_reachable program initial s -> order_step program s t ->
    order_reachable program initial t.
Theorem order_check_reachable program exit initial rows s t :
  order_check program exit initial rows=true -> order_gamma initial s ->
  order_reachable program s t -> orders_gamma rows t.
Proof.
  intros Hc Hi Hr; induction Hr.
  - eapply order_covered_sound; [|exact Hi].
    unfold order_check in Hc; now apply andb_true_iff in Hc as [Hc _].
  - eapply order_check_closed; eauto.
Qed.
Theorem order_check_no_false_exit program exit initial rows s :
  order_check program exit initial rows=true -> orders_gamma rows s ->
  program (order_pc s)=None -> order_pc s=exit.
Proof.
  unfold order_check; rewrite andb_true_iff; intros [_ Hc] [a [Ha Hg]] Hnone.
  apply forallb_forall with (x:=a) in Hc; [|exact Ha].
  unfold order_check_row in Hc; unfold order_pc in *.
  rewrite (proj1 (proj1 Hg)) in Hnone |- *.
  rewrite Hnone in Hc; now apply Z.eqb_eq in Hc.
Qed.
Theorem order_check_progress program exit initial rows s :
  order_check program exit initial rows=true -> orders_gamma rows s ->
  order_pc s=exit \/ exists t, order_step program s t.
Proof.
  intros Hc [a [Ha Hg]].
  destruct (program (value_pc (order_value_core a))) eqn:E.
  - right; unfold order_check in Hc; apply andb_true_iff in Hc as [_ Hc].
    apply forallb_forall with (x:=a) in Hc; [|exact Ha].
    unfold order_check_row in Hc; rewrite E in Hc.
    destruct (order_successors program a) as [xs|] eqn:F; [|discriminate].
    eapply order_successors_progress; eauto.
  - left; eapply order_check_no_false_exit; [exact Hc|exists a; eauto|].
    unfold order_pc; now rewrite (proj1 (proj1 Hg)).
Qed.
