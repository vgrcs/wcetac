(* SPDX-License-Identifier: BSD-3-Clause
   Independent immutable progress ranks for all uncounted ordering successors. *)
From Stdlib Require Import List ZArith Bool Lia.
From WcetProof Require Import AssemblyValues AssemblyOrderSemantics AssemblyOrderValues
  AssemblyOrderInvariant AssemblyOrderPotential AssemblyPotentialBase AssemblyAffineForm AssemblyAffinePotential.
Import ListNotations.
Open Scope Z_scope.
Definition order_progress_row program sites ranks cap a :=
  let pc := value_pc (order_value_core a) in
  (0 <=? potential_offset ranks pc) && (potential_offset ranks pc <=? cap) &&
  if existsb (Z.eqb pc) sites then true else
  match program pc with
  | None => true
  | Some _ => match order_successors program a with
    | None => false
    | Some outputs => forallb (fun b => potential_offset ranks (value_pc (order_value_core b))
        <? potential_offset ranks pc) outputs end end.
Definition order_progress_check program exit rows sites ranks cap :=
  (0 <=? cap) && (match program exit with None => true | Some _ => false end) &&
  forallb (order_progress_row program sites ranks cap) rows.
Lemma order_progress_cap program exit rows sites ranks cap :
  order_progress_check program exit rows sites ranks cap=true -> 0<=cap.
Proof. unfold order_progress_check; rewrite !andb_true_iff; intros [[H _] _]; now apply Z.leb_le in H. Qed.
Lemma order_progress_exit program exit rows sites ranks cap :
  order_progress_check program exit rows sites ranks cap=true -> program exit=None.
Proof. unfold order_progress_check; rewrite !andb_true_iff; intros [[_ H] _].
  destruct (program exit); [discriminate|reflexivity]. Qed.
Lemma order_progress_bounds program exit rows sites ranks cap s :
  order_progress_check program exit rows sites ranks cap=true -> orders_gamma rows s ->
  0<=potential_offset ranks (order_pc s)<=cap.
Proof.
  unfold order_progress_check; rewrite !andb_true_iff; intros [_ Hrows] [a [Ha Hg]].
  apply forallb_forall with (x:=a) in Hrows; [|exact Ha].
  unfold order_progress_row in Hrows; apply andb_true_iff in Hrows as [H _].
  apply andb_true_iff in H as [Hl Hu]; apply Z.leb_le in Hl,Hu.
  unfold order_pc; rewrite (proj1 (proj1 Hg)); auto.
Qed.
Lemma order_progress_uncounted program exit rows sites ranks cap s t :
  order_progress_check program exit rows sites ranks cap=true -> orders_gamma rows s ->
  order_step program s t -> order_increment sites s t=0 ->
  potential_offset ranks (order_pc t)<potential_offset ranks (order_pc s).
Proof.
  unfold order_progress_check; rewrite !andb_true_iff; intros [_ Hrows] [a [Ha Hg]] Hstep Hz.
  apply forallb_forall with (x:=a) in Hrows; [|exact Ha].
  unfold order_progress_row in Hrows; apply andb_true_iff in Hrows as [_ Hrows].
  unfold order_increment,potential_charge,order_pc in Hz; rewrite (proj1 (proj1 Hg)) in Hz.
  destruct (existsb (Z.eqb (value_pc (order_value_core a))) sites); [discriminate|].
  destruct (program (value_pc (order_value_core a))) eqn:E.
  - destruct (order_successors program a) as [outputs|] eqn:F; [|discriminate].
    destruct (order_successors_sound _ _ _ _ _ Hg F Hstep) as [b [Hb Hbg]].
    apply forallb_forall with (x:=b) in Hrows; [|exact Hb].
    apply Z.ltb_lt in Hrows; unfold order_pc; now rewrite (proj1 (proj1 Hg)),(proj1 (proj1 Hbg)).
  - unfold order_step,order_next,order_pc in Hstep.
    rewrite (proj1 (proj1 Hg)),E in Hstep; discriminate.
Qed.
Lemma order_checked_values program exit initial rows sites terms offsets upper :
  order_potential_check program exit initial rows sites terms offsets upper=true ->
  order_check program exit initial rows=true.
Proof. unfold order_potential_check; rewrite !andb_true_iff; tauto. Qed.
Lemma order_checked_initial_upper program exit initial rows sites terms offsets upper s :
  order_potential_check program exit initial rows sites terms offsets upper=true -> order_gamma initial s ->
  order_potential terms offsets s<=upper.
Proof.
  unfold order_potential_check; rewrite !andb_true_iff; intros [[[Hv Hterms] Hu] Hrows] [Hg _].
  apply Z.leb_le in Hu; pose proof (affine_bounds _ _ _ Hterms Hg).
  unfold order_potential,affine_potential; rewrite (proj1 Hg); lia.
Qed.
