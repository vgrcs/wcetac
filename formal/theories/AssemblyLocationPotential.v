(* SPDX-License-Identifier: BSD-3-Clause
   Affine traversal bounds on the ordering extension. Value closure is checked
   separately; every possible branch destination must discharge its charge. *)
From Stdlib Require Import List ZArith Bool Lia.
From WcetProof Require Import RegisterIdentity Word32 AssemblyValueSemantics AssemblyValues
  AssemblyOrderSemantics AssemblyOrderValues AssemblyOrderInvariant PotentialCount
  AssemblyPotentialBase AssemblyAffineForm AssemblyAffinePotential AssemblyOrderPotential AssemblyLocationEffects.
Import ListNotations.
Open Scope Z_scope.
Definition location_potential forms offsets s :=
  affine_eval (location_terms forms (order_pc s)) (loop_registers (order_core s)) + potential_offset offsets (order_pc s).
Definition location_potential_row program sites forms offsets a :=
  (0 <=? affine_lower (location_terms forms (value_pc (order_value_core a))) (value_registers (order_value_core a))+
    potential_offset offsets (value_pc (order_value_core a))) &&
  match program (value_pc (order_value_core a)) with
  | None => true
  | Some ins => match location_effects forms a ins with
    | None => false
    | Some effects => forallb (fun e => fst e+potential_offset offsets (snd e)+
        potential_charge sites (value_pc (order_value_core a)) <=?
        potential_offset offsets (value_pc (order_value_core a))) effects end end.
Definition location_potential_check program exit initial rows sites forms offsets upper :=
  order_check program exit initial rows && location_valid forms &&
  (affine_upper (location_terms forms (value_pc (order_value_core initial))) (value_registers (order_value_core initial))+
    potential_offset offsets (value_pc (order_value_core initial)) <=? upper) &&
  forallb (location_potential_row program sites forms offsets) rows.
Lemma location_potential_nonnegative program exit initial rows sites forms offsets upper s :
  location_potential_check program exit initial rows sites forms offsets upper=true ->
  orders_gamma rows s -> 0 <= location_potential forms offsets s.
Proof.
  unfold location_potential_check; rewrite !andb_true_iff; intros [[[Hv Hterms] Hu] Hrows] [a [Ha [Hg _]]].
  apply forallb_forall with (x:=a) in Hrows; [|exact Ha].
  unfold location_potential_row in Hrows; apply andb_true_iff in Hrows as [Hn _]; apply Z.leb_le in Hn.
  pose proof (affine_bounds _ _ _ (location_valid_terms _ (value_pc (order_value_core a)) Hterms) Hg); destruct Hg as [Hp _].
  unfold location_potential,order_pc; rewrite Hp; lia.
Qed.
Lemma location_potential_local program exit initial rows sites forms offsets upper s t :
  location_potential_check program exit initial rows sites forms offsets upper=true ->
  orders_gamma rows s -> order_step program s t ->
  0<=order_increment sites s t /\ location_potential forms offsets t+order_increment sites s t <= location_potential forms offsets s.
Proof.
  unfold location_potential_check; rewrite !andb_true_iff; intros [[[Hv Hterms] Hu] Hrows] [a [Ha Hg]] Hstep.
  apply forallb_forall with (x:=a) in Hrows; [|exact Ha].
  unfold location_potential_row in Hrows; apply andb_true_iff in Hrows as [_ Hc].
  destruct (program (value_pc (order_value_core a))) as [ins|] eqn:Hi.
  - destruct (location_effects forms a ins) as [effects|] eqn:E; [|discriminate].
    destruct (location_effects_sound _ _ _ _ _ _ _ Hg Hi E Hstep) as [d [n [Hin [Hd Hp]]]].
    apply forallb_forall with (x:=(d,n)) in Hc; [|exact Hin].
    apply Z.leb_le in Hc; change (d+potential_offset offsets n+
      potential_charge sites (value_pc (order_value_core a)) <= potential_offset offsets (value_pc (order_value_core a))) in Hc.
    rewrite Hp in Hd; unfold location_potential,order_increment; rewrite Hp; unfold order_pc in *; rewrite (proj1 (proj1 Hg)) in *.
    unfold potential_charge in *; destruct (existsb (Z.eqb (value_pc (order_value_core a))) sites); split; lia.
  - unfold order_step,order_next,order_pc in Hstep.
    rewrite (proj1 (proj1 Hg)),Hi in Hstep; discriminate.
Qed.
Theorem location_potential_prefix_bound program exit initial rows sites forms offsets upper s t count length :
  location_potential_check program exit initial rows sites forms offsets upper=true -> order_gamma initial s ->
  counted_path (order_step program) (order_increment sites) s t count length -> 0<=count<=upper.
Proof.
  intros Hc Hi Hpath.
  assert (Hv : order_check program exit initial rows=true).
  { unfold location_potential_check in Hc; rewrite !andb_true_iff in Hc; tauto. }
  eapply potential_prefix_bound with (invariant:=orders_gamma rows)
    (potential:=location_potential forms offsets) (s:=s) (t:=t) (length:=length).
  - intros x y Hx Hxy; eapply order_check_closed; eauto.
  - intros x y Hx Hxy; eapply location_potential_local; eauto.
  - intros x Hx; eapply location_potential_nonnegative; eauto.
  - unfold order_check in Hv; apply andb_true_iff in Hv as [Hinit _]. eapply order_covered_sound; eauto.
  - unfold location_potential_check in Hc; rewrite !andb_true_iff in Hc.
    destruct Hc as [[[Hv' Hterms] Hu] Hrows]; apply Z.leb_le in Hu.
    pose proof (affine_bounds _ _ _ (location_valid_terms _ (value_pc (order_value_core initial)) Hterms) (proj1 Hi)).
    unfold location_potential,order_pc; rewrite (proj1 (proj1 Hi)); lia.
  - exact Hpath.
Qed.

Record location_witness := LocationWitness {
  location_witness_forms : location_forms;
  location_witness_offsets : list (Z*Z);
  location_witness_upper : Z
}.
Definition location_witness_check program exit initial rows sites witness :=
  location_potential_check program exit initial rows sites (location_witness_forms witness)
    (location_witness_offsets witness) (location_witness_upper witness).
Lemma location_checked_values program exit initial rows sites forms offsets upper :
  location_potential_check program exit initial rows sites forms offsets upper=true ->
  order_check program exit initial rows=true.
Proof. unfold location_potential_check; rewrite !andb_true_iff; tauto. Qed.
Lemma location_checked_initial_upper program exit initial rows sites forms offsets upper s :
  location_potential_check program exit initial rows sites forms offsets upper=true -> order_gamma initial s ->
  location_potential forms offsets s<=upper.
Proof.
  unfold location_potential_check; rewrite !andb_true_iff; intros [[[Hv Hterms] Hu] Hrows] [Hg _].
  apply Z.leb_le in Hu; pose proof (affine_bounds _ _ _
    (location_valid_terms _ (value_pc (order_value_core initial)) Hterms) Hg).
  unfold location_potential,order_pc; rewrite (proj1 Hg); lia.
Qed.
