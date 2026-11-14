(* SPDX-License-Identifier: BSD-3-Clause
   Affine traversal bounds on the ordering extension. Value closure is checked
   separately; every possible branch destination must discharge its charge. *)
From Stdlib Require Import List ZArith Bool Lia.
From WcetProof Require Import RegisterIdentity Word32 AssemblyValueSemantics AssemblyValues
  AssemblyOrderSemantics AssemblyOrderValues AssemblyOrderInvariant PotentialCount
  AssemblyPotentialBase AssemblyAffineForm AssemblyAffinePotential.
Import ListNotations.
Open Scope Z_scope.
Definition order_potential terms offsets s := affine_potential terms offsets (order_core s).
Definition order_increment sites s (_ : order_state) := potential_charge sites (order_pc s).
Definition order_effects terms a instruction :=
  match instruction with
  | OrderBase ins => option_map (fun effect => [effect]) (affine_effect terms (order_value_core a) ins)
  | OrderBranch cond target => option_map
      (map (fun b => (0,value_pc (order_value_core b))))
      (order_successors (fun _ => Some instruction) a) end.
Lemma order_after_core ins s t : order_core (order_after ins s t)=t.
Proof. unfold order_after; destruct (order_comparison ins) as [[r k]|]; reflexivity. Qed.
Lemma order_effects_sound program terms a s t ins effects :
  order_gamma a s -> program (value_pc (order_value_core a))=Some ins ->
  order_effects terms a ins=Some effects -> order_step program s t ->
  exists delta next, In (delta,next) effects /\
    affine_eval terms (loop_registers (order_core t)) <=
      affine_eval terms (loop_registers (order_core s))+delta /\ order_pc t=next.
Proof.
  intros Hg Hi He Hstep; destruct ins as [ins|cond target].
  - unfold order_effects in He.
    destruct (affine_effect terms (order_value_core a) ins) as [[d n]|] eqn:E; [|discriminate].
    inversion He; subst effects.
    unfold order_step,order_next,order_pc in Hstep; rewrite (proj1 (proj1 Hg)),Hi in Hstep.
    destruct (loop_next (fun _ => Some ins) (order_core s)) as [u|] eqn:F; [|discriminate].
    inversion Hstep; subst t.
    destruct (affine_effect_sound (fun _ => Some ins) _ _ _ _ _ _ _ (proj1 Hg) eq_refl E F) as [Hd Hn].
    exists d,n; split; [now left|]. unfold order_pc; rewrite order_after_core; auto.
  - assert (Hs : order_step (fun _ => Some (OrderBranch cond target)) s t).
    { unfold order_step,order_next,order_pc in *.
      rewrite (proj1 (proj1 Hg)),Hi in Hstep; rewrite (proj1 (proj1 Hg)); exact Hstep. }
    unfold order_effects in He.
    destruct (order_successors (fun _ => Some (OrderBranch cond target)) a) as [xs|] eqn:E; [|discriminate].
    inversion He; subst effects.
    destruct (order_successors_sound _ _ _ _ _ Hg E Hs) as [b [Hb Hbg]].
    exists 0,(value_pc (order_value_core b)); split; [apply in_map_iff; exists b; auto|].
    split; [|exact (proj1 (proj1 Hbg))].
    unfold order_step,order_next in Hs; inversion Hs; cbn; lia.
Qed.
Definition order_potential_row program sites terms offsets a :=
  (0 <=? affine_lower terms (value_registers (order_value_core a))+
    potential_offset offsets (value_pc (order_value_core a))) &&
  match program (value_pc (order_value_core a)) with
  | None => true
  | Some ins => match order_effects terms a ins with
    | None => false
    | Some effects => forallb (fun e => fst e+potential_offset offsets (snd e)+
        potential_charge sites (value_pc (order_value_core a)) <=?
        potential_offset offsets (value_pc (order_value_core a))) effects end end.
Definition order_potential_check program exit initial rows sites terms offsets upper :=
  order_check program exit initial rows && affine_valid terms &&
  (affine_upper terms (value_registers (order_value_core initial))+
    potential_offset offsets (value_pc (order_value_core initial)) <=? upper) &&
  forallb (order_potential_row program sites terms offsets) rows.
Lemma order_potential_nonnegative program exit initial rows sites terms offsets upper s :
  order_potential_check program exit initial rows sites terms offsets upper=true ->
  orders_gamma rows s -> 0 <= order_potential terms offsets s.
Proof.
  unfold order_potential_check; rewrite !andb_true_iff; intros [[[Hv Hterms] Hu] Hrows] [a [Ha [Hg _]]].
  apply forallb_forall with (x:=a) in Hrows; [|exact Ha].
  unfold order_potential_row in Hrows; apply andb_true_iff in Hrows as [Hn _]; apply Z.leb_le in Hn.
  pose proof (affine_bounds _ _ _ Hterms Hg); destruct Hg as [Hp _].
  unfold order_potential,affine_potential; rewrite Hp; lia.
Qed.
Lemma order_potential_local program exit initial rows sites terms offsets upper s t :
  order_potential_check program exit initial rows sites terms offsets upper=true ->
  orders_gamma rows s -> order_step program s t ->
  0<=order_increment sites s t /\ order_potential terms offsets t+order_increment sites s t <= order_potential terms offsets s.
Proof.
  unfold order_potential_check; rewrite !andb_true_iff; intros [[[Hv Hterms] Hu] Hrows] [a [Ha Hg]] Hstep.
  apply forallb_forall with (x:=a) in Hrows; [|exact Ha].
  unfold order_potential_row in Hrows; apply andb_true_iff in Hrows as [_ Hc].
  destruct (program (value_pc (order_value_core a))) as [ins|] eqn:Hi.
  - destruct (order_effects terms a ins) as [effects|] eqn:E; [|discriminate].
    destruct (order_effects_sound _ _ _ _ _ _ _ Hg Hi E Hstep) as [d [n [Hin [Hd Hp]]]].
    apply forallb_forall with (x:=(d,n)) in Hc; [|exact Hin].
    apply Z.leb_le in Hc; change (d+potential_offset offsets n+
      potential_charge sites (value_pc (order_value_core a)) <= potential_offset offsets (value_pc (order_value_core a))) in Hc.
    unfold order_potential,affine_potential,order_increment; change (loop_pc (order_core t)=n) in Hp.
    rewrite Hp; unfold order_pc; rewrite (proj1 (proj1 Hg)).
    unfold potential_charge in *; destruct (existsb (Z.eqb (value_pc (order_value_core a))) sites); split; lia.
  - unfold order_step,order_next,order_pc in Hstep.
    rewrite (proj1 (proj1 Hg)),Hi in Hstep; discriminate.
Qed.
Theorem order_potential_prefix_bound program exit initial rows sites terms offsets upper s t count length :
  order_potential_check program exit initial rows sites terms offsets upper=true -> order_gamma initial s ->
  counted_path (order_step program) (order_increment sites) s t count length -> 0<=count<=upper.
Proof.
  intros Hc Hi Hpath.
  assert (Hv : order_check program exit initial rows=true).
  { unfold order_potential_check in Hc; rewrite !andb_true_iff in Hc; tauto. }
  eapply potential_prefix_bound with (invariant:=orders_gamma rows)
    (potential:=order_potential terms offsets) (s:=s) (t:=t) (length:=length).
  - intros x y Hx Hxy; eapply order_check_closed; eauto.
  - intros x y Hx Hxy; eapply order_potential_local; eauto.
  - intros x Hx; eapply order_potential_nonnegative; eauto.
  - unfold order_check in Hv; apply andb_true_iff in Hv as [Hinit _]. eapply order_covered_sound; eauto.
  - unfold order_potential_check in Hc; rewrite !andb_true_iff in Hc.
    destruct Hc as [[[Hv' Hterms] Hu] Hrows]; apply Z.leb_le in Hu.
    pose proof (affine_bounds _ _ _ Hterms (proj1 Hi)).
    unfold order_potential,affine_potential; rewrite (proj1 (proj1 Hi)); lia.
  - exact Hpath.
Qed.

Definition order_witness_check program exit initial rows sites witness :=
  order_potential_check program exit initial rows sites (affine_normalize (affine_witness_terms witness))
    (affine_witness_offsets witness) (affine_witness_upper witness).
