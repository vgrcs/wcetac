(* SPDX-License-Identifier: BSD-3-Clause
   Calculated comparison segments retained as collecting environments.
   Boolean fields label saved outcomes; backward restrictions carry the values. *)
From Stdlib Require Import List ZArith Bool Lia.
From WcetProof Require Import RegisterIdentity Word32 WordBits AssemblyValueSemantics AssemblyValues AssemblyOrderSemantics AssemblyBackward.
Import ListNotations.
Open Scope Z_scope.
Definition order_flag_gamma (a : option bool) b :=
  match a with Some known => known=b | None => True end.
Definition order_flag_choices (a : option bool) :=
  match a with Some b => [b] | None => [false;true] end.
Lemma order_flag_choices_sound a b : order_flag_gamma a b -> In b (order_flag_choices a).
Proof. destruct a as [v|]; cbn; intro H; [subst; auto|destruct b; auto]. Qed.
Definition order_classify lo hi k : option bool :=
  if hi <? k then Some true else if k <=? lo then Some false else None.
Lemma order_classify_sound lo hi k x : lo<=x<=hi ->
  order_flag_gamma (order_classify lo hi k) (x <? k).
Proof.
  intro H; unfold order_classify; destruct (hi <? k) eqn:E.
  - apply Z.ltb_lt in E; cbn; symmetry; apply Z.ltb_lt; lia.
  - destruct (k <=? lo) eqn:F; cbn; auto.
    apply Z.leb_le in F; symmetry; apply Z.ltb_ge; lia.
Qed.
Definition order_unsigned_bounds (a : signed_interval) :=
  if interval_upper a <? 0 then
    (interval_lower a+word_modulus, interval_upper a+word_modulus)
  else if 0 <=? interval_lower a then (interval_lower a,interval_upper a)
  else (0,word_modulus-1).
Lemma order_unsigned_bounds_sound a x : interval_gamma a x ->
  fst (order_unsigned_bounds a)<=word_unsigned x<=snd (order_unsigned_bounds a).
Proof.
  intros [Hw Hx]; unfold order_unsigned_bounds.
  destruct (interval_upper a <? 0) eqn:E.
  - apply Z.ltb_lt in E; rewrite (word_unsigned_signed _ Hw).
    assert (F : (x <? 0)=true) by (apply Z.ltb_lt; lia).
    rewrite F; cbn; lia.
  - destruct (0 <=? interval_lower a) eqn:F.
    + apply Z.leb_le in F; rewrite (word_unsigned_signed _ Hw).
      assert (G : (x <? 0)=false) by (apply Z.ltb_ge; lia).
      rewrite G; cbn; lia.
    + change (0 <= word_unsigned x <= word_modulus-1).
      pose proof (word_unsigned_range x); lia.
Qed.
Record order_value := OrderValue {
  order_value_core : value_state;
  order_value_signed : option bool;
  order_value_unsigned : option bool
}.
Definition order_gamma a s :=
  value_gamma (order_value_core a) (order_core s) /\
  order_flag_gamma (order_value_signed a) (order_signed_less s) /\
  order_flag_gamma (order_value_unsigned a) (order_unsigned_less s).
Definition order_value_after instruction previous next :=
  match order_comparison instruction with
  | Some (r,k) =>
    if loop_regular r then
      let a := register_read (value_registers next) r in
      let '(lo,hi) := order_unsigned_bounds a in
      OrderValue next (order_classify (interval_lower a) (interval_upper a) k)
        (order_classify lo hi (word_unsigned k))
    else OrderValue next None None
  | None => OrderValue next (order_value_signed previous) (order_value_unsigned previous)
  end.
Lemma order_value_after_sound instruction a s b t :
  order_gamma a s -> value_gamma b t ->
  order_gamma (order_value_after instruction a b) (order_after instruction s t).
Proof.
  intros [Ha [Hs Hu]] Hb; unfold order_value_after, order_after.
  destruct (order_comparison instruction) as [[r k]|]; [|exact (conj Hb (conj Hs Hu))].
  destruct (loop_regular r) eqn:E; [|exact (conj Hb (conj I I))].
  unfold loop_regular in E; apply Nat.ltb_lt in E.
  pose proof (proj2 (proj2 Hb) _ E) as Hr.
  unfold register_read in *.
  destruct (order_unsigned_bounds (value_registers b (register_key r))) as [lo hi] eqn:F.
  unfold order_gamma; cbn; split; [exact Hb|]; split.
  - apply order_classify_sound; exact (proj2 Hr).
  - apply order_classify_sound.
    pose proof (order_unsigned_bounds_sound _ _ Hr) as H; rewrite F in H; exact H.
Qed.
Definition order_relocate a p := ValueState p (value_registers a) (value_zero a).
Definition order_branch_value a condition target sl ul :=
  OrderValue (order_relocate (order_value_core a)
    (if order_condition_test condition (value_zero (order_value_core a)) sl ul
     then target else value_pc (order_value_core a)+4))
    (order_value_signed a) (order_value_unsigned a).
(* The base CMP transformer extracts <, = and > interval segments. The
   signed/unsigned adapter further restricts each segment to the negative and
   nonnegative word bands by backward interpretation of its register operand.
   Keeping each full environment makes later writes transform the segment,
   rather than reapplying a stale comparison projection at the branch. *)
Definition order_compare_segments instruction next :=
  match order_comparison instruction with
  | Some (r,_) => if loop_regular r then backward_sign_partition next r else [next]
  | None => [next] end.
Lemma order_compare_segments_exact instruction next s :
  (exists b, In b (order_compare_segments instruction next) /\ value_gamma b s) <->
  value_gamma next s.
Proof.
  unfold order_compare_segments.
  destruct (order_comparison instruction) as [[r k]|].
  - destruct (loop_regular r) eqn:E.
    + split.
      * intros [b [Hb Hs]]; eapply backward_sign_partition_refines; eauto.
      * intro Hs; now apply backward_sign_partition_covers.
    + cbn; split; [intros [b [[<-|[]] Hs]]; exact Hs|intro Hs; exists next; auto].
  - cbn; split; [intros [b [[<-|[]] Hs]]; exact Hs|intro Hs; exists next; auto].
Qed.
Definition order_base_outputs instruction a outputs :=
  flat_map (fun next => map (order_value_after instruction a)
    (order_compare_segments instruction next)) outputs.
Definition order_successors program a : option (list order_value) :=
  match program (value_pc (order_value_core a)) with
  | None => None
  | Some (OrderBase instruction) =>
      option_map (order_base_outputs instruction a)
        (backward_instruction_successors instruction (order_value_core a))
  | Some (OrderBranch condition target) => Some
      (flat_map (fun sl => map (order_branch_value a condition target sl)
        (order_flag_choices (order_value_unsigned a)))
        (order_flag_choices (order_value_signed a))) end.
Theorem order_successors_sound program a s t outputs :
  order_gamma a s -> order_successors program a=Some outputs ->
  order_step program s t -> exists b, In b outputs /\ order_gamma b t.
Proof.
  intros Hg Ho Ht; destruct Hg as [Hcore [Hs Hu]].
  assert (Hg : order_gamma a s) by (exact (conj Hcore (conj Hs Hu))).
  destruct Hcore as [Hp [Hz Hr]].
  unfold order_successors in Ho; unfold order_step, order_next, order_pc in Ht.
  rewrite Hp in Ht.
  destruct (program (value_pc (order_value_core a))) as [[ins|cond target]|] eqn:E; [| |discriminate].
  - rewrite backward_instruction_successors_correct in Ho.
    destruct (value_successors (fun _ => Some ins) (order_value_core a)) as [xs|] eqn:F; [|discriminate].
    destruct (loop_next (fun _ => Some ins) (order_core s)) as [u|] eqn:G; [|discriminate].
    inversion Ho; inversion Ht; subst.
    destruct (value_successors_sound _ _ _ _ _ (proj1 Hg) F G) as [b [Hb Hbg]].
    destruct (proj2 (order_compare_segments_exact ins b u) Hbg) as [c [Hc Hcg]].
    exists (order_value_after ins a c); split.
    + unfold order_base_outputs; apply in_flat_map; exists b; split; [exact Hb|].
      apply in_map; exact Hc.
    + now apply order_value_after_sound.
  - inversion Ho; inversion Ht; subst.
    exists (order_branch_value a cond target (order_signed_less s) (order_unsigned_less s)); split.
    + apply in_flat_map; exists (order_signed_less s); split.
      * now apply order_flag_choices_sound.
      * apply in_map; now apply order_flag_choices_sound.
    + unfold order_gamma, order_branch_value, order_relocate; cbn.
      split; [|exact (conj Hs Hu)]. unfold value_gamma; cbn; rewrite Hz.
      split; [reflexivity|]; split; [reflexivity|exact Hr].
Qed.
Theorem order_successors_progress program a s outputs :
  order_gamma a s -> order_successors program a=Some outputs ->
  exists t, order_step program s t.
Proof.
  intros [Hg Hflags] Ho; unfold order_successors in Ho.
  unfold order_step, order_next, order_pc; rewrite (proj1 Hg).
  destruct (program (value_pc (order_value_core a))) as [[ins|cond target]|]; [| |discriminate].
  - rewrite backward_instruction_successors_correct in Ho.
    destruct (value_successors (fun _ => Some ins) (order_value_core a)) as [xs|] eqn:E; [|discriminate].
    destruct (value_successors_progress _ _ _ _ Hg E) as [t Ht].
    unfold loop_step in Ht; rewrite Ht; eexists; reflexivity.
  - eexists; reflexivity.
Qed.
