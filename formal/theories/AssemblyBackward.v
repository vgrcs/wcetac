(* SPDX-License-Identifier: BSD-3-Clause
   Calculated backward interpretation of register operands, specialized to
   interval predicates. gamma(back a [lo,hi]) = gamma(a) intersect [lo,hi].
   This is the register/immediate specialization of thesis 6.6.4.2. *)
From Stdlib Require Import List ZArith Bool Lia.
From WcetProof Require Import RegisterIdentity Word32 AssemblyValueSemantics AssemblyValues.
Import ListNotations.
Open Scope Z_scope.
Definition backward_interval_gamma (a : option signed_interval) x :=
  match a with Some b => interval_gamma b x | None => False end.
Theorem backward_interval_exact a lo hi x :
  backward_interval_gamma (value_clip a lo hi) x <->
  interval_gamma a x /\ lo<=x<=hi.
Proof.
  unfold value_clip,backward_interval_gamma.
  destruct (Z.max (interval_lower a) lo <=? Z.min (interval_upper a) hi) eqn:E.
  - unfold interval_gamma; cbn; split.
    + intros [Hw H]; split; [split; [exact Hw|]|];
        pose proof (Z.le_max_l (interval_lower a) lo);
        pose proof (Z.le_max_r (interval_lower a) lo);
        pose proof (Z.le_min_l (interval_upper a) hi);
        pose proof (Z.le_min_r (interval_upper a) hi); lia.
    + intros [[Hw Ha] Hrange]; split; [exact Hw|]; split.
      * apply Z.max_lub; lia.
      * apply Z.min_glb; lia.
  - apply Z.leb_gt in E; split; [contradiction|].
    intros [[Hw Ha] Hrange].
    assert (Z.max (interval_lower a) lo <= x) by (apply Z.max_lub; lia).
    assert (x <= Z.min (interval_upper a) hi) by (apply Z.min_glb; lia).
    lia.
Qed.
(* Exactness entails leastness under concretization inclusion: every abstraction
   covering the concrete preimage also covers this result. No guessed bounds. *)
Theorem backward_interval_best a lo hi (candidate : option signed_interval) :
  (forall x, interval_gamma a x /\ lo<=x<=hi -> backward_interval_gamma candidate x) ->
  forall x, backward_interval_gamma (value_clip a lo hi) x -> backward_interval_gamma candidate x.
Proof. intros H x Hx; apply H; now apply backward_interval_exact in Hx. Qed.
Definition backward_register a r lo hi :=
  match value_clip (register_read (value_registers a) r) lo hi with
  | None => None
  | Some b => Some (ValueState (value_pc a) (register_write (value_registers a) r b) (value_zero a)) end.
Definition backward_value_gamma a s := match a with Some b => value_gamma b s | None => False end.
Theorem backward_register_exact a r lo hi s : loop_regular r=true ->
  (backward_value_gamma (backward_register a r lo hi) s <->
   value_gamma a s /\ lo<=register_read (loop_registers s) r<=hi).
Proof.
  intro Hreg; unfold loop_regular in Hreg; apply Nat.ltb_lt in Hreg.
  unfold backward_register.
  pose proof (backward_interval_exact (register_read (value_registers a) r) lo hi
    (register_read (loop_registers s) r)) as Hex.
  destruct (value_clip (register_read (value_registers a) r) lo hi) as [b|] eqn:E.
  - cbn in Hex; unfold backward_value_gamma; split.
    + intros [Hp [Hz Hr]].
      assert (Hb : interval_gamma b (register_read (loop_registers s) r)).
      { specialize (Hr _ Hreg); cbn in Hr; unfold register_write in Hr; rewrite Nat.eqb_refl in Hr; exact Hr. }
      apply Hex in Hb as [Hold Hbound]; split; [|exact Hbound].
      split; [exact Hp|]; split; [exact Hz|].
      intros k Hk; specialize (Hr k Hk); cbn in Hr; unfold register_write in Hr.
      destruct (Nat.eqb k (register_key r)) eqn:Ek; [apply Nat.eqb_eq in Ek; subst; exact Hold|exact Hr].
    + intros [Hg Hbound]; destruct Hg as [Hp [Hz Hr]].
      split; [exact Hp|]; split; [exact Hz|]. intros k Hk; unfold register_write; cbn.
      destruct (Nat.eqb k (register_key r)) eqn:Ek.
      * apply Nat.eqb_eq in Ek; subst; apply Hex; split; [apply Hr; exact Hreg|exact Hbound].
      * apply Hr; exact Hk.
  - cbn in Hex; unfold backward_value_gamma; split; [contradiction|].
    intros [Hg Hbound]; apply Hex; split; [apply (proj2 (proj2 Hg)); exact Hreg|exact Hbound].
Qed.
Definition backward_sign_partition a r :=
  (match backward_register a r word_minimum (-1) with Some b => [b] | None => [] end) ++
  (match backward_register a r 0 word_maximum with Some b => [b] | None => [] end).
Theorem backward_sign_partition_covers a r s : loop_regular r=true -> value_gamma a s ->
  exists b, In b (backward_sign_partition a r) /\ value_gamma b s.
Proof.
  intros Hreg Hg; pose proof Hreg as Hkey; unfold loop_regular in Hkey; apply Nat.ltb_lt in Hkey.
  pose proof (proj2 (proj2 Hg) _ Hkey) as Hword; destruct Hword as [Hword _].
  unfold backward_sign_partition.
  destruct (Z_lt_ge_dec (register_read (loop_registers s) r) 0) as [Hneg|Hpos].
  - assert (H : backward_value_gamma (backward_register a r word_minimum (-1)) s).
    { apply backward_register_exact; [exact Hreg|]; split; [exact Hg|]; unfold register_read in *; lia. }
    destruct (backward_register a r word_minimum (-1)) as [b|]; [|contradiction].
    exists b; split; [apply in_or_app; left; now left|exact H].
  - assert (H : backward_value_gamma (backward_register a r 0 word_maximum) s).
    { apply backward_register_exact; [exact Hreg|]; split; [exact Hg|]; unfold register_read in *; lia. }
    destruct (backward_register a r 0 word_maximum) as [b|]; [|contradiction].
    exists b; split; [apply in_or_app; right; now left|exact H].
Qed.
Theorem backward_sign_partition_refines a r b s : loop_regular r=true ->
  In b (backward_sign_partition a r) -> value_gamma b s -> value_gamma a s.
Proof.
  intros Hreg Hb Hs; unfold backward_sign_partition in Hb; apply in_app_or in Hb.
  destruct Hb as [Hb|Hb].
  - destruct (backward_register a r word_minimum (-1)) as [v|] eqn:E; cbn in Hb; [|contradiction].
    destruct Hb as [<-|[]].
    pose proof (backward_register_exact a r word_minimum (-1) s Hreg) as H.
    rewrite E in H; exact (proj1 (proj1 H Hs)).
  - destruct (backward_register a r 0 word_maximum) as [v|] eqn:E; cbn in Hb; [|contradiction].
    destruct Hb as [<-|[]].
    pose proof (backward_register_exact a r 0 word_maximum s Hreg) as H.
    rewrite E in H; exact (proj1 (proj1 H Hs)).
Qed.
Inductive backward_condition := BackwardLT | BackwardEQ | BackwardGT.
Definition backward_condition_holds condition x k := match condition with
  | BackwardLT => x<k | BackwardEQ => x=k | BackwardGT => k<x end.
Definition backward_condition_segment a r condition k := match condition with
  | BackwardLT => backward_register a r word_minimum (k-1)
  | BackwardEQ => backward_register a r k k
  | BackwardGT => backward_register a r (k+1) word_maximum end.
Theorem backward_condition_exact a r condition k s : loop_regular r=true ->
  (backward_value_gamma (backward_condition_segment a r condition k) s <->
   value_gamma a s /\ backward_condition_holds condition (register_read (loop_registers s) r) k).
Proof.
  intro Hreg; pose proof Hreg as Hkey; unfold loop_regular in Hkey; apply Nat.ltb_lt in Hkey.
  assert (Hword : value_gamma a s -> word_minimum<=register_read (loop_registers s) r<=word_maximum).
  { intro Hg; exact (proj1 (proj2 (proj2 Hg) _ Hkey)). }
  destruct condition; unfold backward_condition_segment,backward_condition_holds;
    rewrite backward_register_exact by exact Hreg; split;
    intros [Hg Hbound]; split; try exact Hg; specialize (Hword Hg); lia.
Qed.
(* Backward evaluation and meet are exact for a register operand and an
   interval target. Thus each of these calculated elementary segments is the
   best representable preimage, not merely a sound arbitrary restriction. *)
Theorem backward_condition_best a r condition k candidate : loop_regular r=true ->
  (forall s, value_gamma a s /\ backward_condition_holds condition
    (register_read (loop_registers s) r) k -> backward_value_gamma candidate s) ->
  forall s, backward_value_gamma (backward_condition_segment a r condition k) s ->
    backward_value_gamma candidate s.
Proof. intros Hreg H s Hs; apply H; now apply backward_condition_exact in Hs. Qed.
Definition backward_comparison_case a r condition k z :=
  match backward_condition_segment a r condition k with
  | None => []
  | Some b => [ValueState (value_pc b+4) (value_registers b) z] end.
Lemma backward_comparison_case_calculated a r condition k z :
  backward_comparison_case a r condition k z =
  match condition with
  | BackwardLT => value_compare_case a r z word_minimum (k-1)
  | BackwardEQ => value_compare_case a r z k k
  | BackwardGT => value_compare_case a r z (k+1) word_maximum end.
Proof.
  destruct condition; unfold backward_comparison_case,backward_condition_segment,
    backward_register,value_compare_case;
    repeat match goal with |- context [value_clip ?a ?lo ?hi] => destruct (value_clip a lo hi) end;
    reflexivity.
Qed.
Definition backward_compare_immediate a r k :=
  if loop_regular r then Some
    (backward_comparison_case a r BackwardEQ k true ++
     backward_comparison_case a r BackwardLT k false ++
     backward_comparison_case a r BackwardGT k false) else None.
Definition backward_instruction_successors ins a := match ins with
  | LoopCompareZero r => backward_compare_immediate a r 0
  | LoopCompareImmediate r k => backward_compare_immediate a r (word_wrap k)
  | _ => value_successors (fun _ => Some ins) a end.
Theorem backward_instruction_successors_correct ins a :
  backward_instruction_successors ins a = value_successors (fun _ => Some ins) a.
Proof.
  destruct ins; try reflexivity;
    unfold backward_instruction_successors,backward_compare_immediate;
    rewrite !backward_comparison_case_calculated; reflexivity.
Qed.
(* The operand image/preimage adjunction underlying backward evaluation.
   Predicates represent powersets; no finiteness or producer premise is used. *)
Definition backward_register_image (states : loop_state -> Prop) r x :=
  exists s, states s /\ register_read (loop_registers s) r=x.
Definition backward_register_preimage r (target : Z -> Prop) s :=
  target (register_read (loop_registers s) r).
Theorem backward_operand_adjunction states r target :
  (forall x, backward_register_image states r x -> target x) <->
  (forall s, states s -> backward_register_preimage r target s).
Proof.
  split.
  - intros H s Hs; apply H; exists s; auto.
  - intros H x [s [Hs <-]]; exact (H s Hs).
Qed.
Theorem backward_register_calculated a r lo hi s : loop_regular r=true ->
  (backward_value_gamma (backward_register a r lo hi) s <->
   value_gamma a s /\ backward_register_preimage r (fun x => lo<=x<=hi) s).
Proof. apply backward_register_exact. Qed.
