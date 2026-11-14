(* SPDX-License-Identifier: BSD-3-Clause
   Source-constant threshold widening for value production only. Constants
   bound abstract interval endpoints, never execution counts or unrolling. *)
From Stdlib Require Import List ZArith Bool Lia.
From WcetProof Require Import RegisterIdentity Word32 AssemblyValueSemantics
  AssemblyValues AssemblyValueAnalysis.
Import ListNotations.
Open Scope Z_scope.
Fixpoint value_threshold_lower thresholds v := match thresholds with
  | [] => word_minimum
  | t::rest => if t <=? v then Z.max t (value_threshold_lower rest v)
      else value_threshold_lower rest v end.
Fixpoint value_threshold_upper thresholds v := match thresholds with
  | [] => word_maximum
  | t::rest => if v <=? t then Z.min t (value_threshold_upper rest v)
      else value_threshold_upper rest v end.
Lemma value_threshold_lower_sound thresholds v x : word_minimum <= x -> v <= x ->
  value_threshold_lower thresholds v <= x.
Proof.
  intros Hw Hv; induction thresholds as [|t rest IH]; cbn; [exact Hw|].
  destruct (t <=? v) eqn:E; [apply Z.leb_le in E; apply Z.max_lub; lia|exact IH].
Qed.
Lemma value_threshold_upper_sound thresholds v x : x <= word_maximum -> x <= v ->
  x <= value_threshold_upper thresholds v.
Proof.
  intros Hw Hv; induction thresholds as [|t rest IH]; cbn; [exact Hw|].
  destruct (v <=? t) eqn:E; [apply Z.leb_le in E; apply Z.min_glb; lia|exact IH].
Qed.
Definition value_widen_thresholds thresholds a b := SignedInterval
  (if interval_lower b <? interval_lower a then value_threshold_lower thresholds (interval_lower b) else interval_lower a)
  (if interval_upper a <? interval_upper b then value_threshold_upper thresholds (interval_upper b) else interval_upper a).
Lemma value_widen_thresholds_left thresholds a b x : interval_gamma a x ->
  interval_gamma (value_widen_thresholds thresholds a b) x.
Proof.
  intros [Hw Ha]; split; [exact Hw|]; unfold value_widen_thresholds; cbn; split.
  - destruct (interval_lower b <? interval_lower a) eqn:E; [apply Z.ltb_lt in E|];
      [apply value_threshold_lower_sound|]; lia.
  - destruct (interval_upper a <? interval_upper b) eqn:E; [apply Z.ltb_lt in E|];
      [apply value_threshold_upper_sound|]; lia.
Qed.
Lemma value_widen_thresholds_right thresholds a b x : interval_gamma b x ->
  interval_gamma (value_widen_thresholds thresholds a b) x.
Proof.
  intros [Hw Hb]; split; [exact Hw|]; unfold value_widen_thresholds; cbn; split.
  - destruct (interval_lower b <? interval_lower a) eqn:E.
    + apply value_threshold_lower_sound; lia.
    + apply Z.ltb_ge in E; lia.
  - destruct (interval_upper a <? interval_upper b) eqn:E.
    + apply value_threshold_upper_sound; lia.
    + apply Z.ltb_ge in E; lia.
Qed.
Definition value_merge_thresholds thresholds a b := ValueState (value_pc a)
  (fun k => value_widen_thresholds thresholds (value_registers a k) (value_registers b k)) (value_zero a).
Lemma value_merge_thresholds_left thresholds a b s : value_gamma a s ->
  value_gamma (value_merge_thresholds thresholds a b) s.
Proof.
  intros [Hp [Hz Hr]]; split; [exact Hp|]; split; [exact Hz|].
  intros k Hk; apply value_widen_thresholds_left; auto.
Qed.
Lemma value_merge_thresholds_right thresholds a b s : value_same a b=true -> value_gamma b s ->
  value_gamma (value_merge_thresholds thresholds a b) s.
Proof.
  intros He [Hp [Hz Hr]]; apply value_same_sound in He as [Hpc Hzero].
  split; cbn; [congruence|]; split; cbn; [congruence|].
  intros k Hk; apply value_widen_thresholds_right; auto.
Qed.
Fixpoint value_insert_thresholds thresholds a rows := match rows with
  | [] => [a]
  | b::rest => if value_same b a then value_merge_thresholds thresholds b a :: rest
      else b :: value_insert_thresholds thresholds a rest end.
Definition value_expand_thresholds thresholds program frozen :=
  fold_left (fun rows a => match value_successors program a with
    | None => rows
    | Some outputs => fold_left (fun acc b => value_insert_thresholds thresholds b acc) outputs rows
    end) frozen frozen.
Fixpoint value_iterate_thresholds fuel thresholds program exit initial rows :=
  if value_check program exit initial rows then Some rows else match fuel with
  | O => None
  | S remaining => value_iterate_thresholds remaining thresholds program exit initial
      (value_expand_thresholds thresholds program rows) end.
Definition value_analyze_thresholds fuel thresholds program exit initial :=
  value_iterate_thresholds fuel thresholds program exit initial [initial].
Theorem value_iterate_thresholds_checked fuel thresholds program exit initial rows result :
  value_iterate_thresholds fuel thresholds program exit initial rows=Some result ->
  value_check program exit initial result=true.
Proof.
  revert rows; induction fuel; intros rows; cbn;
    destruct (value_check program exit initial rows) eqn:E; intros H;
    try discriminate; try (inversion H; subst; exact E); eauto.
Qed.
Theorem value_analyze_thresholds_sound fuel thresholds program exit initial result s t :
  value_analyze_thresholds fuel thresholds program exit initial=Some result ->
  value_gamma initial s -> value_reachable program s t -> values_gamma result t.
Proof.
  intros H Hi Hr; eapply value_check_reachable; [|exact Hi|exact Hr].
  eapply value_iterate_thresholds_checked; exact H.
Qed.
Definition value_instruction_thresholds instruction := match instruction with
  | LoopCompareZero _ => [-1;0;1]
  | LoopCompareImmediate _ k => let t := word_wrap k in [t-1;t;t+1]
  | _ => [] end.
Definition value_program_thresholds (code : list (Z*loop_instruction)) :=
  0 :: flat_map (fun entry => value_instruction_thresholds (snd entry)) code.
