(* SPDX-License-Identifier: BSD-3-Clause
   Value-only threshold iteration. Fuel limits search, never traversal counts. *)
From Stdlib Require Import List ZArith Bool.
From WcetProof Require Import AssemblyValueSemantics AssemblyValues AssemblyValueAnalysis AssemblyValueThresholds
  AssemblyOrderSemantics AssemblyOrderValues AssemblyOrderInvariant.
Import ListNotations.
Open Scope Z_scope.
Definition order_flags_same (x y : option bool) := match x,y with
  | None,None => true | Some a,Some b => Bool.eqb a b | _,_ => false end.
Lemma order_flags_same_sound x y : order_flags_same x y=true -> x=y.
Proof. destruct x as [[]|],y as [[]|]; cbn; congruence. Qed.
Definition order_value_same a b := value_same (order_value_core a) (order_value_core b) &&
  order_flags_same (order_value_signed a) (order_value_signed b) &&
  order_flags_same (order_value_unsigned a) (order_value_unsigned b).
Definition order_value_merge thresholds a b := OrderValue
  (value_merge_thresholds thresholds (order_value_core a) (order_value_core b))
  (order_value_signed a) (order_value_unsigned a).
Lemma order_value_merge_left thresholds a b s : order_gamma a s ->
  order_gamma (order_value_merge thresholds a b) s.
Proof. intros [Hg Hf]; split; [now apply value_merge_thresholds_left|exact Hf]. Qed.
Lemma order_value_merge_right thresholds a b s : order_value_same a b=true -> order_gamma b s ->
  order_gamma (order_value_merge thresholds a b) s.
Proof.
  unfold order_value_same; rewrite !andb_true_iff; intros [[He Hsl] Hul] [Hg [Hs Hu]].
  apply order_flags_same_sound in Hsl,Hul.
  unfold order_gamma,order_value_merge; cbn; split.
  - eapply value_merge_thresholds_right; eauto.
  - now rewrite Hsl,Hul.
Qed.
Fixpoint order_value_insert thresholds a rows := match rows with
  | [] => [a]
  | b::rest => if order_value_same b a then order_value_merge thresholds b a::rest
      else b::order_value_insert thresholds a rest end.
Definition order_value_expand thresholds program frozen :=
  fold_left (fun rows a => match order_successors program a with
    | None => rows
    | Some outputs => fold_left (fun acc b => order_value_insert thresholds b acc) outputs rows end) frozen frozen.
Fixpoint order_value_iterate fuel thresholds program exit initial rows :=
  if order_check program exit initial rows then Some rows else match fuel with
  | O => None | S remaining => order_value_iterate remaining thresholds program exit initial
      (order_value_expand thresholds program rows) end.
Definition order_value_analyze fuel thresholds program exit initial :=
  order_value_iterate fuel thresholds program exit initial [initial].
Theorem order_value_iterate_checked fuel thresholds program exit initial rows result :
  order_value_iterate fuel thresholds program exit initial rows=Some result ->
  order_check program exit initial result=true.
Proof.
  revert rows; induction fuel; intro rows; cbn;
    destruct (order_check program exit initial rows) eqn:E; intros H;
    try discriminate; try (inversion H; subst; exact E); eauto.
Qed.
Theorem order_value_analyze_sound fuel thresholds program exit initial result s t :
  order_value_analyze fuel thresholds program exit initial=Some result ->
  order_gamma initial s -> order_reachable program s t -> orders_gamma result t.
Proof. intros H Hi Hr; eapply order_check_reachable; [|exact Hi|exact Hr].
  eapply order_value_iterate_checked; exact H. Qed.
Definition order_program_thresholds (code : list (Z*order_instruction)) :=
  0::flat_map (fun entry => match snd entry with
    | OrderBase ins => value_instruction_thresholds ins | _ => [] end) code.
