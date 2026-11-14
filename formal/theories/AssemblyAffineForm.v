(* SPDX-License-Identifier: BSD-3-Clause
   Signed affine register forms, alias normalization and interval bounds.
   No count, timing, or producer state. *)
From Stdlib Require Import List ZArith Bool Lia.
From WcetProof Require Import RegisterIdentity Word32 AssemblyValueSemantics AssemblyValues.
Import ListNotations.
Open Scope Z_scope.
Definition affine_terms := list (register_name * Z).
Fixpoint affine_eval (terms : affine_terms) (regs : register_file Z) : Z :=
  match terms with [] => 0 | (r,c)::rest => c * register_read regs r + affine_eval rest regs end.
Definition affine_valid (terms : affine_terms) := forallb (fun term => loop_regular (fst term)) terms.
Fixpoint affine_insert r c (terms : affine_terms) : affine_terms :=
  match terms with
  | [] => [(canonical_register r,c)]
  | (s,d)::rest => if register_eqb r s then (s,c+d)::rest
      else (s,d)::affine_insert r c rest end.
Fixpoint affine_normalize terms :=
  match terms with [] => [] | (r,c)::rest => affine_insert r c (affine_normalize rest) end.
Lemma affine_insert_eval r c terms regs :
  affine_eval (affine_insert r c terms) regs = c*register_read regs r + affine_eval terms regs.
Proof.
  induction terms as [|[s d] rest IH]; cbn.
  - rewrite register_read_canonical; lia.
  - destruct (register_eqb r s) eqn:E; cbn.
    + apply register_eqb_spec in E; rewrite (register_alias_read _ _ _ _ E); ring.
    + rewrite IH; ring.
Qed.
Theorem affine_normalize_eval terms regs :
  affine_eval (affine_normalize terms) regs = affine_eval terms regs.
Proof. induction terms as [|[r c] rest IH]; cbn; [reflexivity|rewrite affine_insert_eval, IH; reflexivity]. Qed.
Lemma affine_insert_valid r c terms : loop_regular r=true -> affine_valid terms=true ->
  affine_valid (affine_insert r c terms)=true.
Proof.
  intros Hr; induction terms as [|[s d] rest IH]; cbn; intro H.
  - change (loop_regular (canonical_register r) && true = true).
    unfold loop_regular in *; rewrite register_key_canonical, Hr; reflexivity.
  - unfold affine_valid in H; cbn in H; apply andb_true_iff in H as [Hs Hrest].
    destruct (register_eqb r s); unfold affine_valid; cbn; rewrite Hs; cbn; auto.
Qed.
Lemma affine_normalize_valid terms : affine_valid terms=true -> affine_valid (affine_normalize terms)=true.
Proof.
  induction terms as [|[r c] rest IH]; cbn; [auto|].
  change (loop_regular r && affine_valid rest = true -> affine_valid (affine_insert r c (affine_normalize rest)) = true).
  rewrite andb_true_iff; intros [Hr Hrest].
  apply affine_insert_valid; auto.
Qed.
Definition affine_scale_lower c a := if 0 <=? c then c*interval_lower a else c*interval_upper a.
Definition affine_scale_upper c a := if 0 <=? c then c*interval_upper a else c*interval_lower a.
Lemma affine_scale_bounds c a x : interval_gamma a x ->
  affine_scale_lower c a <= c*x <= affine_scale_upper c a.
Proof.
  intros [_ H]; unfold affine_scale_lower,affine_scale_upper.
  destruct (0 <=? c) eqn:E; [apply Z.leb_le in E|apply Z.leb_gt in E]; nia.
Qed.
Fixpoint affine_lower terms regs := match terms with
  | [] => 0 | (r,c)::rest => affine_scale_lower c (register_read regs r)+affine_lower rest regs end.
Fixpoint affine_upper terms regs := match terms with
  | [] => 0 | (r,c)::rest => affine_scale_upper c (register_read regs r)+affine_upper rest regs end.
Theorem affine_bounds terms a s : affine_valid terms=true -> value_gamma a s ->
  affine_lower terms (value_registers a) <= affine_eval terms (loop_registers s) <=
  affine_upper terms (value_registers a).
Proof.
  intros Hv [_ [_ Hg]]; induction terms as [|[r c] rest IH]; cbn; [lia|].
  unfold affine_valid in Hv; cbn in Hv; apply andb_true_iff in Hv as [Hr Hrest].
  specialize (IH Hrest); change (loop_regular r=true) in Hr; unfold loop_regular in Hr; apply Nat.ltb_lt in Hr.
  pose proof (affine_scale_bounds c _ _ (Hg _ Hr)); unfold register_read in *; lia.
Qed.
Fixpoint affine_coefficient terms r := match terms with
  | [] => 0 | (s,c)::rest => (if register_eqb r s then c else 0)+affine_coefficient rest r end.
Lemma affine_eval_write terms regs rd v :
  affine_eval terms (register_write regs rd v) = affine_eval terms regs +
    affine_coefficient terms rd * (v-register_read regs rd).
Proof.
  induction terms as [|[r c] rest IH]; cbn; [ring|].
  destruct (register_eqb rd r) eqn:E.
  - apply register_eqb_spec in E; rewrite (register_write_alias _ _ _ _ _ E), IH.
    rewrite (register_alias_read _ _ _ _ E); ring.
  - rewrite register_write_distinct, IH; [ring|].
    intro H; apply register_eqb_spec in H; congruence.
Qed.
