(* SPDX-License-Identifier: BSD-3-Clause
   Exact rational arithmetic for the paper's equations (19) and (20).
   Q equality is setoid equality, not equality of fraction encodings. *)
From Stdlib Require Import QArith Qminmax Qround Lqa Bool.
Local Open Scope Q_scope.

Definition lr_contract_valid (theta rho : Q) : bool :=
  if Qlt_le_dec 0 rho then Qle_bool 0 theta else false.

Theorem lr_contract_valid_spec theta rho :
  lr_contract_valid theta rho = true <-> 0 <= theta /\ 0 < rho.
Proof.
  unfold lr_contract_valid. destruct (Qlt_le_dec 0 rho); split; intros H.
  - apply Qle_bool_iff in H. auto.
  - apply Qle_bool_iff. tauto.
  - discriminate.
  - destruct H as [_ H]. exfalso. lra.
Qed.

Definition lr_finish (theta rho arrival previous size : Q) : Q :=
  Qmax (arrival + theta) previous + size / rho.

Definition lr_ceiling (theta rho size : Q) : Z :=
  Z.max 1 (Qceiling (theta + size / rho)).

Lemma lr_qmax_upper x y z : x <= z -> y <= z -> Qmax x y <= z.
Proof. intros Hx Hy. destruct (Qlt_le_dec x y).
  - rewrite Q.max_r by lra. assumption.
  - rewrite Q.max_l by lra. assumption.
Qed.

Lemma lr_qmax_translation x y delta :
  Qmax (x + delta) (y + delta) == Qmax x y + delta.
Proof. apply Q.plus_max_distr_r. Qed.

Theorem lr_finish_monotone theta rho a a' v v' s s' :
  0 < rho -> a <= a' -> v <= v' -> s <= s' ->
  lr_finish theta rho a v s <= lr_finish theta rho a' v' s'.
Proof.
  intros Hr Ha Hv Hs. unfold lr_finish, Qdiv.
  apply Qplus_le_compat.
  - apply Q.max_le_compat; lra.
  - apply Qmult_le_compat_r; [exact Hs|].
    apply Qinv_le_0_compat. lra.
Qed.

Theorem lr_finish_translation theta rho a v s delta :
  lr_finish theta rho (a + delta) (v + delta) s ==
  lr_finish theta rho a v s + delta.
Proof.
  unfold lr_finish.
  setoid_replace (a + delta + theta) with ((a + theta) + delta) by ring.
  rewrite lr_qmax_translation. ring.
Qed.

Theorem lr_finish_diagonal theta rho clock size :
  0 <= theta ->
  lr_finish theta rho clock clock size == clock + theta + size / rho.
Proof. intros H. unfold lr_finish. rewrite Q.max_l by lra. reflexivity. Qed.

Theorem lr_ceiling_at_least_one theta rho size :
  1 <= inject_Z (lr_ceiling theta rho size).
Proof.
  change (inject_Z 1 <= inject_Z (lr_ceiling theta rho size)).
  rewrite <- Zle_Qle. unfold lr_ceiling. apply Z.le_max_l.
Qed.

Theorem lr_ceiling_outward theta rho size :
  theta + size / rho <= inject_Z (lr_ceiling theta rho size).
Proof.
  eapply Qle_trans; [apply Qle_ceiling|].
  rewrite <- Zle_Qle. unfold lr_ceiling. apply Z.le_max_r.
Qed.

Theorem lr_finish_bounded theta rho a v size upperSize clock charge :
  0 <= theta -> 0 < rho -> a <= clock -> v <= clock ->
  size <= upperSize -> theta + upperSize / rho <= charge ->
  lr_finish theta rho a v size <= clock + charge.
Proof.
  intros Ht Hr Ha Hv Hs Hd.
  eapply Qle_trans.
  - eapply lr_finish_monotone; eauto.
  - rewrite lr_finish_diagonal by exact Ht. lra.
Qed.

(* These finite max/add operations are the algebraic part of the pipeline
   calculation. Relating a concrete scheduler to these recurrences is a
   separate implementation correspondence obligation. *)
Definition lr_issue previousIssue previousThirdRetirement :=
  Qmax (previousIssue + 1) (previousThirdRetirement + 1).
Definition lr_decode issue extraFetch previousDecode dependencyRetirement :=
  Qmax (Qmax (issue + 1 + extraFetch) (previousDecode + 1))
       (dependencyRetirement + 1).
Definition lr_retire decode := decode + 2.

Theorem lr_issue_monotone i i' w w' :
  i <= i' -> w <= w' -> lr_issue i w <= lr_issue i' w'.
Proof. intros. unfold lr_issue. apply Q.max_le_compat; lra. Qed.

Theorem lr_decode_monotone i i' h h' d d' w w' :
  i <= i' -> h <= h' -> d <= d' -> w <= w' ->
  lr_decode i h d w <= lr_decode i' h' d' w'.
Proof.
  intros. unfold lr_decode. apply Q.max_le_compat; [apply Q.max_le_compat|]; lra.
Qed.

Theorem lr_retire_monotone d d' :
  d <= d' -> lr_retire d <= lr_retire d'.
Proof. unfold lr_retire. lra. Qed.

Theorem lr_counted_clock_monotone entry rounds rounds' misses misses' charge :
  rounds <= rounds' -> misses <= misses' -> 1 <= charge ->
  entry + rounds + (charge - 1) * misses <=
  entry + rounds' + (charge - 1) * misses'.
Proof. intros. apply Qplus_le_compat; [lra|].
  setoid_rewrite Qmult_comm. apply Qmult_le_compat_r; lra.
Qed.
