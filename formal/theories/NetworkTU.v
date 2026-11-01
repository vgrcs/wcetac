(* SPDX-License-Identifier: BSD-3-Clause *)
(* Generic total-unimodularity proofs using MathComp's determinant theory.
   Incidence columns are differences of two at-most-one row indicators.
   This includes self-loops, parallel edges and restricted minors.  Signed
   row copies and signed unit-row extensions cover equality expansion and
   independent lower/upper bounds.  No TU test runs in the consumer. *)
From mathcomp Require Import boot ssralg matrix.
Set Implicit Arguments.
Unset Strict Implicit.
Unset Printing Implicit Defensive.
Import GRing.Theory.
Local Open Scope ring_scope.

Section NetworkMatrices.
Variable R : idomainType.

Definition unit_signed (x : R) : Prop := x = 0 \/ x = 1 \/ x = -1.

Definition one_hot {n} (p : 'I_n -> bool) : Prop :=
  forall i j, p i -> p j -> i = j.

Definition network_columns {m n} (A : 'M[R]_(m,n)) : Prop :=
  forall j, exists p q : 'I_m -> bool,
    one_hot p /\ one_hot q /\
    forall i, A i j = (p i)%:R - (q i)%:R.

Definition totally_unimodular {m n} (A : 'M[R]_(m,n)) : Prop :=
  forall k (rows : 'I_k -> 'I_m) (cols : 'I_k -> 'I_n),
    injective rows -> injective cols -> unit_signed (\det (mxsub rows cols A)).

Lemma unit_signed_product x y :
  unit_signed x -> unit_signed y -> unit_signed (x*y).
Proof.
move=> [->|[->|->]] [->|[->|->]];
  rewrite ?mul0r ?mulr0 ?mul1r ?mulr1 ?mulN1r ?oppr0 ?opprK;
  first [left; reflexivity | right; left; reflexivity | right; right; reflexivity].
Qed.

Lemma unit_signed_sign n : unit_signed ((-1 : R)^+n).
Proof.
rewrite -signr_odd; case: (odd n); rewrite ?expr0 ?expr1;
  first [right; left; reflexivity | right; right; reflexivity].
Qed.

Lemma one_hot_indicator n (p : 'I_n -> bool) i :
  one_hot p -> p i -> forall k, p k = (k == i).
Proof.
move=> Hp Hi k; apply/idP/eqP=> [Hk|->] //.
exact: (Hp k i Hk Hi).
Qed.

Lemma indicator_sum n (i : 'I_n) :
  \sum_(k < n) ((k == i)%:R : R) = 1.
Proof.
rewrite (bigD1 i) //= eqxx.
rewrite big1 ?addr0 // => k /negPf Hki.
by rewrite Hki.
Qed.

Lemma network_columns_submatrix m n k l (A : 'M[R]_(m,n))
    (rows : 'I_k -> 'I_m) (cols : 'I_l -> 'I_n) :
  network_columns A -> injective rows -> network_columns (mxsub rows cols A).
Proof.
move=> Hnet Hinj j.
case: (Hnet (cols j)) => p [q [Hp [Hq HA]]].
exists (p \o rows), (q \o rows); split.
- move=> i h Hi Hh. apply: Hinj. exact: (Hp _ _ Hi Hh).
- split.
  + move=> i h Hi Hh. apply: Hinj. exact: (Hq _ _ Hi Hh).
  + by move=> i; rewrite mxE HA.
Qed.

Lemma network_column_cases m n (A : 'M[R]_(m,n)) j :
  network_columns A ->
  (\sum_i A i j = 0) \/
  exists i c, unit_signed c /\ forall k, A k j = if k == i then c else 0.
Proof.
move=> Hnet. case: (Hnet j) => p [q [Hp [Hq HA]]].
case: (boolP [exists i, p i]) => [/existsP[ip Hip]|/existsPn Hp0];
case: (boolP [exists i, q i]) => [/existsP[iq Hiq]|/existsPn Hq0].
- left. under eq_bigr do rewrite HA (one_hot_indicator Hp Hip)
    (one_hot_indicator Hq Hiq).
  by rewrite sumrB !indicator_sum subrr.
- right. exists ip, 1. split; first by right; left.
  move=> k. rewrite HA (one_hot_indicator Hp Hip) (negPf (Hq0 k)) subr0.
  by case: (k == ip).
- right. exists iq, (-1). split; first by right; right.
  move=> k. rewrite HA (one_hot_indicator Hq Hiq) (negPf (Hp0 k)) sub0r.
  by case: (k == iq); rewrite ?oppr0.
- left. apply: big1 => i _.
  by rewrite HA (negPf (Hp0 i)) (negPf (Hq0 i)) subrr.
Qed.

Lemma zero_column_sums_det n (A : 'M[R]_n.+1) :
  (forall j, \sum_i A i j = 0) -> \det A = 0.
Proof.
move=> Hsum. apply/eqP/det0P.
exists (\row_i (1 : R)).
- apply/eqP=> Hzero.
  have Hentry := congr1 (fun v : 'rV[R]_n.+1 => v 0 0) Hzero.
  move: Hentry. rewrite !mxE => /eqP. by rewrite oner_eq0.
- apply/matrixP=> i j. rewrite !mxE.
  under eq_bigr do rewrite mxE mul1r.
  exact: Hsum.
Qed.

Lemma single_column_determinant n (A : 'M[R]_n.+1) i j c :
  (forall k, A k j = if k == i then c else 0) ->
  \det A = c * cofactor A i j.
Proof.
move=> Hcol. rewrite (expand_det_col _ j) (bigD1 i) //= Hcol eqxx.
rewrite big1 ?addr0 // => k /negPf Hki.
by rewrite Hcol Hki mul0r.
Qed.

Theorem network_columns_determinant n (A : 'M[R]_n) :
  network_columns A -> unit_signed (\det A).
Proof.
elim: n => [|n IH] in A *.
- move=> _. rewrite det_mx00. by right; left.
- move=> Hnet.
  case: (boolP [forall j, \sum_i A i j == 0]) => [/forallP Hbalanced|/forallPn Hsome].
  + left. apply: zero_column_sums_det => j. exact/eqP/Hbalanced.
  + case: Hsome => j /negP Hj.
    case: (network_column_cases j Hnet) => [Hsum|[i [c [Hc Hcol]]]].
    * exfalso. apply: Hj. exact/eqP.
    * rewrite (single_column_determinant Hcol) /cofactor.
      apply: unit_signed_product Hc _.
      apply: unit_signed_product (unit_signed_sign _) _.
      apply: IH.
      have Hminor : row' i (col' j A) = mxsub (lift i) (lift j) A.
        by apply/matrixP=> x y; rewrite !mxE.
      rewrite Hminor. apply: network_columns_submatrix Hnet _.
      exact: lift_inj.
Qed.

Theorem network_columns_tu m n (A : 'M[R]_(m,n)) :
  network_columns A -> totally_unimodular A.
Proof.
move=> Hnet k rows cols Hr Hc. apply: network_columns_determinant.
exact: network_columns_submatrix Hnet Hr.
Qed.

Definition incidence m n (source target : 'I_n -> 'I_m) : 'M[R]_(m,n) :=
  \matrix_(i,j) ((i == source j)%:R - (i == target j)%:R).

Theorem incidence_tu m n (source target : 'I_n -> 'I_m) :
  totally_unimodular (incidence source target).
Proof.
apply: network_columns_tu => j.
exists (fun i => i == source j), (fun i => i == target j); split.
- by move=> i k /eqP -> /eqP ->.
- split.
  + by move=> i k /eqP -> /eqP ->.
  + by move=> i; rewrite /incidence mxE.
Qed.

Lemma tu_arbitrary_minor m n (A : 'M[R]_(m,n)) :
  totally_unimodular A ->
  forall k (rows : 'I_k -> 'I_m) (cols : 'I_k -> 'I_n),
    unit_signed (\det (mxsub rows cols A)).
Proof.
move=> Htu k rows cols.
case: (boolP (injectiveb rows)) => [/injectiveP Hr|/injectivePn [i [j Hij Heq]]].
- case: (boolP (injectiveb cols)) => [/injectiveP Hc|/injectivePn [i [j Hij Heq]]].
  + exact: (Htu k rows cols Hr Hc).
  + left. rewrite -det_tr. apply: determinant_alternate Hij _.
    by move=> h; rewrite !mxE Heq.
- left. apply: determinant_alternate Hij _.
  by move=> h; rewrite !mxE Heq.
Qed.

Definition sparse_unit_row {m n} (A : 'M[R]_(m,n)) i : Prop :=
  exists p : 'I_n -> bool, exists c,
    one_hot p /\ unit_signed c /\ forall j, A i j = if p j then c else 0.

Lemma sparse_unit_row_restriction m n k l (A : 'M[R]_(m,n))
    (rows : 'I_k -> 'I_m) (cols : 'I_l -> 'I_n) i :
  injective cols -> sparse_unit_row A (rows i) ->
  sparse_unit_row (mxsub rows cols A) i.
Proof.
move=> Hinj [p [c [Hp [Hc HA]]]].
exists (p \o cols), c. split.
- move=> j h Hj Hh. apply: Hinj. exact: (Hp _ _ Hj Hh).
- split=> //. by move=> j; rewrite mxE HA.
Qed.

Lemma sparse_unit_row_cases m n (A : 'M[R]_(m,n)) i :
  sparse_unit_row A i ->
  (forall j, A i j = 0) \/
  exists j c, unit_signed c /\ forall k, A i k = if k == j then c else 0.
Proof.
move=> [p [c [Hp [Hc HA]]]].
case: (boolP [exists j, p j]) => [/existsP[j Hj]|/existsPn Hnone].
- right. exists j, c. split=> // k.
  by rewrite HA (one_hot_indicator Hp Hj).
- left=> j. by rewrite HA (negPf (Hnone j)).
Qed.

Lemma single_row_determinant n (A : 'M[R]_n.+1) i j c :
  (forall k, A i k = if k == j then c else 0) ->
  \det A = c * cofactor A i j.
Proof.
move=> Hrow. rewrite (expand_det_row _ i) (bigD1 j) //= Hrow eqxx.
rewrite big1 ?addr0 // => k /negPf Hkj.
by rewrite Hrow Hkj mul0r.
Qed.

Lemma unit_extension_minor m n (A : 'M[R]_(m,n)) :
  totally_unimodular A ->
  forall k (B : 'M[R]_k) (cols : 'I_k -> 'I_n) (mask : 'I_k -> bool),
  (forall i, mask i -> sparse_unit_row B i) ->
  (forall i, ~~ mask i -> exists r, forall j, B i j = A r (cols j)) ->
  unit_signed (\det B).
Proof.
move=> Htu. elim=> [|k IH] B cols mask Hunit Hbase.
- rewrite det_mx00. by right; left.
- case: (boolP [exists i, mask i]) => [/existsP[i Hi]|/existsPn Hnone].
  + case: (sparse_unit_row_cases (Hunit i Hi)) => [Hzero|[j [c [Hc Hrow]]]].
    * left. rewrite (expand_det_row _ i). apply: big1 => j _.
      by rewrite Hzero mul0r.
    * rewrite (single_row_determinant Hrow) /cofactor.
      apply: unit_signed_product Hc _.
      apply: unit_signed_product (unit_signed_sign _) _.
      apply: (IH _ (cols \o lift j) (mask \o lift i)).
      -- move=> r Hr.
         have Hminor : row' i (col' j B) = mxsub (lift i) (lift j) B.
           by apply/matrixP=> x y; rewrite !mxE.
         rewrite Hminor. apply: sparse_unit_row_restriction.
         ++ exact: lift_inj.
         ++ exact: (Hunit (lift i r) Hr).
      -- move=> r Hr. case: (Hbase (lift i r) Hr) => source Hsource.
         exists source => s. by rewrite !mxE Hsource.
  + have Hall : forall i, exists r, forall j, B i j = A r (cols j).
      by move=> i; apply: Hbase; exact: Hnone.
    case: (fin_all_exists Hall) => rows Hrows.
    have HB : B = mxsub rows cols A.
      by apply/matrixP=> i j; rewrite mxE Hrows.
    rewrite HB. apply: tu_arbitrary_minor. exact: Htu.
Qed.

Theorem unit_row_extension_preserves_tu m n l
    (A : 'M[R]_(m,n)) (B : 'M[R]_(l,n)) (mask : 'I_l -> bool) :
  totally_unimodular A ->
  (forall i, mask i -> sparse_unit_row B i) ->
  (forall i, ~~ mask i -> exists r, forall j, B i j = A r j) ->
  totally_unimodular B.
Proof.
move=> Htu Hunit Hbase k rows cols Hr Hc.
apply: (@unit_extension_minor m n A Htu k (mxsub rows cols B) cols (mask \o rows)).
- move=> i Hi. apply: sparse_unit_row_restriction Hc _.
  exact: (Hunit (rows i) Hi).
- move=> i Hi. case: (Hbase (rows i) Hi) => r Hr'.
  exists r => j. by rewrite mxE Hr'.
Qed.

Lemma unit_signed_product_family n (xs : 'I_n -> R) :
  (forall i, unit_signed (xs i)) -> unit_signed (\prod_i xs i).
Proof.
move=> Hxs. apply: (big_ind unit_signed).
- by right; left.
- exact: unit_signed_product.
- by move=> i _; exact: Hxs.
Qed.

Theorem signed_row_copies_preserve_tu m n l
    (A : 'M[R]_(m,n)) (rows : 'I_l -> 'I_m) (signs : 'I_l -> R) :
  totally_unimodular A -> (forall i, unit_signed (signs i)) ->
  totally_unimodular (\matrix_(i,j) (signs i * A (rows i) j)).
Proof.
move=> Htu Hsign k minor_rows minor_cols Hr Hc.
have Hmatrix :
  mxsub minor_rows minor_cols (\matrix_(i,j) (signs i * A (rows i) j)) =
  diag_mx (\row_i signs (minor_rows i)) *m
  mxsub (rows \o minor_rows) minor_cols A.
  by rewrite mul_diag_mx; apply/matrixP=> i j; rewrite !mxE.
rewrite Hmatrix det_mulmx det_diag.
apply: unit_signed_product.
- apply: unit_signed_product_family => i. rewrite mxE. exact: Hsign.
- apply: tu_arbitrary_minor. exact: Htu.
Qed.
End NetworkMatrices.

Print Assumptions incidence_tu.
Print Assumptions signed_row_copies_preserve_tu.
Print Assumptions unit_row_extension_preserves_tu.
