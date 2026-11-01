(* SPDX-License-Identifier: BSD-3-Clause *)
From mathcomp Require Import boot ssralg ssrnum ssrint matrix mxalgebra.
From WcetProof Require Import NetworkTU NetworkIntegral NetworkOptimal.
From WcetPolyhedra Require Import inner_product vector_order simplex.
Set Implicit Arguments.
Unset Strict Implicit.
Unset Printing Implicit Defensive.
Import GRing.Theory Num.Theory.
Local Open Scope ring_scope.

Section BoundMatrices.
Variable R : idomainType.
Variables m n : nat.
Variable A : 'M[R]_(m,n).

Definition with_identity := col_mx A (1%:M : 'M[R]_n).
Definition box_matrix := col_mx with_identity (-with_identity).

Lemma with_identity_tu : totally_unimodular A -> totally_unimodular with_identity.
Proof.
move=> Htu.
pose mask (i : 'I_(m+n)) := if split i is inl _ then false else true.
apply: (@unit_row_extension_preserves_tu R m n (m+n) A with_identity mask Htu).
- move=> i. rewrite /mask. case E: (split i)=> [k|k] // _.
  exists (fun j => k == j), 1; split.
  + by move=> j l /eqP <- /eqP <-.
  + split; first by right; left.
    move=> j; rewrite /with_identity !mxE E !mxE /=.
    by case: (k == j).
- move=> i. rewrite /mask. case E: (split i)=> [k|k] // _.
  exists k=> j. by rewrite /with_identity !mxE E.
Qed.

Lemma box_matrix_tu : totally_unimodular A -> totally_unimodular box_matrix.
Proof.
move=> Htu.
pose rows (i : 'I_((m+n)+(m+n))) :=
  match split i with inl k => k | inr k => k end.
pose signs (i : 'I_((m+n)+(m+n))) : R :=
  if split i is inl _ then 1 else -1.
have HE : box_matrix = \matrix_(i,j) (signs i * with_identity (rows i) j).
  apply/matrixP=> i j; rewrite /box_matrix !mxE /signs /rows.
  by case: (split i)=> k; rewrite ?mxE ?mul1r ?mulN1r.
rewrite HE. apply: signed_row_copies_preserve_tu; first exact: with_identity_tu.
by move=> i; rewrite /signs; case: (split i)=> k; [right; left|right; right].
Qed.
Definition box_rhs (b : 'cV[R]_m) (lower upper : 'cV[R]_n) :=
  col_mx (col_mx b lower) (col_mx (-b) (-upper)).
End BoundMatrices.

Section BoundSemantics.
Variable R : realFieldType.
Variables m n : nat.
Variable A : 'M[R]_(m,n).
Variables b : 'cV[R]_m.
Variables lower upper : 'cV[R]_n.

Lemma box_matrix_pointed : Simplex.pointed (box_matrix A).
Proof.
have Hfirst : (with_identity A <= box_matrix A)%MS.
  have := submx_refl (box_matrix A).
  by rewrite /box_matrix col_mx_sub => /andP [].
have Hunit : (1%:M <= with_identity A)%MS.
  have := submx_refl (with_identity A).
  by rewrite /with_identity col_mx_sub => /andP [].
have Hrank := mxrankS (submx_trans Hunit Hfirst).
by move: Hrank; rewrite mxrank1.
Qed.

Lemma box_polyhedronE (x : 'cV[R]_n) :
  (x \in Simplex.polyhedron (box_matrix A) (box_rhs b lower upper)) =
  ((A *m x == b) && (lower <=m x) && (x <=m upper)).
Proof.
rewrite inE /box_matrix /with_identity /box_rhs !mul_col_mx mulNmx
  !mul_col_mx !mul1mx !opp_col_mx !col_mx_lev !lev_opp2.
rewrite -andbA [X in _ && X]andbCA andbA -eqv_le eq_sym.
by rewrite andbA.
Qed.
End BoundSemantics.

Section IntegralBoundedFlows.
Variable R : realFieldType.
Variable embed : {rmorphism int -> R}.
Variables v e : nat.
Variables source target : 'I_e -> 'I_v.
Variable balance : 'cV[int]_v.
Variable capacity : 'cV[int]_e.
Let N := incidence (int : idomainType) source target.
Let NR := map_mx embed N.
Let bR := map_mx embed balance.
Let uR := map_mx embed capacity.
Definition bounded_network_feasible (x : 'cV[R]_e) : bool :=
  (NR *m x == bR) && (0 <=m x) && (x <=m uR).

Theorem bounded_network_integral_maximum (weight : 'cV[R]_e) :
  weight >=m 0 -> (exists x, bounded_network_feasible x) ->
  exists z : 'cV[int]_e,
    bounded_network_feasible (map_mx embed z) /\
    forall y, bounded_network_feasible y ->
      '[weight,y] <= '[weight,map_mx embed z].
Proof.
move=> Hweight [x Hx].
pose C := box_matrix N.
pose d := box_rhs balance (0 : 'cV[int]_e) capacity.
have HC : map_mx embed C = box_matrix NR.
  by rewrite /C /box_matrix /with_identity !map_col_mx map_mxN !map_col_mx !map_mx1.
have Hd : map_mx embed d = box_rhs bR (0 : 'cV[R]_e) uR.
  by rewrite /d /box_rhs !map_col_mx !map_mxN map_mx0.
have HE y : (y \in Simplex.polyhedron (map_mx embed C) (map_mx embed d)) =
    bounded_network_feasible y.
  by rewrite HC Hd box_polyhedronE.
have HCtu : totally_unimodular C.
  apply: box_matrix_tu. exact: incidence_tu.
have HCpointed : Simplex.pointed (map_mx embed C).
  rewrite HC. exact: box_matrix_pointed.
have HCfeas : Simplex.feasible (map_mx embed C) (map_mx embed d).
  apply/Simplex.feasibleP. exists x. by rewrite HE.
have Hlower : exists K, forall y,
    y \in Simplex.polyhedron (map_mx embed C) (map_mx embed d) ->
      K <= '[-weight,y].
  exists (- '[weight,uR])=> y. rewrite HE /bounded_network_feasible.
  move/andP=> [_ Hupper].
  rewrite vdotNl lerN2. exact: vdot_lev Hweight Hupper.
have [z [Hz Hopt]] :=
  @tu_bounded_pointed_integral_minimum R embed _ _ C d (-weight)
    HCtu HCpointed HCfeas Hlower.
exists z; split; first by rewrite -HE.
move=> y Hy. have := Hopt y (eq_ind_r is_true Hy (HE y)).
by rewrite !vdotNl lerN2.
Qed.
End IntegralBoundedFlows.

Print Assumptions box_matrix_tu.
Print Assumptions bounded_network_integral_maximum.
