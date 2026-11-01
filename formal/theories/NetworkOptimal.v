(* SPDX-License-Identifier: BSD-3-Clause *)
(* Adapter from the separately licensed Coq-Polyhedra optimal-basis theorem
   to project-specific totally unimodular integer bases. *)
From mathcomp Require Import boot ssralg ssrnum ssrint matrix mxalgebra.
From WcetProof Require Import NetworkTU NetworkIntegral.
From WcetPolyhedra Require Import extra_matrix inner_product row_submx simplex.
Set Implicit Arguments.
Unset Strict Implicit.
Unset Printing Implicit Defensive.
Import GRing.Theory Num.Theory.
Local Open Scope ring_scope.

Section OptimalIntegralPoint.
Variable R : realFieldType.
Variable embed : {rmorphism int -> R}.
Variables m n : nat.
Variable A : 'M[int]_(m,n).
Variable b : 'cV[int]_m.
Let AR := map_mx embed A.
Let bR := map_mx embed b.

Theorem tu_basis_point_integral (bas : Simplex.basis AR) :
  totally_unimodular A ->
  integral_vector embed (Simplex.point_of_basis bR bas).
Proof.
move=> Htu.
pose rows (i : 'I_n) : 'I_m :=
  enum_val (cast_ord (esym (Simplex.prebasis_card bas)) i).
have Hrows : injective rows.
  move=> i j /enum_val_inj /cast_ord_inj. by [].
have HE : map_mx embed (mxsub rows id A) =
    castmx (Simplex.prebasis_card bas, erefl n) (row_submx AR bas).
  by apply/matrixP=> i j; rewrite !mxE castmxE /= cast_ord_id !mxE.
have HbE : map_mx embed (rowsub rows b) =
    castmx (Simplex.prebasis_card bas, erefl 1%N) (row_submx bR bas).
  by apply/matrixP=> i j; rewrite !mxE castmxE /= cast_ord_id !mxE.
have Hunit : map_mx embed (mxsub rows id A) \in unitmx.
  rewrite HE -row_free_unit extra_matrix.row_free_castmx.
  exact: Simplex.basis_is_basis.
have Hdet : \det (mxsub rows id A) != 0.
  apply/negP=> /eqP Hzero.
  move: Hunit; rewrite unitmxE det_map_mx Hzero rmorph0 unitr0.
  by [].
have Hsystem : map_mx embed (mxsub rows id A) *m
    Simplex.point_of_basis bR bas = map_mx embed (rowsub rows b).
  by rewrite HE HbE cast_mulmx Simplex.row_submx_point_of_basis.
exact: tu_integer_basis_solution Htu Hrows Hdet Hsystem.
Qed.

Theorem tu_bounded_pointed_integral_minimum (c : 'cV[R]_n) :
  totally_unimodular A -> Simplex.pointed AR -> Simplex.feasible AR bR ->
  (exists K, forall x, x \in Simplex.polyhedron AR bR -> K <= '[c,x]) ->
  exists z : 'cV[int]_n,
    map_mx embed z \in Simplex.polyhedron AR bR /\
    forall y, y \in Simplex.polyhedron AR bR ->
      '[c,map_mx embed z] <= '[c,y].
Proof.
move=> Htu Hpointed Hfeas Hlower.
have Hbounded : Simplex.bounded AR bR c.
  exact/(Simplex.boundedP_lower_bound c Hfeas).
move/(Simplex.bounded_pointedP bR c Hpointed): Hbounded => [[bas Hval] Hopt].
have [z Hz] := tu_basis_point_integral bas Htu.
exists z; rewrite -Hz; split.
- rewrite Simplex.polyhedron_equiv_lex_polyhedron.
  exact: Simplex.feasible_basis_is_feasible.
- by rewrite Hval.
Qed.
End OptimalIntegralPoint.

Print Assumptions tu_basis_point_integral.
Print Assumptions tu_bounded_pointed_integral_minimum.
