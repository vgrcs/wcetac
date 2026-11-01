(* SPDX-License-Identifier: BSD-3-Clause *)
(* Integral solutions of unimodular bases, reusing MathComp's inverse and
   matrix-morphism theorems.  The separate convex-geometric theorem selecting
   a nonsingular active basis at a vertex is not assumed or hidden here. *)
From mathcomp Require Import boot ssralg ssrint matrix.
From WcetProof Require Import NetworkTU.
Set Implicit Arguments.
Unset Strict Implicit.
Unset Printing Implicit Defensive.
Import GRing.Theory.
Local Open Scope ring_scope.

Lemma signed_nonzero_integer_matrix_is_unit n (A : 'M[int]_n) :
  unit_signed (\det A) -> \det A != 0 -> A \in unitmx.
Proof.
rewrite unitmxE. move=> [Hzero|[Hone|Hminus]] Hnonzero.
- by move: Hnonzero; rewrite Hzero eqxx.
- by rewrite Hone unitr1.
- by rewrite Hminus unitrN unitr1.
Qed.

Theorem unimodular_integer_solution n (A : 'M[int]_n) (b : 'cV[int]_n) :
  unit_signed (\det A) -> \det A != 0 ->
  exists z : 'cV[int]_n, A *m z = b.
Proof.
move=> Hsigned Hnonzero.
have Hunit := signed_nonzero_integer_matrix_is_unit Hsigned Hnonzero.
exists (invmx A *m b).
by rewrite mulmxA mulmxV // mul1mx.
Qed.

Section IntegerRepresentation.
Variable R : nzRingType.
Variable embed : {rmorphism int -> R}.

Definition integral_vector n (x : 'cV[R]_n) : Prop :=
  exists z : 'cV[int]_n, x = map_mx embed z.

Theorem unimodular_basis_solution_integral n (A : 'M[int]_n)
    (b : 'cV[int]_n) (x : 'cV[R]_n) :
  unit_signed (\det A) -> \det A != 0 ->
  map_mx embed A *m x = map_mx embed b -> integral_vector x.
Proof.
move=> Hsigned Hnonzero Hsystem.
have Hunit := signed_nonzero_integer_matrix_is_unit Hsigned Hnonzero.
have Hinverse : map_mx embed (invmx A) *m map_mx embed A = 1%:M.
  by rewrite -map_mxM mulVmx // map_mx1.
exists (invmx A *m b).
by rewrite map_mxM -Hsystem mulmxA Hinverse mul1mx.
Qed.

Theorem tu_integer_basis_solution m n (A : 'M[int]_(m,n))
    (b : 'cV[int]_m) (rows : 'I_n -> 'I_m) (x : 'cV[R]_n) :
  totally_unimodular A -> injective rows ->
  \det (mxsub rows id A) != 0 ->
  map_mx embed (mxsub rows id A) *m x = map_mx embed (rowsub rows b) ->
  integral_vector x.
Proof.
move=> Htu Hrows Hnonzero Hsystem.
apply: unimodular_basis_solution_integral Hnonzero Hsystem.
exact: (Htu n rows id Hrows (fun x y H => H)).
Qed.

(* Once a separately proved optimal-basis selection theorem produces [x],
   this transports both feasibility and optimality to an integer vector.
   Neither existence of that basis nor bounded-polyhedron vertex selection
   is asserted by this theorem. *)
Theorem integral_optimum_from_unimodular_basis m n
    (A : 'M[int]_(m,n)) (b : 'cV[int]_m) (rows : 'I_n -> 'I_m)
    (x : 'cV[R]_n) (feasible : 'cV[R]_n -> Prop)
    (no_worse : 'cV[R]_n -> 'cV[R]_n -> Prop) :
  totally_unimodular A -> injective rows ->
  \det (mxsub rows id A) != 0 ->
  map_mx embed (mxsub rows id A) *m x = map_mx embed (rowsub rows b) ->
  feasible x -> (forall y, feasible y -> no_worse y x) ->
  exists z : 'cV[int]_n,
    feasible (map_mx embed z) /\
    forall y, feasible y -> no_worse y (map_mx embed z).
Proof.
move=> Htu Hrows Hnonzero Hsystem Hfeasible Hoptimal.
have [z Hz] := tu_integer_basis_solution Htu Hrows Hnonzero Hsystem.
exists z. by rewrite -Hz.
Qed.
End IntegerRepresentation.

Print Assumptions unimodular_integer_solution.
Print Assumptions tu_integer_basis_solution.
Print Assumptions integral_optimum_from_unimodular_basis.
