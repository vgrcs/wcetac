(* SPDX-License-Identifier: BSD-3-Clause *)
From mathcomp Require Import boot ssralg ssrint matrix rat.
From WcetProof Require Import NetworkTU NetworkIntegral.
Set Implicit Arguments.
Unset Strict Implicit.
Unset Printing Implicit Defensive.
Import GRing.Theory.
Local Open Scope ring_scope.

(* Two parallel edges 0->1 and one self-loop 0->0. *)
Definition example_source (_ : 'I_3) : 'I_2 := 0.
Definition example_target (e : 'I_3) : 'I_2 :=
  if e == ord_max then 0 else ord_max.
Definition example_incidence : 'M[int]_(2,3) :=
  incidence (int : idomainType) example_source example_target.

Example multigraph_incidence_is_tu : totally_unimodular example_incidence.
Proof. exact: incidence_tu. Qed.

Example self_loop_is_zero_column (i : 'I_2) :
  example_incidence i ord_max = 0.
Proof.
by rewrite /example_incidence /incidence mxE /example_source /example_target eqxx subrr.
Qed.

Example no_nonzero_assumption_for_a_minor :
  unit_signed (\det (0 : 'M[int]_2)).
Proof. left. exact: det0. Qed.

Example signed_incidence_row_copies_are_tu
    l (rows : 'I_l -> 'I_2) (signs : 'I_l -> int) :
  (forall i, unit_signed (signs i)) ->
  totally_unimodular
    (\matrix_(i,j) (signs i * example_incidence (rows i) j)).
Proof.
move=> Hsign. apply: signed_row_copies_preserve_tu Hsign.
exact: multigraph_incidence_is_tu.
Qed.

Example identity_basis_has_integer_solution n (b : 'cV[int]_n) :
  exists z : 'cV[int]_n, (1%:M : 'M[int]_n) *m z = b.
Proof.
apply: unimodular_integer_solution; rewrite det1.
- by right; left.
- exact: oner_neq0.
Qed.

Print Assumptions incidence_tu.
Print Assumptions unit_row_extension_preserves_tu.
Print Assumptions tu_integer_basis_solution.
