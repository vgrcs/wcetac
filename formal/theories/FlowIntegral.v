(* SPDX-License-Identifier: BSD-3-Clause *)
(* Actual checked-flow integrality, including the finite-index and exact-number
   adapters.  This is a theorem about the bounded network polyhedron: an integer
   maximizing flow exists even when the accepted certificate supplies fractional
   coordinates.  Its interpretation as a machine execution bound remains the
   separate execution-to-flow and timing-containment argument. *)
From Stdlib Require Import Lists.List ZArith QArith Lia Lra.
From mathcomp Require Import boot order ssralg ssrnum ssrint matrix rat.
From WcetProof Require Import Flow MathCompBridge NetworkTU NetworkFlowIntegral.
From WcetPolyhedra Require Import inner_product vector_order.
Set Implicit Arguments.
Unset Strict Implicit.
Unset Printing Implicit Defensive.
Import GRing.Theory Num.Theory.
Local Close Scope Q_scope.
Local Open Scope ring_scope.

Definition integer_to_rat : {rmorphism int -> rat} :=
  [the {rmorphism int -> rat} of (intmul (1 : rat))].

Lemma nat_eqb_mathcomp n m : Nat.eqb n m = (n == m).
Proof.
case: (Nat.eqb_spec n m)=> [->|Hneq]; first by rewrite eqxx.
symmetry; apply/negP=> /eqP. exact: Hneq.
Qed.

Lemma mc_flow_sum n f : mc_rat_of_Q (flow_sum n f) =
    \sum_(i < n) mc_rat_of_Q (f i).
Proof.
elim: n=> [|n IH]; first by rewrite /= big_ord0 mc_rat_zero.
by rewrite /= mc_rat_add IH big_ord_recr.
Qed.

Section GraphBridge.
Variable g : flow_graph.
Hypothesis Hg : flow_graph_ok g = true.
Let nv := flow_vertices g.
Let ne := flow_size g.

Definition graph_source (i : 'I_ne) : 'I_nv.
Proof.
refine (@Ordinal nv (flow_source (flow_edge_at g i)) _).
apply/ltP. exact: (proj1 (flow_graph_endpoints g i Hg (elimT ltP (ltn_ord i)))).
Defined.
Definition graph_target (i : 'I_ne) : 'I_nv.
Proof.
refine (@Ordinal nv (flow_target (flow_edge_at g i)) _).
apply/ltP. exact: (proj2 (flow_graph_endpoints g i Hg (elimT ltP (ltn_ord i)))).
Defined.
Definition graph_balance : 'cV[int]_nv := \col_i
  (((i : nat) == flow_entry g)%:R - ((i : nat) == flow_exit g)%:R).
Definition graph_capacity : 'cV[int]_ne := \col_i
  mc_int_of_Z (flow_capacity (flow_edge_at g i)).
Definition graph_weight : 'cV[rat]_ne := \col_i
  mc_rat_of_Q (inject_Z (flow_cost (flow_edge_at g i))).
Definition graph_vector (x : nat -> Q) : 'cV[rat]_ne := \col_i mc_rat_of_Q (x i).
Definition graph_incidence : 'M[int]_(nv,ne) :=
  incidence (int : idomainType) graph_source graph_target.

Lemma graph_incidenceE (i : 'I_nv) (j : 'I_ne) :
  (map_mx integer_to_rat graph_incidence) i j =
  mc_rat_of_Q (flow_incidence (flow_edge_at g j) i).
Proof.
rewrite /graph_incidence /incidence !mxE rmorphB !rmorph_nat /flow_incidence
  mc_rat_sub !nat_eqb_mathcomp -!val_eqE /graph_source /graph_target /=.
by case: (_ == _); case: (_ == _); rewrite ?mc_rat_zero ?mc_rat_one.
Qed.

Lemma graph_balanceE (i : 'I_nv) :
  (map_mx integer_to_rat graph_balance) i 0 = mc_rat_of_Q (flow_supply g i).
Proof.
rewrite /graph_balance !mxE rmorphB !rmorph_nat /flow_supply
  mc_rat_sub !nat_eqb_mathcomp.
by case: (_ == _); case: (_ == _); rewrite ?mc_rat_zero ?mc_rat_one.
Qed.

Lemma graph_capacityE (i : 'I_ne) :
  (map_mx integer_to_rat graph_capacity) i 0 =
  mc_rat_of_Q (inject_Z (flow_capacity (flow_edge_at g i))).
Proof. by rewrite /graph_capacity !mxE /integer_to_rat /= -mc_rat_inject_Z. Qed.

Lemma graph_balance_product x (i : 'I_nv) :
  (map_mx integer_to_rat graph_incidence *m graph_vector x) i 0 =
  mc_rat_of_Q (flow_balance g x i).
Proof.
rewrite mxE /flow_balance mc_flow_sum. apply: eq_bigr=> j _.
by rewrite graph_incidenceE /graph_vector mxE mc_rat_mul.
Qed.

Lemma graph_objective x :
  '[graph_weight, graph_vector x] = mc_rat_of_Q (flow_objective g x).
Proof.
rewrite /vdot /flow_objective mc_flow_sum. apply: eq_bigr=> i _.
by rewrite /graph_weight /graph_vector !mxE mc_rat_mul.
Qed.

Lemma graph_feasible x : flow_feasible g x <->
  bounded_network_feasible integer_to_rat graph_source graph_target
    graph_balance graph_capacity (graph_vector x).
Proof.
split.
- move=> [Hb Hbalance]. apply/andP; split; last first.
  + apply/forallP=> i. rewrite graph_capacityE /graph_vector mxE.
    apply/(proj1 (mc_rat_le _ _)). exact: (proj2 (Hb i (elimT ltP (ltn_ord i)))).
  + apply/andP; split.
    * apply/eqP/matrixP=> i j; rewrite (ord1 j) graph_balance_product graph_balanceE.
      apply/(proj1 (mc_rat_eq _ _)). exact: Hbalance (elimT ltP (ltn_ord i)).
    * apply/forallP=> i. rewrite /graph_vector !mxE -mc_rat_zero.
      apply/(proj1 (mc_rat_le _ _)). exact: (proj1 (Hb i (elimT ltP (ltn_ord i)))).
- move/andP=> [/andP [/eqP Hbalance /forallP Hlo] /forallP Hhi]. split.
  + move=> i Hi. have Hi' : (i < ne)%N by apply/ltP.
    pose j := Ordinal Hi'. have := Hlo j; have := Hhi j.
    rewrite graph_capacityE /graph_vector !mxE -mc_rat_zero.
    move/(proj2 (mc_rat_le _ _))=> Hupper.
    move/(proj2 (mc_rat_le _ _))=> Hlower. by split.
  + move=> i Hi. have Hi' : (i < nv)%N by apply/ltP.
    have := congr1 (fun M : 'cV[rat]_nv => M (Ordinal Hi') 0) Hbalance.
    rewrite graph_balance_product graph_balanceE.
    exact: (proj2 (mc_rat_eq _ _)).
Qed.

Lemma graph_weight_nonnegative : graph_weight >=m 0.
Proof.
apply/forallP=> i. rewrite /graph_weight !mxE mc_rat_inject_Z ler0z -mc_int_zero.
apply/(proj1 (mc_int_le _ _)).
have Hedges : forallb (fun edge =>
    Nat.ltb (flow_source edge) (flow_vertices g) &&
    Nat.ltb (flow_target edge) (flow_vertices g) &&
    Z.leb 0 (flow_capacity edge) && Z.leb 0 (flow_cost edge)) (flow_edges g).
  by move: Hg; rewrite /flow_graph_ok => /andP [].
have Hin : List.In (flow_edge_at g i) (flow_edges g).
  apply: nth_In. exact: (elimT ltP (ltn_ord i)).
move: ((proj1 (forallb_forall _ _)) Hedges _ Hin) => /andP [_ Hcost].
exact: (proj1 (Z.leb_le _ _) Hcost).
Qed.

Definition graph_integer_function (z : 'cV[int]_ne) (i : nat) : Z :=
  match (insub i : option 'I_ne) with
  | Some j => mc_Z_of_int (z j 0)
  | None => Z0
  end.

Lemma graph_integer_vector z :
  graph_vector (fun i => inject_Z (graph_integer_function z i)) =
  map_mx integer_to_rat z.
Proof.
apply/matrixP=> i j; rewrite (ord1 j) /graph_vector /graph_integer_function !mxE valK.
by rewrite mc_rat_inject_Z mc_int_Z_roundtrip.
Qed.

Theorem graph_integral_maximum : (exists x, flow_feasible g x) ->
  exists z : nat -> Z,
    flow_feasible g (fun i => inject_Z (z i)) /\
    forall y, flow_feasible g y ->
      Qle (flow_objective g y) (flow_objective g (fun i => inject_Z (z i))).
Proof.
move=> [x Hx].
have Hnonempty : exists y, bounded_network_feasible integer_to_rat graph_source
    graph_target graph_balance graph_capacity y.
  exists (graph_vector x). exact: (proj1 (graph_feasible x) Hx).
have [z [Hz Hopt]] := @bounded_network_integral_maximum rat integer_to_rat nv ne
  graph_source graph_target graph_balance graph_capacity graph_weight
  graph_weight_nonnegative Hnonempty.
exists (graph_integer_function z); split.
- apply/(proj2 (graph_feasible _)). by rewrite graph_integer_vector.
- move=> y Hy. apply/(proj2 (mc_rat_le _ _)).
  rewrite -!graph_objective graph_integer_vector.
  exact: Hopt (proj1 (graph_feasible _) Hy).
Qed.
End GraphBridge.

Theorem checked_flow_has_integral_optimum g w : check_flow g w = true ->
  exists z : nat -> Z,
    flow_feasible g (fun i => inject_Z (z i)) /\
    Qeq (flow_objective g (fun i => inject_Z (z i))) (flow_claimed w).
Proof.
move=> Hcheck.
have [Hg _] := flow_checked_components g w Hcheck.
have [Hp [Hclaim Hbound]] := checked_flow_sound g w Hcheck.
have [z [Hz Hmax]] := graph_integral_maximum Hg (ex_intro _ (flow_x w) Hp).
exists z; split; first exact: Hz.
have Hlo := Hmax (flow_x w) Hp.
have Hhi := Hbound (fun i => inject_Z (z i)) Hz.
apply Qle_antisym; first exact: Hhi.
setoid_rewrite Hclaim. exact: Hlo.
Qed.

Print Assumptions graph_integral_maximum.
Print Assumptions checked_flow_has_integral_optimum.

