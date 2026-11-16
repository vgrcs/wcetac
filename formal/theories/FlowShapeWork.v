(* SPDX-License-Identifier: BSD-3-Clause
   Shape validation measures its list traversals, including column checks.
   Scalar comparisons and native-index arithmetic have separate costs. *)
From Stdlib Require Import List Bool Arith Lia.
From WcetProof Require Import Flow CountArray ArrayConstructionWork.
Fixpoint flow_columns_shape_work edge_count columns : bool*nat :=
 match columns with
 |nil=>(true,1)
 |cons column rest=>let '(valid,work):=flow_columns_shape_work edge_count rest in
 (Nat.ltb column edge_count && count_array_dimension_ok column && valid,S work)
 end.
Lemma flow_columns_shape_exact edge_count columns :
 flow_columns_shape_work edge_count columns=
 (forallb(fun column=>Nat.ltb column edge_count && count_array_dimension_ok column)columns,
 S(List.length columns)).
Proof. induction columns;cbn;[reflexivity|now rewrite IHcolumns]. Qed.
Definition flow_input_shape_work (g:flow_graph) (w:flow_witness) : bool*nat :=
 let '(edges,we):=construction_length(flow_edges g) in
 let '(columns,wc):=construction_length(flow_columns w) in
 let '(primal,wx):=construction_length(flow_primal w) in
 let '(potential,wp):=construction_length(flow_potential w) in
 let '(lower,wl):=construction_length(flow_lower w) in
 let '(upper,wu):=construction_length(flow_upper w) in
 let '(valid,wv):=flow_columns_shape_work edges(flow_columns w) in
 (Nat.eqb columns edges && Nat.eqb primal edges && Nat.eqb potential(flow_vertices g) &&
 Nat.eqb lower edges && Nat.eqb upper edges && valid,
 we+wc+wx+wp+wl+wu+wv).
Theorem flow_input_shape_reference g w :
 fst(flow_input_shape_work g w)=
 (let edge_count:=flow_size g in
 Nat.eqb(List.length(flow_columns w))edge_count &&
 Nat.eqb(List.length(flow_primal w))edge_count &&
 Nat.eqb(List.length(flow_potential w))(flow_vertices g) &&
 Nat.eqb(List.length(flow_lower w))edge_count &&
 Nat.eqb(List.length(flow_upper w))edge_count &&
 forallb(fun column=>Nat.ltb column edge_count && count_array_dimension_ok column)(flow_columns w)).
Proof.
 unfold flow_input_shape_work,flow_size; rewrite !construction_length_exact,flow_columns_shape_exact;reflexivity.
Qed.
Theorem flow_input_shape_work_exact g w :
 snd(flow_input_shape_work g w)=
 flow_size g+2*List.length(flow_columns w)+List.length(flow_primal w)+
 List.length(flow_potential w)+List.length(flow_lower w)+List.length(flow_upper w)+7.
Proof.
 unfold flow_input_shape_work,flow_size;rewrite !construction_length_exact,flow_columns_shape_exact;cbn;lia.
Qed.
