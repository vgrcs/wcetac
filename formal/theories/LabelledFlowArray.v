(* SPDX-License-Identifier: BSD-3-Clause
   Indexed timing-edge lookup; the graph list remains the semantic specification. *)
From Stdlib Require Import List Bool Arith QArith PArray.
From WcetProof Require Import Flow LabelledFlow CountArray InvariantArray.
Import ListNotations.
Local Open Scope Q_scope.
Definition labelled_flow_edges g := count_array_of_list None (map (@Some flow_edge) (flow_edges g)).
Definition labelled_flow_array_edge_ok {L} (charge:L->Q)
 (edges:PArray.array@{count_array_universe} (option flow_edge)) (project:nat->nat) source target label dimension :=
 match invariant_array_lookup edges dimension with
 | None=>false
 | Some edge=>Nat.eqb (flow_source edge) (project source) &&
 Nat.eqb (flow_target edge) (project target) && Qle_bool (charge label) (inject_Z (flow_cost edge)) end.
Lemma labelled_flow_array_edge_refines {L} charge g edges project source target (label:L) dimension :
 labelled_flow_edges g=Some edges ->
 labelled_flow_array_edge_ok charge edges project source target label dimension=
 labelled_flow_edge_ok charge g project source target label dimension.
Proof.
 intro H. unfold labelled_flow_array_edge_ok.
 rewrite (@invariant_array_of_list_lookup flow_edge (flow_edges g) edges dimension H).
 unfold labelled_flow_edge_ok.
 destruct (Nat.ltb dimension (flow_size g)) eqn:Hi.
 - apply Nat.ltb_lt in Hi. unfold flow_edge_at.
   rewrite (nth_error_nth' (flow_edges g) (FlowEdge 0 0 0 0) Hi). reflexivity.
 - apply Nat.ltb_ge in Hi. assert (Hnone:nth_error (flow_edges g) dimension=None) by (apply nth_error_None; exact Hi).
   rewrite Hnone; reflexivity.
Qed.
Fixpoint labelled_flow_array_outputs_ok {A L} (charge:L->Q) edges project source
 (outputs:list (A*L)) (refs:list (option nat)) (dimensions:list nat) :=
 match outputs,refs,dimensions with
 | [],[],[]=>true
 | output::rest,Some target::targets,dimension::dims=>
 labelled_flow_array_edge_ok charge edges project source target (snd output) dimension &&
 labelled_flow_array_outputs_ok charge edges project source rest targets dims
 | _,_,_=>false end.
Theorem labelled_flow_array_outputs_refines {A L} charge g edges project source
 (outputs:list (A*L)) refs dimensions :
 labelled_flow_edges g=Some edges ->
 labelled_flow_array_outputs_ok charge edges project source outputs refs dimensions=
 labelled_flow_outputs_ok charge g project source outputs refs dimensions.
Proof.
 intro H; revert refs dimensions.
 induction outputs as [|head rest IH]; intros [|[t|] refs] [|d dims]; simpl; try reflexivity.
 rewrite (labelled_flow_array_edge_refines _ _ _ _ _ _ _ _ H),IH; reflexivity.
Qed.
Lemma labelled_flow_array_project {A L} charge edges left right source
 (outputs:list (A*L)) refs dimensions :
 (forall i,left i=right i) ->
 labelled_flow_array_outputs_ok charge edges left source outputs refs dimensions=
 labelled_flow_array_outputs_ok charge edges right source outputs refs dimensions.
Proof.
 intro H; revert refs dimensions.
 induction outputs as [|head rest IH]; intros [|[t|] refs] [|d dims]; simpl; try reflexivity.
 rewrite IH. unfold labelled_flow_array_edge_ok.
 destruct (invariant_array_lookup edges d); [rewrite !H|]; reflexivity.
Qed.
