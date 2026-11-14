(* SPDX-License-Identifier: BSD-3-Clause
   Reusable binding of labelled local obligations to flow edges.
   This checks endpoints and charges, not traversal capacities. *)
From Stdlib Require Import List Bool Arith QArith Lia.
From WcetProof Require Import Flow.
Import ListNotations.
Local Open Scope Q_scope.
Definition labelled_flow_edge_ok {L} (charge:L->Q) g (project:nat->nat) source target label dimension :=
 Nat.ltb dimension (flow_size g) &&
 Nat.eqb (flow_source (flow_edge_at g dimension)) (project source) &&
 Nat.eqb (flow_target (flow_edge_at g dimension)) (project target) &&
 Qle_bool (charge label) (inject_Z (flow_cost (flow_edge_at g dimension))).
Theorem labelled_flow_edge_checked {L} charge g project source target (label:L) dimension :
 labelled_flow_edge_ok charge g project source target label dimension=true ->
 (dimension<flow_size g)%nat /\
 flow_source (flow_edge_at g dimension)=project source /\
 flow_target (flow_edge_at g dimension)=project target /\
 charge label<=inject_Z (flow_cost (flow_edge_at g dimension)).
Proof.
 unfold labelled_flow_edge_ok; rewrite !andb_true_iff,Nat.ltb_lt,!Nat.eqb_eq,Qle_bool_iff.
 tauto.
Qed.
Fixpoint labelled_flow_outputs_ok {A L} (charge:L->Q) g project source
 (outputs:list (A*L)) (refs:list (option nat)) (dimensions:list nat) :=
 match outputs,refs,dimensions with
 | [],[],[]=>true
 | output::rest,Some target::targets,dimension::dims=>
 labelled_flow_edge_ok charge g project source target (snd output) dimension &&
 labelled_flow_outputs_ok charge g project source rest targets dims
 | _,_,_=>false end.
Theorem labelled_flow_outputs_selected {A L} charge g project source
 (outputs:list (A*L)) refs dimensions output target :
 labelled_flow_outputs_ok charge g project source outputs refs dimensions=true ->
 In (output,Some target) (combine outputs refs) ->
 exists dimension, labelled_flow_edge_ok charge g project source target (snd output) dimension=true.
Proof.
 revert refs dimensions; induction outputs as [|head rest IH]; intros refs dims Hcheck Hin;
 destruct refs as [|[t|] refs],dims as [|d dims]; simpl in *; try discriminate; try contradiction.
 apply andb_true_iff in Hcheck as [Hhead Htail].
 destruct Hin as [Hpair|Hin]; [inversion Hpair; subst; eauto|eapply IH; eauto].
Qed.
