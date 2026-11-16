(* SPDX-License-Identifier: BSD-3-Clause
   Reuse immutable indexed value coverage in CFG component composition. *)
From Stdlib Require Import Bool.
From WcetProof Require Import CollectingFinite CfgInputAdmission CfgInputBound
 CfgBoundComposition CfgLocalClosure CfgFlowBinding CfgFlowArrayBinding CfgFlowCapacity Flow FlowArray
 AssemblyOrderIndexedTotal FlowCheckWork.
Definition cfg_input_indexed_bound_check code model exit registers entry zero signed unsigned
 evidence delay g witness project dimensions_at initial rows value_entry value_refs
 sites terms offsets upper ranks cap :=
 let p:=cfg_input_problem code model exit registers entry zero signed unsigned in
 cfg_code_supported code && collecting_finite_registers_admitb registers &&
 cfg_input_count_initial_ok registers entry zero signed unsigned initial &&
 (cfg_local_check p evidence && cfg_flow_binding_indexed_ok p evidence delay g project dimensions_at &&
 order_indexed_total_check (cfg_local_program p) (cfg_local_exit p) initial rows value_entry value_refs
 sites terms offsets upper ranks cap && cfg_flow_capacities_ok g upper cap && flow_complete_check g witness).
Theorem cfg_input_indexed_bound_refines code model exit registers entry zero signed unsigned
 evidence delay g witness project dimensions_at initial rows value_entry value_refs
 sites terms offsets upper ranks cap :
 cfg_input_indexed_bound_check code model exit registers entry zero signed unsigned
 evidence delay g witness project dimensions_at initial rows value_entry value_refs
 sites terms offsets upper ranks cap=true ->
 cfg_input_bound_check code model exit registers entry zero signed unsigned
 evidence delay g witness project dimensions_at initial rows sites terms offsets upper ranks cap=true.
Proof.
 unfold cfg_input_indexed_bound_check,cfg_input_bound_check,cfg_bound_components_check.
 rewrite flow_complete_check_refines.
 rewrite !andb_true_iff. intros [[[Hs Hr] Hi] [[[[Hv Hb] Hc] Hcaps] Hlp]].
 repeat split; try assumption.
 - eapply cfg_flow_binding_indexed_refines; exact Hb.
 - eapply order_indexed_total_refines; exact Hc.
Qed.

From Stdlib Require Import List.
From WcetProof Require Import Invariant InvariantLookup.
Lemma cfg_flow_binding_lookup p left right delay g project dimensions_at :
 invariant_lookup_equiv left right ->
 cfg_flow_binding_ok p left delay g project dimensions_at=
 cfg_flow_binding_ok p right delay g project dimensions_at.
Proof.
 intro H. unfold cfg_flow_binding_ok.
 rewrite (lookup_entry _ _ H),(lookup_count _ _ H). f_equal.
 induction (seq 0 (annotation_count right)) as [|i tail IH]; simpl; [reflexivity|].
 rewrite IH. unfold cfg_flow_row_ok.
 rewrite (lookup_annotation _ _ H i),(lookup_coverage _ _ H i); reflexivity.
Qed.
Lemma cfg_input_indexed_bound_lookup code model exit registers entry zero signed unsigned
 left right delay g witness project dimensions_at initial rows value_entry value_refs
 sites terms offsets upper ranks cap :
 invariant_lookup_equiv left right ->
 cfg_input_indexed_bound_check code model exit registers entry zero signed unsigned
 left delay g witness project dimensions_at initial rows value_entry value_refs sites terms offsets upper ranks cap=
 cfg_input_indexed_bound_check code model exit registers entry zero signed unsigned
 right delay g witness project dimensions_at initial rows value_entry value_refs sites terms offsets upper ranks cap.
Proof.
 intro H. unfold cfg_input_indexed_bound_check,cfg_local_check.
 rewrite (check_invariant_lookup _ _ _ _ H),(cfg_flow_binding_indexed_lookup _ _ _ _ _ _ _ H).
 reflexivity.
Qed.
Lemma cfg_input_indexed_bound_tables code model exit registers entry zero signed unsigned
 evidence delay g witness left right ld rd initial rows value_entry value_refs sites terms offsets upper ranks cap :
 (forall i,left i=right i) -> (forall i,ld i=rd i) ->
 cfg_input_indexed_bound_check code model exit registers entry zero signed unsigned
 evidence delay g witness left ld initial rows value_entry value_refs sites terms offsets upper ranks cap=
 cfg_input_indexed_bound_check code model exit registers entry zero signed unsigned
 evidence delay g witness right rd initial rows value_entry value_refs sites terms offsets upper ranks cap.
Proof.
 intros Hp Hd; unfold cfg_input_indexed_bound_check.
 rewrite (cfg_flow_binding_indexed_tables _ _ _ _ _ _ _ _ Hp Hd); reflexivity.
Qed.
