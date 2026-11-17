(* SPDX-License-Identifier: BSD-3-Clause
   One edge-array conversion for all local timing obligations. *)
From Stdlib Require Import List Bool Arith.
From WcetProof Require Import Invariant Flow LocalRoundTiming MemoryPipelineClosure MemoryPipelineTimingCoverage
 MemoryPipelineFlowBinding LabelledFlowArray.
Definition memory_flow_array_row_ok p evidence delay g edges project dimensions_at source :=
 match bounded_annotation evidence source,coverage_at evidence source,dimensions_at source with
 | Some a,Some refs,Some dims=>
 match memory_local_timing_successors p a with
 | Some outputs=>
 (if memory_local_terminal p a then Nat.eqb (project source) (flow_exit g) else true) &&
 labelled_flow_array_outputs_ok (local_round_charge delay) edges project source outputs refs dims
 | None=>false end
 | _,_,_=>false end.
Definition memory_flow_binding_indexed_ok p evidence delay g project dimensions_at :=
 match labelled_flow_edges g with
 | None=>false
 | Some edges=>Nat.eqb (project (entry_reference evidence)) (flow_entry g) &&
 forallb (memory_flow_array_row_ok p evidence delay g edges project dimensions_at)
 (seq 0 (annotation_count evidence)) end.
Lemma memory_flow_array_row_refines p evidence delay g edges project dimensions_at source :
 labelled_flow_edges g=Some edges ->
 memory_flow_array_row_ok p evidence delay g edges project dimensions_at source=
 memory_flow_row_ok p evidence delay g project dimensions_at source.
Proof.
 intro H. unfold memory_flow_array_row_ok,memory_flow_row_ok.
 destruct (bounded_annotation evidence source) as [a|], (coverage_at evidence source), (dimensions_at source); try reflexivity.
 destruct (memory_local_timing_successors p a); [|reflexivity].
 rewrite (labelled_flow_array_outputs_refines _ _ _ _ _ _ _ _ H); reflexivity.
Qed.
Theorem memory_flow_binding_indexed_refines p evidence delay g project dimensions_at :
 memory_flow_binding_indexed_ok p evidence delay g project dimensions_at=true ->
 memory_flow_binding_ok p evidence delay g project dimensions_at=true.
Proof.
 unfold memory_flow_binding_indexed_ok.
 destruct (labelled_flow_edges g) as [edges|] eqn:He; [|discriminate].
 unfold memory_flow_binding_ok.
 assert (Hrows: forall xs,forallb (memory_flow_array_row_ok p evidence delay g edges project dimensions_at) xs=
 forallb (memory_flow_row_ok p evidence delay g project dimensions_at) xs).
 { intro xs; induction xs as [|i rest IH]; simpl; [reflexivity|].
   rewrite (memory_flow_array_row_refines _ _ _ _ _ _ _ _ He),IH; reflexivity. }
 rewrite Hrows; auto.
Qed.
From WcetProof Require Import InvariantLookup.
Lemma memory_flow_binding_indexed_lookup p left right delay g project dimensions_at :
 invariant_lookup_equiv left right ->
 memory_flow_binding_indexed_ok p left delay g project dimensions_at=
 memory_flow_binding_indexed_ok p right delay g project dimensions_at.
Proof.
 intro H. unfold memory_flow_binding_indexed_ok.
 destruct (labelled_flow_edges g) as [edges|]; [|reflexivity].
 rewrite (lookup_entry _ _ H),(lookup_count _ _ H). f_equal.
 induction (seq 0 (annotation_count right)) as [|i rest IH]; simpl; [reflexivity|].
 rewrite IH. unfold memory_flow_array_row_ok.
 rewrite (lookup_annotation _ _ H i),(lookup_coverage _ _ H i); reflexivity.
Qed.
Lemma memory_flow_binding_indexed_tables p evidence delay g left right ld rd :
 (forall i,left i=right i) -> (forall i,ld i=rd i) ->
 memory_flow_binding_indexed_ok p evidence delay g left ld=
 memory_flow_binding_indexed_ok p evidence delay g right rd.
Proof.
 intros Hp Hd. unfold memory_flow_binding_indexed_ok.
 destruct (labelled_flow_edges g) as [edges|]; [|reflexivity].
 rewrite Hp. f_equal.
 induction (seq 0 (annotation_count evidence)) as [|i rest IH]; simpl; [reflexivity|].
 rewrite IH. unfold memory_flow_array_row_ok; rewrite Hd.
 destruct (bounded_annotation evidence i) as [a|], (coverage_at evidence i), (rd i); try reflexivity.
 destruct (memory_local_timing_successors p a); [|reflexivity].
 rewrite Hp,(labelled_flow_array_project _ _ _ _ _ _ _ _ Hp); reflexivity.
Qed.
