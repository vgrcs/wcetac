(* SPDX-License-Identifier: BSD-3-Clause
   Map normalized CFG timing paths into the existing flow semantics.
   Costs are validated bounds on operational round labels. Capacities remain
   an independent obligation; this component alone cannot certify WCET. *)
From Stdlib Require Import List Bool Arith QArith Lia Lqa.
From WcetProof Require Import Invariant Flow LabelledFlow LocalRoundTiming
 CfgLocalClosure CfgCheckedInvariant CfgTimingCoverage CfgTimingPaths.
Import ListNotations.
Local Open Scope Q_scope.
Definition cfg_flow_row_ok p evidence delay g project
 (dimensions_at:nat->option (list nat)) source :=
 match bounded_annotation evidence source,coverage_at evidence source,dimensions_at source with
 | Some a,Some refs,Some dims=>
 match cfg_local_timing_successors p a with
 | Some outputs=>
 (if cfg_local_terminal p a then Nat.eqb (project source) (flow_exit g) else true) &&
 labelled_flow_outputs_ok (local_round_charge delay) g project source outputs refs dims
 | None=>false end
 | _,_,_=>false end.
Definition cfg_flow_binding_ok p evidence delay g project dimensions_at :=
 Nat.eqb (project (entry_reference evidence)) (flow_entry g) &&
 forallb (cfg_flow_row_ok p evidence delay g project dimensions_at) (seq 0 (annotation_count evidence)).
Lemma cfg_flow_binding_row p evidence delay g project dimensions_at source :
 cfg_flow_binding_ok p evidence delay g project dimensions_at=true ->
 (source<annotation_count evidence)%nat ->
 cfg_flow_row_ok p evidence delay g project dimensions_at source=true.
Proof.
 unfold cfg_flow_binding_ok; rewrite andb_true_iff; intros [_ Hrows] Hbound.
 apply forallb_forall with (x:=source) in Hrows; [exact Hrows|apply in_seq; lia].
Qed.
Theorem cfg_timing_edge_flow p evidence delay g project dimensions_at source target label :
 cfg_flow_binding_ok p evidence delay g project dimensions_at=true ->
 cfg_timing_edge p evidence source target label ->
 exists dimension, (dimension<flow_size g)%nat /\
 flow_source (flow_edge_at g dimension)=project source /\
 flow_target (flow_edge_at g dimension)=project target /\
 local_round_charge delay label<=inject_Z (flow_cost (flow_edge_at g dimension)).
Proof.
 intros Hcheck [a [outputs [refs [output [upper [Ha [Ho [Hr [Hp [Hl Hrest]]]]]]]]]].
 pose proof (cfg_flow_binding_row p evidence delay g project dimensions_at source Hcheck
 (@bounded_annotation_some _ evidence source a Ha)) as Hrow.
 unfold cfg_flow_row_ok in Hrow; rewrite Ha,Hr in Hrow.
 destruct (dimensions_at source) as [dims|] eqn:Hd; [|discriminate].
 rewrite Ho in Hrow; apply andb_true_iff in Hrow as [_ Hcosts].
 destruct (labelled_flow_outputs_selected _ _ _ _ _ _ _ _ _ Hcosts Hp) as [dimension Hdim].
 exists dimension. rewrite <-Hl. now apply labelled_flow_edge_checked.
Qed.
Theorem cfg_timing_path_flow p evidence delay g project dimensions_at source labels target :
 cfg_flow_binding_ok p evidence delay g project dimensions_at=true ->
 cfg_timing_path p evidence source labels target ->
 forall counts charge, flow_prefix g (project source) counts charge ->
 exists finalCounts finalCharge, flow_prefix g (project target) finalCounts finalCharge /\
 charge+local_round_charge_sum delay labels<=finalCharge.
Proof.
 intros Hcheck Hpath; induction Hpath; intros counts charge Hprefix.
 - exists counts,charge; split; [exact Hprefix|simpl; lra].
 - destruct (cfg_timing_edge_flow p evidence delay g project dimensions_at source middle label Hcheck H)
 as [dimension [Hdim [Hs [Ht Hcost]]]].
 assert (Hnext:flow_prefix g (project middle)
 (fun j=>counts j+flow_delta dimension j)
 (charge+inject_Z (flow_cost (flow_edge_at g dimension)))).
 { rewrite <-Ht. apply FlowStep; [exact Hdim|rewrite Hs; exact Hprefix]. }
 destruct (IHHpath _ _ Hnext) as [finalCounts [finalCharge [Hfinal Hbound]]].
 exists finalCounts,finalCharge; split; [exact Hfinal|simpl; lra].
Qed.
Theorem cfg_initial_timing_path_flow p evidence delay g project dimensions_at labels target :
 cfg_flow_binding_ok p evidence delay g project dimensions_at=true ->
 cfg_timing_path p evidence (entry_reference evidence) labels target ->
 exists counts charge,flow_prefix g (project target) counts charge /\
 local_round_charge_sum delay labels<=charge.
Proof.
 intros Hcheck Hpath.
 assert (Hentry:project (entry_reference evidence)=flow_entry g).
 { unfold cfg_flow_binding_ok in Hcheck; apply andb_true_iff in Hcheck as [He _]. now apply Nat.eqb_eq in He. }
 assert (Hprefix:flow_prefix g (project (entry_reference evidence)) (fun _=>0) 0).
 { rewrite Hentry; constructor. }
 destruct (cfg_timing_path_flow p evidence delay g project dimensions_at _ _ _ Hcheck Hpath _ _ Hprefix)
 as [counts [charge [Hp Hbound]]]. exists counts,charge; split; [exact Hp|lra].
Qed.
Theorem cfg_flow_terminal_binding p evidence delay g project dimensions_at target a state :
 cfg_flow_binding_ok p evidence delay g project dimensions_at=true ->
 bounded_annotation evidence target=Some a -> cfg_normalized_gamma a state ->
 cfg_concrete_terminal p state=true -> project target=flow_exit g.
Proof.
 intros Hcheck Ha Hg Hterminal.
 pose proof (cfg_flow_binding_row p evidence delay g project dimensions_at target Hcheck
 (@bounded_annotation_some _ evidence target a Ha)) as Hrow.
 unfold cfg_flow_row_ok in Hrow; rewrite Ha in Hrow.
 destruct (coverage_at evidence target), (dimensions_at target); try discriminate.
 destruct (cfg_local_timing_successors p a); try discriminate.
 apply andb_true_iff in Hrow as [He _].
 rewrite (@cfg_terminal_same p a state Hg),Hterminal in He. now apply Nat.eqb_eq in He.
Qed.
From WcetProof Require Import CfgLocalTiming.
Theorem cfg_terminal_execution_flow p evidence delay g project dimensions_at
 before clock labels events after finish :
 cfg_local_check p evidence=true ->
 cfg_flow_binding_ok p evidence delay g project dimensions_at=true ->
 cfg_normalized_gamma (cfg_local_entry p) before ->
 cfg_running_trace (cfg_local_program p) (cfg_local_model p) delay before clock labels events after finish ->
 cfg_concrete_terminal p after=true ->
 exists counts charge, flow_prefix g (flow_exit g) counts charge /\ finish-clock<=charge.
Proof.
 intros Hcheck Hbinding Hgamma Htrace Hterminal.
 assert (Hinitial:=Hcheck); unfold cfg_local_check,check_invariant in Hinitial.
 destruct (bounded_annotation evidence (entry_reference evidence)) as [entry|] eqn:He; [|discriminate].
 apply andb_true_iff in Hinitial as [Hinclude _].
 assert (Hg:cfg_normalized_gamma entry before).
 { eapply cfg_normalized_inclusion; [exact Hinclude|exact Hgamma]. }
 destruct (cfg_checked_trace_timing_path p evidence (entry_reference evidence) entry delay before clock labels events after finish
 Hcheck He Hg Htrace) as [target [upper [Hpath [Hu Hafter]]]].
 destruct (cfg_initial_timing_path_flow p evidence delay g project dimensions_at labels target Hbinding Hpath)
 as [counts [charge [Hflow Hcharge]]].
 pose proof (cfg_flow_terminal_binding p evidence delay g project dimensions_at target upper after Hbinding Hu Hafter Hterminal) as Hexit.
 pose proof (@cfg_completed_trace_charge _ _ _ _ _ _ _ _ _ (cfg_running_trace_completed _ _ _ _ _ _ _ _ _ Htrace)) as Helapsed.
 exists counts,charge; split; [now rewrite <-Hexit|lra].
Qed.
