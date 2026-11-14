(* SPDX-License-Identifier: BSD-3-Clause
   Conservative capacities for actual CFG flow traversals, derived from the
   separate source-count/progress checker and round-progress theorem. *)
From Stdlib Require Import List Bool Arith ZArith QArith Lia Lqa Relation_Operators.
From WcetProof Require Import Invariant Flow FlowArray LocalRoundTiming AssemblyValueSemantics
 AssemblyOrderSemantics AssemblyOrderValues AssemblyOrderTermination MachineRoundCore
 CfgRound CfgFreshness CfgLocalTiming CfgLocalClosure CfgCheckedInvariant
 CfgTimingCoverage CfgTimingPaths CfgFlowBinding CfgRoundCapacity.
Import ListNotations.
Local Open Scope Q_scope.
Lemma cfg_flow_delta_at_most_one i j : flow_delta i j<=1.
Proof. unfold flow_delta; destruct (Nat.eqb j i); lra. Qed.
Lemma cfg_inject_length_succ n : inject_Z (Z.of_nat (S n))==1+inject_Z (Z.of_nat n).
Proof. rewrite Nat2Z.inj_succ, <- Z.add_1_r, inject_Z_plus; ring. Qed.

Theorem cfg_bounded_timing_path_flow p evidence delay g project dimensions_at source labels target :
 cfg_flow_binding_ok p evidence delay g project dimensions_at=true ->
 cfg_timing_path p evidence source labels target ->
 forall counts charge,flow_prefix g (project source) counts charge ->
 exists finalCounts finalCharge,flow_prefix g (project target) finalCounts finalCharge /\
 charge+local_round_charge_sum delay labels<=finalCharge /\
 forall i,finalCounts i<=counts i+inject_Z (Z.of_nat (length labels)).
Proof.
 intros Hcheck Hpath; induction Hpath; intros counts charge Hprefix.
 - exists counts,charge; split; [exact Hprefix|]. split; [simpl; lra|intro i; change (counts i<=counts i+0); lra].
 - destruct (cfg_timing_edge_flow p evidence delay g project dimensions_at source middle label Hcheck H)
 as [dimension [Hdim [Hs [Ht Hcost]]]].
 assert (Hnext:flow_prefix g (project middle) (fun j=>counts j+flow_delta dimension j)
 (charge+inject_Z (flow_cost (flow_edge_at g dimension)))).
 { rewrite <-Ht; apply FlowStep; [exact Hdim|rewrite Hs; exact Hprefix]. }
 destruct (IHHpath _ _ Hnext) as [finalCounts [finalCharge [Hfinal [Hcharge Hcounts]]]].
 exists finalCounts,finalCharge; split; [exact Hfinal|]. split; [simpl; lra|].
 intro i; specialize (Hcounts i). pose proof (cfg_flow_delta_at_most_one dimension i).
 simpl length; rewrite cfg_inject_length_succ; lra.
Qed.

Theorem cfg_terminal_execution_bounded_flow p evidence delay g project dimensions_at
 before clock labels events after finish :
 cfg_local_check p evidence=true -> cfg_flow_binding_ok p evidence delay g project dimensions_at=true ->
 cfg_normalized_gamma (cfg_local_entry p) before ->
 cfg_running_trace (cfg_local_program p) (cfg_local_model p) delay before clock labels events after finish ->
 cfg_concrete_terminal p after=true ->
 exists counts charge, flow_prefix g (flow_exit g) counts charge /\ finish-clock<=charge /\
 forall i,counts i<=inject_Z (Z.of_nat (length labels)).
Proof.
 intros Hcheck Hbinding Hgamma Htrace Hterminal.
 assert (Hinitial:=Hcheck); unfold cfg_local_check,check_invariant in Hinitial.
 destruct (bounded_annotation evidence (entry_reference evidence)) as [entry|] eqn:He; [|discriminate].
 apply andb_true_iff in Hinitial as [Hinclude _].
 assert (Hg:cfg_normalized_gamma entry before) by (eapply cfg_normalized_inclusion; [exact Hinclude|exact Hgamma]).
 destruct (cfg_checked_trace_timing_path p evidence (entry_reference evidence) entry delay before clock labels events after finish
 Hcheck He Hg Htrace) as [target [upper [Hpath [Hu Hafter]]]].
 assert (Hentry:project (entry_reference evidence)=flow_entry g).
 { unfold cfg_flow_binding_ok in Hbinding; apply andb_true_iff in Hbinding as [Hentry _]. now apply Nat.eqb_eq in Hentry. }
 assert (Hprefix:flow_prefix g (project (entry_reference evidence)) (fun _=>0) 0) by (rewrite Hentry; constructor).
 destruct (cfg_bounded_timing_path_flow p evidence delay g project dimensions_at _ _ _ Hbinding Hpath _ _ Hprefix)
 as [counts [charge [Hflow [Hcharge Hcounts]]]].
 pose proof (cfg_flow_terminal_binding p evidence delay g project dimensions_at target upper after Hbinding Hu Hafter Hterminal) as Hexit.
 pose proof (@cfg_completed_trace_charge _ _ _ _ _ _ _ _ _ (cfg_running_trace_completed _ _ _ _ _ _ _ _ _ Htrace)) as Helapsed.
 exists counts,charge; split; [now rewrite <-Hexit|]. split; [lra|intro i; specialize (Hcounts i); lra].
Qed.

Fixpoint cfg_capacity_scan (minimum:Z) (edges:list flow_edge) : bool*nat :=
 match edges with
 | []=>(true,0%nat)
 | edge::rest=>let result:=cfg_capacity_scan minimum rest in
 (Z.leb minimum (flow_capacity edge) && fst result,S (snd result)) end.
Lemma cfg_capacity_scan_result minimum edges :
 fst (cfg_capacity_scan minimum edges)=forallb (fun e=>Z.leb minimum (flow_capacity e)) edges /\
 snd (cfg_capacity_scan minimum edges)=length edges.
Proof.
 induction edges as [|e rest [Hok Hvisits]]; simpl; [auto|].
 rewrite Hok,Hvisits; auto.
Qed.
Definition cfg_flow_capacities_work g upper cap :=
 cfg_capacity_scan (Z.of_nat (cfg_total_round_capacity upper cap)) (flow_edges g).
Definition cfg_flow_capacities_ok g upper cap := fst (cfg_flow_capacities_work g upper cap).
Theorem cfg_flow_capacities_visits g upper cap :
 snd (cfg_flow_capacities_work g upper cap)=flow_size g.
Proof. apply cfg_capacity_scan_result. Qed.
Lemma cfg_flow_capacity_checked g upper cap i :
 cfg_flow_capacities_ok g upper cap=true -> (i<flow_size g)%nat ->
 (Z.of_nat (cfg_total_round_capacity upper cap)<=flow_capacity (flow_edge_at g i))%Z.
Proof.
 unfold cfg_flow_capacities_ok,cfg_flow_capacities_work.
 rewrite (proj1 (cfg_capacity_scan_result _ _)); intros Hall Hi.
 apply forallb_forall with (x:=flow_edge_at g i) in Hall; [now apply Z.leb_le in Hall|].
 unfold flow_edge_at; apply nth_In; exact Hi.
Qed.

Theorem cfg_checked_terminal_flow_bound_using
 (lp_check:flow_graph->flow_witness->bool)
 (lp_sound:forall g w counts charge,lp_check g w=true ->
 flow_prefix g (flow_exit g) counts charge ->
 (forall i,(i<flow_size g)%nat -> counts i<=inject_Z (flow_capacity (flow_edge_at g i))) ->
 charge<=flow_claimed w)
 p evidence delay g witness project dimensions_at
 model file entry zero signed unsigned initial rows sites terms offsets upper ranks cap
 before clock labels events after finish :
 cfg_local_check p evidence=true -> cfg_flow_binding_ok p evidence delay g project dimensions_at=true ->
 order_total_check (cfg_local_program p) (cfg_local_exit p) initial rows sites terms offsets upper ranks cap=true ->
 cfg_flow_capacities_ok g upper cap=true -> lp_check g witness=true ->
 order_gamma initial (fst before) -> cfg_normalized_gamma (cfg_local_entry p) before ->
 clos_refl_trans _ (cfg_successful_step (cfg_local_program p) (cfg_local_model p))
 (OrderState (LoopState entry file zero) signed unsigned,machine_round_initial model file entry) before ->
 cfg_running_trace (cfg_local_program p) (cfg_local_model p) delay before clock labels events after finish ->
 cfg_concrete_terminal p after=true -> finish-clock<=flow_claimed witness.
Proof.
 intros Hinv Hbinding Hcount Hcaps Hlp Hv Hg Hrun Htrace Hterminal.
 pose proof (cfg_checked_round_capacity (cfg_local_program p) (cfg_local_model p) model file entry zero signed unsigned delay
 (cfg_local_exit p) initial rows sites terms offsets upper ranks cap before clock labels events after finish
 Hcount Hv Hrun Htrace) as Hrounds.
 destruct (cfg_terminal_execution_bounded_flow p evidence delay g project dimensions_at before clock labels events after finish
 Hinv Hbinding Hg Htrace Hterminal) as [counts [charge [Hflow [Hcharge Hcounts]]]].
 assert (Hcapacity:forall i,(i<flow_size g)%nat -> counts i<=inject_Z (flow_capacity (flow_edge_at g i))).
 { intros i Hi. eapply Qle_trans; [apply Hcounts|]. rewrite <-Zle_Qle.
   pose proof (cfg_flow_capacity_checked g upper cap i Hcaps Hi). lia. }
 pose proof (lp_sound g witness counts charge Hlp Hflow Hcapacity); lra.
Qed.

(* The same execution-to-flow proof serves either exact LP implementation. *)
Definition cfg_checked_terminal_flow_bound :=
 cfg_checked_terminal_flow_bound_using check_flow checked_flow_bounds_completed_path.
Definition cfg_checked_terminal_flow_bound_indexed :=
 cfg_checked_terminal_flow_bound_using check_flow_indexed checked_flow_indexed_bounds_completed_path.
