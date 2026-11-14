(* SPDX-License-Identifier: BSD-3-Clause
   Compose independently checked invariant, count/progress, graph, capacity
   and exact LP evidence with maximal-execution progress. Program admission,
   initialized containment and local service remain explicit semantic premises. *)
From Stdlib Require Import List Bool ZArith QArith Relation_Operators.
From WcetProof Require Import RegisterIdentity Flow FlowArray Invariant AssemblyValueSemantics
 AssemblyOrderSemantics AssemblyOrderValues AssemblyOrderInvariant AssemblyOrderPotential
 AssemblyOrderTermination AssemblyOrderProgress MachineRoundCore MachineProgram CfgRound CfgLocalTiming
 CfgLocalClosure CfgCheckedInvariant CfgFlowBinding CfgFlowCapacity CfgMaximalExecution
 CfgEmptyProgress CfgServiceRealization CfgFetchAddresses LocalRoundTiming.
Import ListNotations.
Local Open Scope Q_scope.
Definition cfg_bound_components_check p evidence delay g witness project dimensions_at
 initial rows sites terms offsets upper ranks cap :=
 cfg_local_check p evidence && cfg_flow_binding_ok p evidence delay g project dimensions_at &&
 order_total_check (cfg_local_program p) (cfg_local_exit p) initial rows sites terms offsets upper ranks cap &&
 cfg_flow_capacities_ok g upper cap && check_flow_indexed g witness.
Lemma cfg_bound_components_checked p evidence delay g witness project dimensions_at initial rows sites terms offsets upper ranks cap :
 cfg_bound_components_check p evidence delay g witness project dimensions_at initial rows sites terms offsets upper ranks cap=true ->
 cfg_local_check p evidence=true /\ cfg_flow_binding_ok p evidence delay g project dimensions_at=true /\
 order_total_check (cfg_local_program p) (cfg_local_exit p) initial rows sites terms offsets upper ranks cap=true /\
 cfg_flow_capacities_ok g upper cap=true /\ check_flow_indexed g witness=true.
Proof. unfold cfg_bound_components_check; rewrite !andb_true_iff; tauto. Qed.

Lemma cfg_finished_is_concrete_terminal p state :
 cfg_finished_at (cfg_local_program p) (cfg_local_exit p) state -> cfg_concrete_terminal p state=true.
Proof.
 destruct state as [architecture core]. intros [Hnone [Hexit [Hdrained Hcursor]]].
 unfold cfg_concrete_terminal; simpl in *; rewrite Hexit,Z.eqb_refl.
 assert (Hempty:machine_program_empty core=true).
 { destruct (cfg_drained_slots core Hdrained) as [a [b [c Hslots]]].
   unfold machine_program_empty; rewrite Hslots; reflexivity. }
 rewrite Hempty. unfold cfg_local_exit_missing. rewrite <-Hexit,Hnone; reflexivity.
Qed.

Theorem cfg_checked_finite_maximal_bound p evidence delay g witness project dimensions_at
 file entry zero signed unsigned start departure initial rows sites terms offsets upper ranks cap
 labels events after finish :
 let beginning := (OrderState (LoopState entry file zero) signed unsigned,
 machine_round_initial (cfg_local_model p) file entry) in
 cfg_bound_components_check p evidence delay g witness project dimensions_at initial rows sites terms offsets upper ranks cap=true ->
 cfg_supported_source_image (cfg_local_program p) ->
 local_pending_service (cfg_emitted_pending (cfg_local_program p) (cfg_local_model p) delay beginning start) departure delay ->
 order_gamma initial (fst beginning) -> cfg_normalized_gamma (cfg_local_entry p) beginning ->
 cfg_running_trace (cfg_local_program p) (cfg_local_model p) delay beginning start labels events after finish ->
 cfg_finite_maximal (cfg_local_program p) (cfg_local_model p) delay after finish ->
 cfg_finished_at (cfg_local_program p) (cfg_local_exit p) after /\ finish-start<=flow_claimed witness.
Proof.
 cbn zeta; intros Hcheck Hsupported Hservice Hv Hg Htrace Hmaximal.
 destruct (cfg_bound_components_checked _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ Hcheck)
 as [Hi [Hb [Hcount [Hcaps Hlp]]]].
 assert (Hvalue:order_check (cfg_local_program p) (cfg_local_exit p) initial rows=true).
 { unfold order_total_check in Hcount; apply andb_true_iff in Hcount as [Hpotential _].
   eapply order_checked_values; exact Hpotential. }
 pose proof (cfg_initialized_finite_maximal_is_exit (cfg_local_program p) (cfg_local_model p) (cfg_local_model p)
 file entry zero signed unsigned delay start departure Hsupported Hservice (cfg_local_exit p) initial rows labels events after finish
 Hvalue Hv (cfg_running_trace_completed _ _ _ _ _ _ _ _ _ Htrace) Hmaximal) as Hfinished.
 split; [exact Hfinished|].
 eapply (cfg_checked_terminal_flow_bound_indexed p evidence delay g witness project dimensions_at
 (cfg_local_model p) file entry zero signed unsigned initial rows sites terms offsets upper ranks cap);
 try eassumption; [apply rt_refl|apply cfg_finished_is_concrete_terminal; exact Hfinished].
Qed.

Theorem cfg_checked_no_infinite_execution p evidence delay g witness project dimensions_at
 file entry zero signed unsigned states clocks labels events departure initial rows sites terms offsets upper ranks cap :
 cfg_bound_components_check p evidence delay g witness project dimensions_at initial rows sites terms offsets upper ranks cap=true ->
 states 0%nat=(OrderState (LoopState entry file zero) signed unsigned,machine_round_initial (cfg_local_model p) file entry) ->
 cfg_supported_source_image (cfg_local_program p) ->
 local_pending_service (cfg_emitted_pending (cfg_local_program p) (cfg_local_model p) delay (states 0%nat) (clocks 0%nat)) departure delay ->
 order_gamma initial (fst (states 0%nat)) ->
 ~(forall n,cfg_running_update (cfg_local_program p) (cfg_local_model p) delay
 (states n) (clocks n) (labels n) (events n) (states (S n)) (clocks (S n))).
Proof.
 intros Hcheck Hinitial Hsupported Hservice Hvalue Hrun.
 destruct (cfg_bound_components_checked _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ Hcheck) as [_ [_ [Hcount _]]].
 eapply (cfg_no_infinite_running_execution (cfg_local_program p) (cfg_local_model p) (cfg_local_model p)
 file entry zero signed unsigned delay states clocks labels events departure (cfg_local_exit p) initial rows sites terms offsets upper ranks cap);
 eassumption.
Qed.
