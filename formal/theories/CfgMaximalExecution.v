(* SPDX-License-Identifier: BSD-3-Clause
   Source-execution boundary over unchanged primitive completed rounds.
   Idle primitive updates after source completion are not source execution. *)
From Stdlib Require Import List QArith.
From WcetProof Require Import RegisterIdentity AssemblyValueSemantics AssemblyOrderSemantics
 AssemblyOrderValues AssemblyOrderInvariant AssemblyOrderTermination MachineRoundCore
 CfgRound CfgLocalTiming CfgServiceRealization CfgFetchAddresses CfgTaskAdmission
 CfgSequentialCursor CfgExitCorrespondence CfgInfiniteExecution LocalRoundTiming.
Import ListNotations.

Definition cfg_finite_maximal program parameters delay state clock :=
 ~exists label events after finish,cfg_running_update program parameters delay state clock label events after finish.
Definition cfg_finished_at (program:order_program) exit state :=
 program (order_pc (fst state))=None /\ order_pc (fst state)=exit /\
 cfg_drained (snd state) /\ round_core_fetch_pc (snd state)=exit.

Section Initialized.
Variables (program:order_program) (parameters model:machine_round_model)
 (file:register_file Z) (entry:Z) (zero signed unsigned:bool) (delay start:Q).
Let initial_machine := (OrderState (LoopState entry file zero) signed unsigned,machine_round_initial model file entry).
Variable departure : nat -> Q -> Q -> Prop.
Hypothesis supported : cfg_supported_source_image program.
Hypothesis service : local_pending_service
 (cfg_emitted_pending program parameters delay initial_machine start) departure delay.

Theorem cfg_initialized_nonterminal_successor labels events state clock :
 cfg_completed_trace program parameters delay initial_machine start labels events state clock ->
 program (order_pc (fst state))<>None ->
 exists label more after finish,cfg_running_update program parameters delay state clock label more after finish.
Proof.
 intros Htrace Hsource.
 pose proof (cfg_completed_trace_erases _ _ _ _ _ _ _ _ _ Htrace) as Hrun.
 destruct (cfg_initialized_update_progress _ _ _ _ _ _ _ _ _ supported Hrun) as [next [prepared Hprepare]].
 destruct state as [architecture core]; cbn in Hprepare.
 destruct (cfg_reachable_update_completes _ _ _ _ _ _ _ _ _ _ _ _ _ service Htrace Hprepare) as [finish Hupdate].
 do 4 eexists; split; [exact Hsource|exact Hupdate].
Qed.

Theorem cfg_initialized_finite_maximal_is_exit exit initial rows labels events state clock :
 order_check program exit initial rows=true -> order_gamma initial (fst initial_machine) ->
 cfg_completed_trace program parameters delay initial_machine start labels events state clock ->
 cfg_finite_maximal program parameters delay state clock -> cfg_finished_at program exit state.
Proof.
 intros Hcheck Hvalue Htrace Hmaximal.
 assert (Hnone:program (order_pc (fst state))=None).
 { destruct (program (order_pc (fst state))) eqn:Hsource; [|reflexivity].
   exfalso; apply Hmaximal; eapply cfg_initialized_nonterminal_successor; [exact Htrace|congruence]. }
 pose proof (cfg_completed_trace_erases _ _ _ _ _ _ _ _ _ Htrace) as Hrun.
 pose proof (cfg_cursor_invariant_prefix _ _ _ _ Hrun (cfg_cursor_invariant_initial _ _ _ _ _ eq_refl)) as [_ [_ Hcursor]].
 pose proof (cfg_prefix_sources _ _ _ _ Hrun (cfg_initial_sources _ _ _ _)) as Hsources.
 pose proof (cfg_absent_source_has_no_pending_work _ _ _ Hcursor Hsources Hnone) as Hdrained.
 assert (Hexit:order_pc (fst state)=exit).
 { eapply cfg_completed_trace_no_false_source_exit; [exact Hcheck|exact Hvalue|exact Htrace|exact Hnone]. }
 pose proof (cfg_drained_cursor_agrees _ _ _ Hcursor Hdrained) as Hagree.
 unfold cfg_finished_at; repeat split; auto; congruence.
Qed.
Theorem cfg_initialized_finite_maximal_charge exit initial rows labels events state finish :
 order_check program exit initial rows=true -> order_gamma initial (fst initial_machine) ->
 cfg_completed_trace program parameters delay initial_machine start labels events state finish ->
 cfg_finite_maximal program parameters delay state finish ->
 cfg_finished_at program exit state /\
 Qle (Qminus finish start) (local_round_charge_sum delay labels).
Proof.
 intros Hcheck Hvalue Htrace Hmaximal; split.
 - eapply cfg_initialized_finite_maximal_is_exit; eauto.
 - eapply cfg_completed_trace_charge; exact Htrace.
Qed.
End Initialized.

Theorem cfg_finished_has_no_running_successor program parameters delay exit state clock :
 cfg_finished_at program exit state -> cfg_finite_maximal program parameters delay state clock.
Proof.
 intros [Hnone _] [label [events [after [finish [Hpresent Hupdate]]]]].
 exact (Hpresent Hnone).
Qed.

Theorem cfg_no_infinite_running_execution program parameters model file entry zero signed unsigned delay
 states clocks labels events departure exit initial rows sites terms offsets upper ranks cap :
 (forall n,cfg_running_update program parameters delay (states n) (clocks n)
 (labels n) (events n) (states (S n)) (clocks (S n))) ->
 states 0%nat=(OrderState (LoopState entry file zero) signed unsigned,machine_round_initial model file entry) ->
 cfg_supported_source_image program ->
 local_pending_service (cfg_emitted_pending program parameters delay (states 0%nat) (clocks 0%nat)) departure delay ->
 order_total_check program exit initial rows sites terms offsets upper ranks cap=true ->
 order_gamma initial (fst (states 0%nat)) -> False.
Proof.
 intros Hrun Hinitial Hsupported Hservice Hcheck Hvalue.
 eapply (cfg_no_infinite_nonterminal_run program parameters delay states clocks labels events
 (fun n=>proj2 (Hrun n)) model file entry zero signed unsigned departure exit initial rows sites terms offsets upper ranks cap);
 [exact Hinitial|exact Hsupported|exact Hservice|exact Hcheck|exact Hvalue|intro n; exact (proj1 (Hrun n))].
Qed.
