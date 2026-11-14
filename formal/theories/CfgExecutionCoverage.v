(* SPDX-License-Identifier: BSD-3-Clause
   Existing normalized invariant validation covers actual running executions.
   No count evidence, iteration limit or least-annotation requirement. *)
From Stdlib Require Import List Bool ZArith.
From WcetProof Require Import Invariant AssemblyOrderSemantics MachineRoundCore
 CfgRound CfgLocalTiming CfgLocalClosure CfgCheckedInvariant.
Import ListNotations.

Lemma cfg_present_source_not_terminal p state :
 cfg_local_program p (order_pc (fst state))<>None -> cfg_concrete_terminal p state=false.
Proof.
 intro Hpresent; unfold cfg_concrete_terminal.
 destruct (Z.eqb (order_pc (fst state)) (cfg_local_exit p)) eqn:Hpc; [|reflexivity].
 apply Z.eqb_eq in Hpc.
 unfold cfg_local_exit_missing; rewrite <-Hpc.
 destruct (cfg_local_program p (order_pc (fst state))) eqn:Hsource; [apply andb_false_r|contradiction].
Qed.
Theorem cfg_running_update_checked p delay before clock label events after finish :
 cfg_running_update (cfg_local_program p) (cfg_local_model p) delay before clock label events after finish ->
 cfg_checked_step p tt before after.
Proof.
 intros [Hpresent Hupdate]; split; [apply cfg_present_source_not_terminal; exact Hpresent|].
 inversion Hupdate; subst. eexists; split; [eassumption|reflexivity].
Qed.
Theorem cfg_checked_running_trace_covered p evidence delay before clock labels events after finish :
 cfg_local_check p evidence=true -> cfg_checked_covered evidence before ->
 cfg_running_trace (cfg_local_program p) (cfg_local_model p) delay before clock labels events after finish ->
 cfg_checked_covered evidence after.
Proof.
 intros Hcheck Hcovered Htrace; revert Hcovered; induction Htrace; intro Hcovered; [exact Hcovered|].
 apply IHHtrace. eapply cfg_checked_prefixed; [exact Hcheck|].
 right; exists before; split; [exact Hcovered|eapply cfg_running_update_checked; exact H].
Qed.
Theorem cfg_checked_initial_running_trace_covered p evidence delay before clock labels events after finish :
 cfg_local_check p evidence=true -> cfg_normalized_gamma (cfg_local_entry p) before ->
 cfg_running_trace (cfg_local_program p) (cfg_local_model p) delay before clock labels events after finish ->
 cfg_checked_covered evidence after.
Proof.
 intros Hcheck Hinitial Htrace; eapply cfg_checked_running_trace_covered; [exact Hcheck| |exact Htrace].
 eapply cfg_checked_prefixed; [exact Hcheck|left; exact Hinitial].
Qed.
