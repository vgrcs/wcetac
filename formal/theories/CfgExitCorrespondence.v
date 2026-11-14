(* SPDX-License-Identifier: BSD-3-Clause
   Source exits are justified by immutable value invariants, not by a missing
   fetch alone. Draining is a terminal observation, never a transfer premise. *)
From Stdlib Require Import List Bool ZArith Sorting.Permutation.
From WcetProof Require Import AssemblyOrderSemantics AssemblyOrderValues
 AssemblyOrderInvariant MachineRoundCore BranchFlagDependencies CfgCursorPath
 CfgMachineCursor CfgSequentialCursor CfgLocalTiming CfgSourceProjection.
Import ListNotations.

Lemma cfg_source_visits_preserve_values program exit initial rows before visits after :
 order_check program exit initial rows=true ->
 cfg_source_visits program before visits after ->
 orders_gamma rows before -> orders_gamma rows after.
Proof.
 intros Hcheck Hpath; induction Hpath; intro Hinitial; [exact Hinitial|].
 apply IHHpath; eapply order_check_closed; eauto.
Qed.

Theorem cfg_completed_trace_value_coverage program parameters delay exit initial rows before clock labels events after finish :
 order_check program exit initial rows=true -> order_gamma initial (fst before) ->
 cfg_completed_trace program parameters delay before clock labels events after finish ->
 orders_gamma rows (fst after).
Proof.
 intros Hcheck Hinitial Htrace.
 destruct (cfg_completed_trace_has_visits _ _ _ _ _ _ _ _ _ Htrace) as [visits Hvisit].
 eapply cfg_source_visits_preserve_values; [exact Hcheck|eapply cfg_trace_visits_source_sound; exact Hvisit|].
 eapply order_covered_sound; [|exact Hinitial].
 unfold order_check in Hcheck; apply andb_true_iff in Hcheck; exact (proj1 Hcheck).
Qed.

Theorem cfg_completed_trace_no_false_source_exit program parameters delay exit initial rows before clock labels events after finish :
 order_check program exit initial rows=true -> order_gamma initial (fst before) ->
 cfg_completed_trace program parameters delay before clock labels events after finish ->
 program (order_pc (fst after))=None -> order_pc (fst after)=exit.
Proof.
 intros Hcheck Hinitial Htrace Hnone.
 eapply order_check_no_false_exit; [exact Hcheck|eapply cfg_completed_trace_value_coverage; eauto|exact Hnone].
Qed.

Definition cfg_drained core := branch_pending_occurrences (round_core_slots core)=[].
Lemma cfg_drained_cursor_agrees program state core :
 cfg_machine_cursor program state core -> cfg_drained core ->
 order_pc state=round_core_fetch_pc core.
Proof.
 intros [queue [Hperm [_ Hcursor]]] Hempty.
 unfold cfg_drained in Hempty; rewrite Hempty in Hperm.
 apply Permutation_nil in Hperm; subst queue.
 eapply cfg_cursor_empty_agreement; exact Hcursor.
Qed.

(* Absence at the fetch cursor is not itself an exit. All represented live
   work must be absent, the cursor invariant must hold, and source evidence
   must establish that the missing location is the declared exit. *)
Theorem cfg_completed_drained_fetch_is_declared_exit program parameters delay exit initial rows before clock labels events after finish :
 order_check program exit initial rows=true -> order_gamma initial (fst before) ->
 cfg_cursor_invariant program before ->
 cfg_completed_trace program parameters delay before clock labels events after finish ->
 cfg_drained (snd after) -> program (round_core_fetch_pc (snd after))=None ->
 order_pc (fst after)=exit /\ round_core_fetch_pc (snd after)=exit.
Proof.
 intros Hcheck Hinitial Hcursor Htrace Hdrained Hnone.
 pose proof (cfg_cursor_invariant_prefix _ _ _ _ (cfg_completed_trace_erases _ _ _ _ _ _ _ _ _ Htrace) Hcursor)
 as [_ [_ Hafter]].
 pose proof (cfg_drained_cursor_agrees _ _ _ Hafter Hdrained) as Hagree.
 assert (Hexit:order_pc (fst after)=exit).
 { eapply cfg_completed_trace_no_false_source_exit; eauto. rewrite Hagree; exact Hnone. }
 split; [exact Hexit|rewrite <-Hagree; exact Hexit].
Qed.

From WcetProof Require Import CfgTaskAdmission.
Theorem cfg_absent_source_has_no_pending_work program state core :
 cfg_machine_cursor program state core -> cfg_sources_admitted program core ->
 program (order_pc state)=None -> cfg_drained core.
Proof.
 intros [queue [Hperm [_ Hcursor]]] Hadmit Hnone.
 destruct queue as [|first rest].
 - unfold cfg_drained; apply Permutation_nil; apply Permutation_sym; exact Hperm.
 - exfalso.
   assert (Hin:In first (branch_pending_occurrences (round_core_slots core))).
   { eapply Permutation_in; [apply Permutation_sym; exact Hperm|left; reflexivity]. }
   unfold branch_pending_occurrences in Hin; apply in_flat_map in Hin.
   destruct Hin as [[reuse|task] [Hslot Hfirst]]; simpl in Hfirst; [contradiction|].
   destruct Hfirst as [Hfirst|[]].
   unfold cfg_sources_admitted in Hadmit; rewrite Forall_forall in Hadmit.
   specialize (Hadmit _ Hslot); destruct Hadmit as [[instruction [Hsource _]] _].
   pose proof (cfg_cursor_head_address _ _ _ _ _ Hcursor) as Haddress.
   rewrite Hfirst,Haddress,Hnone in Hsource; discriminate.
Qed.
