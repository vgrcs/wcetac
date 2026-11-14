(* SPDX-License-Identifier: BSD-3-Clause
   Checked retirement of the three-slot control projection. This bookkeeping
   follows charged execution; it is not an uncharged pipeline transition.
   The supplied published core must come from the operational projection;
   deriving that projection remains a separate machine obligation. *)
From Stdlib Require Import List Bool ZArith QArith Lia.
From WcetProof Require Import PipelineControlTasks ControlRoundCharges LocalRoundTiming
 MachineRoundCore MachineProgram AssemblyOrderSemantics CollectingBranchBoundary.
Import ListNotations.
Set Implicit Arguments.

Section Completion.
Context {Snapshot History : Type}.
Definition control_completed_slots selected (tasks : list (control_task Snapshot History)) :=
 match tasks with
 | [ControlDone owner _ target _; ControlReady _ _; ControlReady _ _] =>
   if Nat.eqb owner selected then Some (target, MachineRoundSlots
     (RoundReusable RoundOldDone) (RoundReusable RoundReady) (RoundReusable RoundReady)) else None
 | [ControlReady _ _; ControlDone owner _ target _; ControlReady _ _] =>
   if Nat.eqb owner selected then Some (target, MachineRoundSlots
     (RoundReusable RoundReady) (RoundReusable RoundOldDone) (RoundReusable RoundReady)) else None
 | [ControlReady _ _; ControlReady _ _; ControlDone owner _ target _] =>
   if Nat.eqb owner selected then Some (target, MachineRoundSlots
     (RoundReusable RoundReady) (RoundReusable RoundReady) (RoundReusable RoundOldDone)) else None
 | _ => None
 end.

Lemma control_completed_slots_spec selected tasks target slots :
 control_completed_slots selected tasks = Some (target,slots) ->
 length tasks = 3%nat /\ control_selected_done selected tasks = true /\
 forallb (fun slot => match slot with RoundReusable _ => true | _ => false end)
   (machine_round_slot_list slots) = true.
Proof.
 unfold control_completed_slots.
 destruct tasks as [|a [|b [|c [|d rest]]]];
 try destruct a; try destruct b; try destruct c; simpl; try discriminate;
 match goal with |- context [Nat.eqb ?owner selected] =>
   destruct (Nat.eqb owner selected) eqn:E end; try discriminate;
 intro H; inversion H; subst; simpl; try rewrite E; auto.
Qed.

Lemma control_completed_target selected tasks target slots previous :
 control_completed_slots selected tasks = Some (target,slots) ->
 control_redirect selected previous tasks = target.
Proof.
 unfold control_completed_slots.
 destruct tasks as [|a [|b [|c [|d rest]]]];
 try destruct a; try destruct b; try destruct c; simpl; try discriminate;
 match goal with |- context [Nat.eqb ?owner selected] =>
   destruct (Nat.eqb owner selected) eqn:E end; try discriminate;
 intro H; inversion H; subst;
 unfold control_redirect; simpl; try rewrite E; reflexivity.
Qed.

Lemma control_completed_layout selected before after snapshot target history :
 Forall control_ready before -> Forall control_ready after ->
 length (before ++ ControlDone selected snapshot target history :: after) = 3%nat ->
 exists slots, control_completed_slots selected
   (before ++ ControlDone selected snapshot target history :: after) = Some (target,slots).
Proof.
 intros Hb Ha Hlen. rewrite length_app in Hlen; simpl in Hlen.
 destruct before as [|a [|b [|c rest]]]; simpl in Hlen;
 destruct after as [|d [|e [|f tail]]]; simpl in Hlen; try lia;
 repeat match goal with H : Forall _ (_ :: _) |- _ => inversion H; clear H; subst end;
 repeat match goal with H : control_ready ?task |- _ =>
   destruct task; simpl in H; try contradiction; clear H end;
 simpl; rewrite Nat.eqb_refl; eexists; reflexivity.
Qed.

Theorem control_driver_completion_decodes advance cache selected before after stage snapshot target history
 rounds final :
 Forall control_ready before -> Forall control_ready after ->
 length (before ++ ControlPending stage selected snapshot target history :: after) = 3%nat ->
 control_driver advance cache selected
   (before ++ ControlPending stage selected snapshot target history :: after) rounds final ->
 exists finalTarget slots, control_completed_slots selected final = Some (finalTarget,slots).
Proof.
 intros Hb Ha Hlen Hrun.
 destruct (control_pending_context_completes advance cache selected before after stage snapshot target history Hb Ha)
   as [finalTarget [finalHistory Hcomplete]].
 destruct (control_driver_deterministic _ _ _ _ _ _ _ _ Hrun Hcomplete) as [_ E]. subst final.
 exists finalTarget. apply control_completed_layout; try apply control_rebase_is_ready.
 unfold control_rebase_ready. rewrite length_app, !length_map. simpl.
 rewrite length_map. rewrite length_app in Hlen; simpl in Hlen. exact Hlen.
Qed.

Definition control_retired_core published slots := MachineRoundCore
 (round_core_registers published) (round_core_fetch_pc published) slots
 (round_core_next_issue published) (round_core_next_request published)
 (round_core_cache published) (round_core_service published).

Definition control_branch_retire program state published selected tasks :=
 match control_completed_slots selected tasks with
 | None => None
 | Some (target,slots) =>
   if branch_supported program (order_pc state) &&
      Z.eqb (round_core_fetch_pc published) (order_pc state) then
     match order_next program state with
     | None => None
     | Some next => if Z.eqb (Z.of_nat target) (order_pc next) then
       Some (next,branch_redirect (order_pc next) (control_retired_core published slots))
       else None
     end
   else None
 end.

Theorem control_branch_retire_boundary program state published selected tasks next after :
 control_branch_retire program state published selected tasks = Some (next,after) ->
 exists target slots,
 control_completed_slots selected tasks = Some (target,slots) /\
 Z.of_nat target = order_pc next /\
 branch_continuation program (state,control_retired_core published slots) (next,after).
Proof.
 unfold control_branch_retire.
 destruct (control_completed_slots selected tasks) as [[target slots]|] eqn:Hslots; try discriminate.
 destruct (branch_supported program (order_pc state) &&
 Z.eqb (round_core_fetch_pc published) (order_pc state)) eqn:Hchecks; try discriminate.
 destruct (order_next program state) as [result|] eqn:Hnext; try discriminate.
 destruct (Z.eqb (Z.of_nat target) (order_pc result)) eqn:Htarget; try discriminate.
 intro H; inversion H; subst. apply andb_true_iff in Hchecks as [Hsupported Hpc].
 apply Z.eqb_eq in Hpc,Htarget. exists target,slots. split; [reflexivity|]. split; [exact Htarget|].
 constructor; simpl; auto.
 - destruct (control_completed_slots_spec selected tasks Hslots) as [_ [_ Hempty]]. exact Hempty.
Qed.

Theorem control_branch_retire_preserves_publication program state published selected tasks next after :
 control_branch_retire program state published selected tasks = Some (next,after) ->
 round_core_registers after = round_core_registers published /\
 round_core_cache after = round_core_cache published /\
 round_core_service after = round_core_service published /\
 round_core_next_issue after = round_core_next_issue published /\
 round_core_next_request after = round_core_next_request published.
Proof.
 intro H. destruct (control_branch_retire_boundary program state published selected tasks H) as [target [slots [_ [_ Hstep]]]].
 inversion Hstep; subst; simpl; auto.
Qed.

(* Coverage is required at the post-execution publication, not at the old
   entry cache. Thus the adapter cannot erase accesses made before flushing. *)
Theorem control_branch_retire_covered program state published selected tasks next after
 target slots abstract outputs :
 control_completed_slots selected tasks = Some (target,slots) ->
 branch_gamma abstract (state,control_retired_core published slots) ->
 branch_continuations program abstract = Some outputs ->
 control_branch_retire program state published selected tasks = Some (next,after) ->
 exists output, In output outputs /\ branch_gamma output (next,after).
Proof.
 intros Hslots Hgamma Houtputs Hretire.
 destruct (control_branch_retire_boundary program state published selected tasks Hretire)
   as [target' [slots' [Hslots' [_ Hstep]]]].
 rewrite Hslots in Hslots'. inversion Hslots'; subst.
 eapply branch_continuations_sound; eauto.
Qed.

Theorem control_branch_retire_charged advance cache delay observes entry selection clock
 initial labels tasks finish program state published selected next after :
 local_round_trace delay entry selection clock ->
 charged_control advance cache selected delay observes initial clock labels tasks finish ->
 control_branch_retire program state published selected tasks = Some (next,after) ->
 (finish - entry <= local_round_charge_sum delay selection + local_round_charge_sum delay labels)%Q /\
 exists target slots,
 control_completed_slots selected tasks = Some (target,slots) /\
 Z.of_nat target = order_pc next /\
 branch_continuation program (state,control_retired_core published slots) (next,after).
Proof.
 intros Hselection Hrun Hretire. split.
 - eapply charged_control_selection_composition; eauto.
 - eapply control_branch_retire_boundary; eauto.
Qed.
End Completion.
