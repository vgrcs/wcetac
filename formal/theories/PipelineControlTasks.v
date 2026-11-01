(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   A metadata projection of the control-selection gate and flush helpers.
   Ready and Done slots cannot fetch while the selected occurrence is pending.
   Flush preserves cache snapshots and finish/history metadata, but only the
   selected occurrence keeps ownership of its snapshot. A completed selected
   task supplies the redirect; there is no externally supplied CFG target.

   The driver below explicitly stops at selected completion. Its isolated
   stage progression is a small declared operational projection, not a proof
   of the Haskell implementation, resource masks, ISA effects or LR service
   termination. Physical/service time does not equal its logical-round rank. *)
From Stdlib Require Import List Bool Arith Lia.
Import ListNotations.
Open Scope nat_scope.

Inductive control_stage := ControlFI | ControlDI | ControlEX | ControlMEM.
Inductive control_task (Snapshot History : Type) :=
| ControlReady (snapshot : Snapshot) (history : History)
| ControlPending (stage : control_stage) (occurrence : nat)
    (snapshot : Snapshot) (target : nat) (history : History)
| ControlDone (occurrence : nat) (snapshot : Snapshot) (target : nat) (history : History).
Arguments ControlReady {Snapshot History}.
Arguments ControlPending {Snapshot History}.
Arguments ControlDone {Snapshot History}.

Inductive control_action := ControlIssue | ControlIdle | ControlAdvance.

Section ControlTasks.
Context {Snapshot History : Type}.
(* History is the preserved request-finish/service projection of task cost,
   not the whole mutable WCET record. Scalar draining starts after the first
   selection-stage update, cache/time synchronization and flush. *)
Definition control_task_snapshot (task : control_task Snapshot History) :=
  match task with ControlReady snapshot _ | ControlPending _ _ snapshot _ _
  | ControlDone _ snapshot _ _ => snapshot end.
Definition control_task_history (task : control_task Snapshot History) :=
  match task with ControlReady _ history | ControlPending _ _ _ _ history
  | ControlDone _ _ _ history => history end.
Definition control_task_occurrence (task : control_task Snapshot History) :=
  match task with ControlReady _ _ => None
  | ControlPending _ occurrence _ _ _ | ControlDone occurrence _ _ _ => Some occurrence end.
Definition control_ready (task : control_task Snapshot History) : Prop :=
  match task with ControlReady _ _ => True | _ => False end.
Definition control_reusable (task : control_task Snapshot History) :=
  match task with ControlReady _ _ | ControlDone _ _ _ _ => true | _ => false end.
Definition control_task_pending selected (task : control_task Snapshot History) :=
  match task with ControlPending _ occurrence _ _ _ => occurrence =? selected | _ => false end.
Definition control_task_done selected (task : control_task Snapshot History) :=
  match task with ControlDone occurrence _ _ _ => occurrence =? selected | _ => false end.
Definition control_selected_pending selected slots := existsb (control_task_pending selected) slots.
Definition control_selected_done selected slots := existsb (control_task_done selected) slots.

Definition control_gate_action selected slots task :=
  if control_reusable task then
    if control_selected_pending selected slots then ControlIdle else ControlIssue
  else ControlAdvance.

Definition control_gate_when currentCache active (task : control_task Snapshot History) :=
  if active && control_reusable task
  then ControlReady currentCache (control_task_history task) else task.
Definition control_gate_task currentCache selected slots task :=
  control_gate_when currentCache (control_selected_pending selected slots) task.
Definition control_gate_slots currentCache selected slots :=
  map (control_gate_task currentCache selected slots) slots.
Definition control_rebase_ready (currentCache : Snapshot) (slots : list (control_task Snapshot History)) :=
  map (fun task => ControlReady currentCache (control_task_history task)) slots.

Definition control_flush_task selected (task : control_task Snapshot History) :=
  match task with
  | ControlReady _ _ => task
  | ControlPending _ occurrence snapshot _ history
  | ControlDone occurrence snapshot _ history =>
      if occurrence =? selected then task else ControlReady snapshot history
  end.
Definition control_flush selected slots := map (control_flush_task selected) slots.

Fixpoint control_snapshot_lookup occurrence (slots : list (control_task Snapshot History)) :=
  match slots with
  | [] => None
  | task :: rest =>
      match control_task_occurrence task with
      | Some owner => if owner =? occurrence then Some (control_task_snapshot task)
                     else control_snapshot_lookup occurrence rest
      | None => control_snapshot_lookup occurrence rest
      end
  end.

(* A retained WB from a previous retirement no longer owns a live snapshot.
   The selected Done occurrence still owns its snapshot until this driver's
   completion is synchronized. Pending occurrences always own theirs. *)
Fixpoint control_owned_lookup selected occurrence (slots : list (control_task Snapshot History)) :=
  match slots with
  | [] => None
  | task :: rest =>
      match task with
      | ControlReady _ _ => control_owned_lookup selected occurrence rest
      | ControlPending _ owner snapshot _ _ =>
          if owner =? occurrence then Some snapshot else control_owned_lookup selected occurrence rest
      | ControlDone owner snapshot _ _ =>
          if (owner =? selected) && (owner =? occurrence) then Some snapshot
          else control_owned_lookup selected occurrence rest
      end
  end.

Definition control_redirect_task selected previous (task : control_task Snapshot History) :=
  match task with
  | ControlDone occurrence _ target _ => if occurrence =? selected then target else previous
  | _ => previous
  end.
Definition control_redirect selected previous slots :=
  fold_left (control_redirect_task selected) slots previous.

(* Stage progression may change local cost/finish fields. They remain opaque
   here; no claim says that advancing a Haskell stage preserves such fields. *)
Definition control_advance_task (advance_metadata : control_stage -> nat -> History -> nat * History)
    selected (task : control_task Snapshot History) :=
  match task with
  | ControlPending stage occurrence snapshot target history =>
    if occurrence =? selected then
      let '(target',history') := advance_metadata stage target history in
      match stage with
      | ControlFI => ControlPending ControlDI occurrence snapshot target' history'
      | ControlDI => ControlPending ControlEX occurrence snapshot target' history'
      | ControlEX => ControlPending ControlMEM occurrence snapshot target' history'
      | ControlMEM => ControlDone occurrence snapshot target' history'
      end
    else task
  | _ => task
  end.
Definition control_advance advance_metadata selected slots := map (control_advance_task advance_metadata selected) slots.
Definition control_round advance_metadata currentCache selected slots :=
  control_advance advance_metadata selected (control_gate_slots currentCache selected slots).
Definition control_stage_rank stage :=
  match stage with ControlFI => 4 | ControlDI => 3 | ControlEX => 2 | ControlMEM => 1 end.

(* A selected occurrence appears exactly once; its surroundings are idle after
   flush. This predicate states only metadata ownership, not ISA admission. *)
Definition control_layout selected task slots :=
  exists before after,
    slots = before ++ task :: after /\ control_task_occurrence task = Some selected /\
    Forall control_ready before /\ Forall control_ready after.
Definition control_unique_layout selected task slots :=
  exists before after,
    slots = before ++ task :: after /\ control_task_occurrence task = Some selected /\
    Forall (fun other => control_task_occurrence other <> Some selected) before /\
    Forall (fun other => control_task_occurrence other <> Some selected) after.

Inductive control_driver (advance_metadata : control_stage -> nat -> History -> nat * History)
    (currentCache : Snapshot) selected : list (control_task Snapshot History) -> nat ->
    list (control_task Snapshot History) -> Prop :=
| control_driver_stop slots : control_selected_done selected slots = true ->
    control_driver advance_metadata currentCache selected slots 0 slots
| control_driver_round slots rounds final :
    control_selected_done selected slots = false ->
    control_selected_pending selected slots = true ->
    control_driver advance_metadata currentCache selected (control_round advance_metadata currentCache selected slots) rounds final ->
    control_driver advance_metadata currentCache selected slots (S rounds) final.

Theorem control_gate_active_no_issue selected slots task :
  control_selected_pending selected slots = true ->
  control_gate_action selected slots task <> ControlIssue.
Proof. intros H. unfold control_gate_action. rewrite H. destruct (control_reusable task); discriminate. Qed.
Theorem control_gate_active_reusable_idle selected slots task :
  control_selected_pending selected slots = true -> control_reusable task = true ->
  control_gate_action selected slots task = ControlIdle.
Proof. intros H Hreuse. unfold control_gate_action. now rewrite H, Hreuse. Qed.
Theorem control_done_does_not_activate_gate selected occurrence snapshot target history :
  control_selected_pending selected [ControlDone occurrence snapshot target history] = false.
Proof. reflexivity. Qed.
Theorem control_ready_does_not_activate_gate selected snapshot history :
  control_selected_pending selected [ControlReady snapshot history] = false.
Proof. reflexivity. Qed.

Theorem control_flush_task_snapshot selected task :
  control_task_snapshot (control_flush_task selected task) = control_task_snapshot task.
Proof. destruct task; simpl; [reflexivity| |]; destruct (occurrence =? selected); reflexivity. Qed.
Theorem control_flush_task_history selected task :
  control_task_history (control_flush_task selected task) = control_task_history task.
Proof. destruct task; simpl; [reflexivity| |]; destruct (occurrence =? selected); reflexivity. Qed.
Theorem control_flush_selected_task selected task :
  control_task_occurrence task = Some selected -> control_flush_task selected task = task.
Proof. destruct task; simpl; intros H; inversion H; subst; now rewrite Nat.eqb_refl. Qed.
Theorem control_flush_other_ready selected task :
  control_task_occurrence task <> Some selected -> control_ready (control_flush_task selected task).
Proof.
  destruct task; simpl; auto; intros H;
    destruct (occurrence =? selected) eqn:Heq; simpl; auto;
    apply Nat.eqb_eq in Heq; subst; contradiction.
Qed.
Theorem control_flush_only_selected selected slots task :
  In task (control_flush selected slots) ->
  control_ready task \/ control_task_occurrence task = Some selected.
Proof.
  intros H. apply in_map_iff in H as [original [<- Hin]].
  destruct (control_task_occurrence original) as [occurrence|] eqn:Hocc.
  - destruct (Nat.eq_dec occurrence selected) as [->|Hother].
    + right. rewrite control_flush_selected_task by assumption. assumption.
    + left. apply control_flush_other_ready. congruence.
  - left. apply control_flush_other_ready. congruence.
Qed.
Theorem control_flush_length selected slots : length (control_flush selected slots) = length slots.
Proof. apply length_map. Qed.
Theorem control_flush_snapshots selected slots :
  map control_task_snapshot (control_flush selected slots) = map control_task_snapshot slots.
Proof. induction slots; simpl; auto. now rewrite control_flush_task_snapshot, IHslots. Qed.
Theorem control_flush_histories selected slots :
  map control_task_history (control_flush selected slots) = map control_task_history slots.
Proof. induction slots; simpl; auto. now rewrite control_flush_task_history, IHslots. Qed.
Theorem control_flush_idempotent selected slots :
  control_flush selected (control_flush selected slots) = control_flush selected slots.
Proof.
  induction slots as [|task rest IH]; simpl; auto. rewrite IH.
  f_equal. destruct task; simpl; auto;
    destruct (occurrence =? selected) eqn:H; simpl; auto; now rewrite H.
Qed.
Theorem control_flush_selected_lookup selected slots :
  control_snapshot_lookup selected (control_flush selected slots) = control_snapshot_lookup selected slots.
Proof.
  induction slots as [|task rest IH]; simpl; auto.
  destruct task; simpl; auto;
    destruct (occurrence =? selected) eqn:Heq; simpl; rewrite ?Heq; auto.
Qed.
Theorem control_flush_other_lookup selected other slots :
  other <> selected -> control_snapshot_lookup other (control_flush selected slots) = None.
Proof.
  intros Hneq. induction slots as [|task rest IH]; simpl; auto.
  destruct task; simpl; auto;
    destruct (occurrence =? selected) eqn:Heq; simpl; auto;
    apply Nat.eqb_eq in Heq; subst;
    assert (Hfalse : (selected =? other) = false) by (apply Nat.eqb_neq; congruence);
    now rewrite Hfalse.
Qed.
Theorem control_owned_selected_lookup selected slots :
  control_owned_lookup selected selected slots = control_snapshot_lookup selected slots.
Proof.
  induction slots as [|task rest IH]; simpl; auto.
  destruct task; simpl; auto; rewrite ?IH; auto.
  now rewrite andb_diag.
Qed.
Theorem control_flush_selected_owned_lookup selected slots :
  control_owned_lookup selected selected (control_flush selected slots) = control_owned_lookup selected selected slots.
Proof. rewrite !control_owned_selected_lookup. apply control_flush_selected_lookup. Qed.
Theorem control_flush_other_owned_lookup selected other slots :
  other <> selected -> control_owned_lookup selected other (control_flush selected slots) = None.
Proof.
  intros Hneq. induction slots as [|task rest IH]; simpl; auto.
  destruct task; simpl; auto;
    destruct (occurrence =? selected) eqn:Heq; simpl; auto;
    apply Nat.eqb_eq in Heq; subst;
    assert (Hfalse : (selected =? other) = false) by (apply Nat.eqb_neq; congruence);
    rewrite Hfalse, ?andb_false_r; exact IH.
Qed.

Theorem control_flush_unique_layout selected task slots :
  control_unique_layout selected task slots ->
  control_layout selected task (control_flush selected slots).
Proof.
  intros [before [after [-> [Hselected [Hbefore Hafter]]]]].
  exists (control_flush selected before), (control_flush selected after).
  split; [unfold control_flush; rewrite map_app; simpl; now rewrite control_flush_selected_task by assumption|].
  repeat split; auto; apply Forall_map; eapply Forall_impl; eauto;
    intros; now apply control_flush_other_ready.
Qed.

Theorem control_redirect_without_done selected slots previous :
  control_selected_done selected slots = false -> control_redirect selected previous slots = previous.
Proof.
  revert previous. induction slots as [|task rest IH]; intros previous H; simpl in *; auto.
  apply orb_false_iff in H as [Hhead Htail]. rewrite IH by assumption.
  destruct task; simpl in *; auto. now rewrite Hhead.
Qed.
Theorem control_redirect_changed_only_done selected slots previous :
  control_redirect selected previous slots <> previous ->
  exists snapshot target history, In (ControlDone selected snapshot target history) slots.
Proof.
  intros Hchanged. assert (Hdone : control_selected_done selected slots = true).
  { destruct (control_selected_done selected slots) eqn:H; auto.
    exfalso; apply Hchanged; apply control_redirect_without_done; assumption. }
  apply existsb_exists in Hdone as [task [Hin Htask]].
  destruct task; simpl in Htask; try discriminate.
  apply Nat.eqb_eq in Htask; subst. eauto.
Qed.

Theorem control_advance_task_snapshot advance_metadata selected task :
  control_task_snapshot (control_advance_task advance_metadata selected task) = control_task_snapshot task.
Proof. destruct task; simpl; auto. destruct (occurrence =? selected); auto. destruct (advance_metadata stage target history) as [nextTarget nextHistory]. destruct stage; reflexivity. Qed.
Theorem control_advance_task_occurrence advance_metadata selected task :
  control_task_occurrence (control_advance_task advance_metadata selected task) = control_task_occurrence task.
Proof. destruct task; simpl; auto. destruct (occurrence =? selected); auto. destruct (advance_metadata stage target history) as [nextTarget nextHistory]. destruct stage; reflexivity. Qed.
Theorem control_advance_length advance_metadata selected slots : length (control_advance advance_metadata selected slots) = length slots.
Proof. apply length_map. Qed.
Theorem control_advance_snapshots advance_metadata selected slots :
  map control_task_snapshot (control_advance advance_metadata selected slots) = map control_task_snapshot slots.
Proof. induction slots; simpl; auto. now rewrite control_advance_task_snapshot, IHslots. Qed.

Theorem control_gate_task_history currentCache selected slots task :
  control_task_history (control_gate_task currentCache selected slots task) = control_task_history task.
Proof. unfold control_gate_task, control_gate_when. destruct (_ && _); reflexivity. Qed.
Theorem control_gate_active_rebases currentCache selected slots task :
  control_selected_pending selected slots = true -> control_reusable task = true ->
  control_gate_task currentCache selected slots task = ControlReady currentCache (control_task_history task).
Proof. intros Hactive Hreuse. unfold control_gate_task, control_gate_when. now rewrite Hactive,Hreuse. Qed.
Lemma control_gate_when_owned_lookup currentCache active selected i slots :
  control_selected_done selected slots = false ->
  control_owned_lookup selected i (map (control_gate_when currentCache active) slots) =
    control_owned_lookup selected i slots.
Proof.
  induction slots as [|task rest IH]; intros Hdone; simpl in *; auto.
  apply orb_false_iff in Hdone as [Hhead Htail].
  destruct task; destruct active; simpl in *; rewrite ?Hhead; simpl;
    rewrite IH by assumption; reflexivity.
Qed.
Theorem control_gate_owned_lookup currentCache selected i slots :
  control_selected_done selected slots = false ->
  control_owned_lookup selected i (control_gate_slots currentCache selected slots) =
    control_owned_lookup selected i slots.
Proof. apply control_gate_when_owned_lookup. Qed.
Lemma control_advance_owned_lookup advance_metadata selected i slots :
  control_owned_lookup selected i (control_advance advance_metadata selected slots) =
    control_owned_lookup selected i slots.
Proof.
  induction slots as [|task rest IH]; simpl; auto. destruct task; simpl; try (rewrite IH; reflexivity).
  destruct (occurrence =? selected) eqn:Heq; simpl; [|now rewrite IH].
  apply Nat.eqb_eq in Heq; subst.
  destruct (advance_metadata stage target history) as [nextTarget nextHistory].
  destruct stage; simpl; rewrite ?Nat.eqb_refl, IH; reflexivity.
Qed.
Theorem control_round_owned_lookup advance_metadata currentCache selected i slots :
  control_selected_done selected slots = false ->
  control_owned_lookup selected i (control_round advance_metadata currentCache selected slots) =
    control_owned_lookup selected i slots.
Proof. intros Hdone. unfold control_round. rewrite control_advance_owned_lookup. now apply control_gate_owned_lookup. Qed.

Theorem control_driver_stops_done advance_metadata currentCache selected slots rounds final :
  control_driver advance_metadata currentCache selected slots rounds final -> control_selected_done selected slots = true ->
  rounds = 0 /\ final = slots.
Proof. intros Hrun Hdone. inversion Hrun; subst; auto; congruence. Qed.
Theorem control_driver_final_done advance_metadata currentCache selected slots rounds final :
  control_driver advance_metadata currentCache selected slots rounds final -> control_selected_done selected final = true.
Proof. intros Hrun; induction Hrun; assumption. Qed.
Theorem control_driver_round_gate advance_metadata currentCache selected slots rounds final :
  control_driver advance_metadata currentCache selected slots (S rounds) final ->
  forall task, control_gate_action selected slots task <> ControlIssue.
Proof. intros Hrun task. inversion Hrun; subst. now apply control_gate_active_no_issue. Qed.
Theorem control_driver_length advance_metadata currentCache selected slots rounds final :
  control_driver advance_metadata currentCache selected slots rounds final -> length final = length slots.
Proof. intros Hrun; induction Hrun; auto. rewrite IHHrun. unfold control_round. rewrite control_advance_length. apply length_map. Qed.
Theorem control_driver_owned_lookup advance_metadata currentCache selected slots rounds final :
  control_driver advance_metadata currentCache selected slots rounds final ->
  forall i, control_owned_lookup selected i final = control_owned_lookup selected i slots.
Proof. intros Hrun; induction Hrun; intros i; auto. rewrite IHHrun. now apply control_round_owned_lookup. Qed.
Lemma control_ready_pending_false selected slots : Forall control_ready slots ->
  control_selected_pending selected slots = false.
Proof. intros H; induction H; simpl; auto. destruct x; simpl in *; tauto. Qed.
Lemma control_ready_done_false selected slots : Forall control_ready slots ->
  control_selected_done selected slots = false.
Proof. intros H; induction H; simpl; auto. destruct x; simpl in *; tauto. Qed.
Lemma control_ready_advance advance_metadata selected slots : Forall control_ready slots ->
  control_advance advance_metadata selected slots = slots.
Proof. intros H; induction H; simpl; auto. destruct x; simpl in *; try contradiction. now rewrite IHForall. Qed.
Lemma control_context_pending selected before task after :
  Forall control_ready before -> Forall control_ready after ->
  control_selected_pending selected (before ++ task :: after) = control_task_pending selected task.
Proof.
  intros Hbefore Hafter. unfold control_selected_pending.
  rewrite existsb_app. change (control_selected_pending selected before ||
    (control_task_pending selected task || control_selected_pending selected after) = control_task_pending selected task).
  rewrite control_ready_pending_false by assumption.
  rewrite control_ready_pending_false by assumption. simpl. now rewrite orb_false_r.
Qed.
Lemma control_context_done selected before task after :
  Forall control_ready before -> Forall control_ready after ->
  control_selected_done selected (before ++ task :: after) = control_task_done selected task.
Proof.
  intros Hbefore Hafter. unfold control_selected_done.
  rewrite existsb_app. change (control_selected_done selected before ||
    (control_task_done selected task || control_selected_done selected after) = control_task_done selected task).
  rewrite control_ready_done_false by assumption.
  rewrite control_ready_done_false by assumption. simpl. now rewrite orb_false_r.
Qed.
Lemma control_context_advance advance_metadata selected before task after :
  Forall control_ready before -> Forall control_ready after ->
  control_advance advance_metadata selected (before ++ task :: after) =
    before ++ control_advance_task advance_metadata selected task :: after.
Proof.
  intros Hbefore Hafter. unfold control_advance. rewrite map_app. simpl.
  change (control_advance advance_metadata selected before ++
    control_advance_task advance_metadata selected task :: control_advance advance_metadata selected after =
    before ++ control_advance_task advance_metadata selected task :: after).
  now rewrite !control_ready_advance by assumption.
Qed.
Lemma control_rebase_is_ready currentCache slots :
  Forall control_ready (control_rebase_ready currentCache slots).
Proof. apply Forall_map, Forall_forall. intros task Hin. exact I. Qed.
Lemma control_rebase_idempotent currentCache slots :
  control_rebase_ready currentCache (control_rebase_ready currentCache slots) = control_rebase_ready currentCache slots.
Proof. induction slots; simpl; auto. unfold control_rebase_ready in *. simpl in *. now rewrite IHslots. Qed.
Lemma control_gate_ready currentCache slots : Forall control_ready slots ->
  map (control_gate_when currentCache true) slots = control_rebase_ready currentCache slots.
Proof. intros H. induction H; simpl; auto. destruct x; simpl in *; try contradiction. now rewrite IHForall. Qed.
Lemma control_gate_pending_context currentCache selected before after stage snapshot target history :
  Forall control_ready before -> Forall control_ready after ->
  control_gate_slots currentCache selected
    (before ++ ControlPending stage selected snapshot target history :: after) =
    control_rebase_ready currentCache before ++
      ControlPending stage selected snapshot target history :: control_rebase_ready currentCache after.
Proof.
  intros Hbefore Hafter. unfold control_gate_slots, control_gate_task.
  rewrite control_context_pending by assumption. simpl. rewrite Nat.eqb_refl.
  rewrite map_app. simpl. rewrite !control_gate_ready by assumption. reflexivity.
Qed.
Lemma control_round_pending_context advance_metadata currentCache selected before after stage snapshot target history :
  Forall control_ready before -> Forall control_ready after ->
  control_round advance_metadata currentCache selected
    (before ++ ControlPending stage selected snapshot target history :: after) =
    control_rebase_ready currentCache before ++
      control_advance_task advance_metadata selected (ControlPending stage selected snapshot target history) ::
      control_rebase_ready currentCache after.
Proof.
  intros Hbefore Hafter. unfold control_round. rewrite control_gate_pending_context by assumption.
  apply control_context_advance; apply control_rebase_is_ready.
Qed.
Lemma control_ready_redirect selected slots previous : Forall control_ready slots ->
  control_redirect selected previous slots = previous.
Proof. intros H. apply control_redirect_without_done. now apply control_ready_done_false. Qed.
Theorem control_done_context_redirect selected before after snapshot target history previous :
  Forall control_ready before -> Forall control_ready after ->
  control_redirect selected previous
    (before ++ ControlDone selected snapshot target history :: after) = target.
Proof.
  intros Hbefore Hafter. unfold control_redirect. rewrite fold_left_app.
  change (control_redirect selected
    (control_redirect_task selected (control_redirect selected previous before)
      (ControlDone selected snapshot target history)) after = target).
  rewrite control_ready_redirect by assumption. simpl. rewrite Nat.eqb_refl.
  reflexivity.
Qed.
Theorem control_pending_context_no_redirect selected before after stage snapshot target history previous :
  Forall control_ready before -> Forall control_ready after ->
  control_redirect selected previous
    (before ++ ControlPending stage selected snapshot target history :: after) = previous.
Proof.
  intros Hbefore Hafter. apply control_redirect_without_done.
  rewrite control_context_done by assumption. reflexivity.
Qed.

Lemma control_pending_context_round advance_metadata currentCache selected before after stage snapshot target history rounds final :
  Forall control_ready before -> Forall control_ready after ->
  control_driver advance_metadata currentCache selected
    (control_rebase_ready currentCache before ++ control_advance_task advance_metadata selected
      (ControlPending stage selected snapshot target history) :: control_rebase_ready currentCache after) rounds final ->
  control_driver advance_metadata currentCache selected
    (before ++ ControlPending stage selected snapshot target history :: after) (S rounds) final.
Proof.
  intros Hbefore Hafter Hrun. apply control_driver_round.
  - rewrite control_context_done by assumption. reflexivity.
  - rewrite control_context_pending by assumption. simpl. apply Nat.eqb_refl.
  - rewrite control_round_pending_context by assumption. exact Hrun.
Qed.

(* Only the stage rank is fixed. In particular EX/MEM may compute a new PC,
   and a stage may update local finish/cost metadata. *)
Theorem control_pending_context_completes advance_metadata currentCache selected before after stage snapshot target history :
  Forall control_ready before -> Forall control_ready after ->
  exists finalTarget finalHistory,
    control_driver advance_metadata currentCache selected
      (before ++ ControlPending stage selected snapshot target history :: after)
      (control_stage_rank stage)
      (control_rebase_ready currentCache before ++ ControlDone selected snapshot finalTarget finalHistory ::
        control_rebase_ready currentCache after).
Proof.
  intros Hbefore Hafter. destruct stage.
  - destruct (advance_metadata ControlFI target history) as [t1 h1] eqn:H1.
    destruct (advance_metadata ControlDI t1 h1) as [t2 h2] eqn:H2.
    destruct (advance_metadata ControlEX t2 h2) as [t3 h3] eqn:H3.
    destruct (advance_metadata ControlMEM t3 h3) as [t4 h4] eqn:H4.
    exists t4,h4. simpl. apply control_pending_context_round; auto using control_rebase_is_ready.
    rewrite ?control_rebase_idempotent.
    simpl. rewrite Nat.eqb_refl,H1. apply control_pending_context_round; auto using control_rebase_is_ready.
    rewrite ?control_rebase_idempotent.
    simpl. rewrite Nat.eqb_refl,H2. apply control_pending_context_round; auto using control_rebase_is_ready.
    rewrite ?control_rebase_idempotent.
    simpl. rewrite Nat.eqb_refl,H3. apply control_pending_context_round; auto using control_rebase_is_ready.
    rewrite ?control_rebase_idempotent.
    simpl. rewrite Nat.eqb_refl,H4. apply control_driver_stop.
    rewrite control_context_done by apply control_rebase_is_ready. simpl. apply Nat.eqb_refl.
  - destruct (advance_metadata ControlDI target history) as [t2 h2] eqn:H2.
    destruct (advance_metadata ControlEX t2 h2) as [t3 h3] eqn:H3.
    destruct (advance_metadata ControlMEM t3 h3) as [t4 h4] eqn:H4.
    exists t4,h4. simpl. apply control_pending_context_round; auto using control_rebase_is_ready.
    rewrite ?control_rebase_idempotent.
    simpl. rewrite Nat.eqb_refl,H2. apply control_pending_context_round; auto using control_rebase_is_ready.
    rewrite ?control_rebase_idempotent.
    simpl. rewrite Nat.eqb_refl,H3. apply control_pending_context_round; auto using control_rebase_is_ready.
    rewrite ?control_rebase_idempotent.
    simpl. rewrite Nat.eqb_refl,H4. apply control_driver_stop.
    rewrite control_context_done by apply control_rebase_is_ready. simpl. apply Nat.eqb_refl.
  - destruct (advance_metadata ControlEX target history) as [t3 h3] eqn:H3.
    destruct (advance_metadata ControlMEM t3 h3) as [t4 h4] eqn:H4.
    exists t4,h4. simpl. apply control_pending_context_round; auto using control_rebase_is_ready.
    rewrite ?control_rebase_idempotent.
    simpl. rewrite Nat.eqb_refl,H3. apply control_pending_context_round; auto using control_rebase_is_ready.
    rewrite ?control_rebase_idempotent.
    simpl. rewrite Nat.eqb_refl,H4. apply control_driver_stop.
    rewrite control_context_done by apply control_rebase_is_ready. simpl. apply Nat.eqb_refl.
  - destruct (advance_metadata ControlMEM target history) as [t4 h4] eqn:H4.
    exists t4,h4. simpl. apply control_pending_context_round; auto using control_rebase_is_ready.
    rewrite ?control_rebase_idempotent.
    simpl. rewrite Nat.eqb_refl,H4. apply control_driver_stop.
    rewrite control_context_done by apply control_rebase_is_ready. simpl. apply Nat.eqb_refl.
Qed.

Theorem control_flushed_pending_completes advance_metadata currentCache selected slots stage snapshot target history :
  control_unique_layout selected (ControlPending stage selected snapshot target history) slots ->
  exists final,
    control_driver advance_metadata currentCache selected (control_flush selected slots) (control_stage_rank stage) final /\
    control_selected_done selected final = true /\
    length final = length slots /\ control_stage_rank stage <= 4.
Proof.
  intros Hunique. apply control_flush_unique_layout in Hunique.
  destruct Hunique as [before [after [Hslots [_ [Hbefore Hafter]]]]].
  destruct (control_pending_context_completes advance_metadata currentCache selected before after stage snapshot target history Hbefore Hafter)
    as [finalTarget [finalHistory Hrun]].
  exists (control_rebase_ready currentCache before ++ ControlDone selected snapshot finalTarget finalHistory ::
    control_rebase_ready currentCache after).
  rewrite <- Hslots in Hrun. split; [exact Hrun|]. split.
  - eapply control_driver_final_done; eauto.
  - split.
    + rewrite (control_driver_length _ _ _ _ _ _ Hrun). apply control_flush_length.
    + destruct stage; simpl; lia.
Qed.

Theorem control_driver_deterministic advance_metadata currentCache selected slots rounds final rounds' final' :
  control_driver advance_metadata currentCache selected slots rounds final ->
  control_driver advance_metadata currentCache selected slots rounds' final' -> rounds = rounds' /\ final = final'.
Proof.
  intros Hrun. revert rounds' final'. induction Hrun; intros rounds' final' Hother; inversion Hother; subst; try congruence.
  - auto.
  - match goal with Htail : control_driver _ _ _ (control_round _ _ _ _) _ _ |- _ =>
      destruct (IHHrun _ _ Htail) as [-> ->]; auto end.
Qed.
End ControlTasks.
