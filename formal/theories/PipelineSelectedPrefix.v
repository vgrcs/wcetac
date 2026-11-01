(* SPDX-License-Identifier: BSD-3-Clause
   The first pending-control selection is observed directly in a causal
   prefix. Selection chooses the oldest live occurrence. Its phase is derived
   from recorded events and current time; no ordinary future completion or
   supplied selected phase is needed.

   Isolation below projects scheduling metadata only. Previously issued cache
   accesses, saved snapshots and LR service history are not erased by it;
   their synchronization belongs to the coordinated resource adapter. This
   module does not identify arbitrary Haskell task vectors with these states. *)
From Stdlib Require Import List Bool Arith Lia.
From WcetProof Require Import PipelineObserved PipelineControlTasks.
Import ListNotations.
Open Scope nat_scope.

Inductive selected_status := SelectedAbsent | SelectedPending (stage : control_stage) | SelectedDone.
Definition selected_status_at h i :=
  match nth_error (observed_retires h) i with
  | Some _ => SelectedDone
  | None => match nth_error (observed_issues h) i with
    | None => SelectedAbsent
    | Some issue => match nth_error (observed_decodes h) i with
      | Some d => SelectedPending (if d+2 =? observed_round h then ControlMEM else ControlEX)
      | None => SelectedPending (if observed_ready issue <=? observed_round h then ControlDI else ControlFI)
      end
    end
  end.
Definition selected_advance status :=
  match status with
  | SelectedPending ControlFI => SelectedPending ControlDI
  | SelectedPending ControlDI => SelectedPending ControlEX
  | SelectedPending ControlEX => SelectedPending ControlMEM
  | SelectedPending ControlMEM => SelectedDone
  | other => other
  end.
Definition selected_rank status :=
  match status with SelectedPending stage => control_stage_rank stage | _ => 0 end.
Definition selected_list {A : Type} (value : option A) :=
  match value with None => [] | Some x => [x] end.
Definition selected_isolate h i := ObservedPrefix (observed_round h)
  (selected_list (nth_error (observed_issues h) i))
  (selected_list (nth_error (observed_decodes h) i))
  (selected_list (nth_error (observed_retires h) i)).

Lemma selected_list_head {A : Type} (entry : option A) : nth_error (selected_list entry) 0 = entry.
Proof. destruct entry; reflexivity. Qed.
Theorem selected_isolate_status h i : selected_status_at (selected_isolate h i) 0 = selected_status_at h i.
Proof. unfold selected_status_at, selected_isolate; simpl.
  destruct (nth_error (observed_retires h) i), (nth_error (observed_issues h) i),
    (nth_error (observed_decodes h) i); reflexivity. Qed.
Lemma selected_no_retire h : nth_error (observed_retires h) (observed_retired h) = None.
Proof. apply nth_error_None. unfold observed_retired; lia. Qed.
Lemma selected_no_decode_count h : observed_count_wf h ->
  nth_error (observed_decodes h) (observed_retired h) = None -> observed_decoded h = observed_retired h.
Proof. intros [Hrd _] Hnone. apply nth_error_None in Hnone. unfold observed_decoded in *; lia. Qed.
Lemma selected_issue_exists h : observed_retired h < observed_issued h ->
  exists issue, nth_error (observed_issues h) (observed_retired h) = Some issue.
Proof. apply observed_nth_exists. Qed.
Theorem selected_phase_derived h : observed_retired h < observed_issued h ->
  exists stage, selected_status_at h (observed_retired h) = SelectedPending stage.
Proof.
  intros Hlive. destruct (selected_issue_exists h Hlive) as [issue Hissue].
  unfold selected_status_at. rewrite selected_no_retire,Hissue.
  destruct (nth_error (observed_decodes h) (observed_retired h)); eauto.
Qed.
Theorem selected_gate_keeps_issue_history resources h :
  observed_issues (observed_step resources None h) = observed_issues h.
Proof. apply observed_control_gate. Qed.

Lemma selected_decode_after resources h : observed_count_wf h ->
  nth_error (observed_decodes (observed_step resources None h)) (observed_retired h) =
  match nth_error (observed_decodes h) (observed_retired h) with
  | Some d => Some d
  | None => if observed_decode_enabled resources h then Some (observed_round h) else None
  end.
Proof.
  intros Hwf. destruct (nth_error (observed_decodes h) (observed_retired h)) as [d|] eqn:Hdecode.
  - eapply observed_step_old_decode; eauto.
  - pose proof (selected_no_decode_count h Hwf Hdecode) as Hcount.
    unfold observed_step; simpl. destruct (observed_decode_enabled resources h); [|exact Hdecode].
    change (length (observed_decodes h) = observed_retired h) in Hcount.
    rewrite <- Hcount. apply observed_nth_new.
Qed.
Lemma selected_retire_after resources h :
  nth_error (observed_retires (observed_step resources None h)) (observed_retired h) =
  if observed_retire_enabled h then Some (observed_round h) else None.
Proof.
  unfold observed_step; simpl. destruct (observed_retire_enabled h);
    [apply observed_nth_new|apply selected_no_retire].
Qed.
Lemma selected_undecoded_guard resources h issue :
  observed_count_wf h ->
  nth_error (observed_issues h) (observed_retired h) = Some issue ->
  nth_error (observed_decodes h) (observed_retired h) = None ->
  observed_decode_enabled resources h = (observed_ready issue <=? observed_round h).
Proof.
  intros Hwf Hissue Hdecode. pose proof (selected_no_decode_count h Hwf Hdecode) as Hcount.
  unfold observed_decode_enabled,observed_reservations_free. rewrite Hcount,Hissue,Nat.sub_diag.
  simpl. apply andb_true_r.
Qed.

(* Simultaneously advancing younger tasks before discarding them cannot
   alter the selected issue/decode/retirement observation. Both sides retain
   the same elapsed round. Resource publication is deliberately outside this
   metadata equality. The isolated resource function is arbitrary because no
   other occurrence can own a reservation there. *)
Theorem selected_update_before_isolate resources isolatedResources h :
  observed_count_wf h -> observed_retired h < observed_issued h ->
  selected_isolate (observed_step resources None h) (observed_retired h) =
  observed_step isolatedResources None (selected_isolate h (observed_retired h)).
Proof.
  intros Hwf Hlive. destruct (selected_issue_exists h Hlive) as [issue Hissue].
  unfold selected_isolate at 1.
  rewrite selected_gate_keeps_issue_history,selected_decode_after by assumption.
  rewrite selected_retire_after,Hissue.
  unfold selected_isolate. rewrite selected_no_retire,Hissue.
  destruct (nth_error (observed_decodes h) (observed_retired h)) as [d|] eqn:Hdecode.
  - unfold observed_retire_enabled. rewrite Hdecode.
    unfold observed_step,observed_decode_enabled,observed_retire_enabled,
      observed_decoded,observed_retired; simpl.
    destruct (d+2 =? observed_round h); reflexivity.
  - rewrite (selected_undecoded_guard resources h issue Hwf Hissue Hdecode).
    unfold observed_retire_enabled. rewrite Hdecode.
    unfold observed_step,observed_decode_enabled,observed_retire_enabled,
      observed_decoded,observed_retired,observed_reservations_free; simpl.
    rewrite andb_true_r. destruct (observed_ready issue <=? observed_round h); reflexivity.
Qed.

Lemma selected_issue_past h issue : observed_past h ->
  nth_error (observed_issues h) (observed_retired h) = Some issue ->
  observed_issue_round issue < observed_round h.
Proof. intros [Hpast _] Hget. apply (proj1 (Forall_forall _ _) Hpast).
  eapply nth_error_In; eauto. Qed.
Lemma selected_ready_within_one h issue : observed_past h ->
  nth_error (observed_issues h) (observed_retired h) = Some issue ->
  observed_ready issue <= S (observed_round h).
Proof.
  intros Hpast Hget. pose proof (selected_issue_past h issue Hpast Hget).
  unfold observed_ready. destruct (observed_issue_extra issue); lia.
Qed.
Theorem selected_decoded_phase h d :
  observed_past h -> observed_tail_pending h ->
  nth_error (observed_decodes h) (observed_retired h) = Some d ->
  (d+2 = observed_round h /\ selected_status_at h (observed_retired h) = SelectedPending ControlMEM) \/
  (d+2 = S (observed_round h) /\ selected_status_at h (observed_retired h) = SelectedPending ControlEX) \/
  selected_status_at h (observed_retired h) = SelectedAbsent.
Proof.
  intros Hpast Htail Hd. pose proof (observed_pending_decoded_finishes_soon h _ d Hpast Htail (Nat.le_refl _) Hd)
    as [Hnow|Hnext]; unfold selected_status_at; rewrite selected_no_retire;
    destruct (nth_error (observed_issues h) (observed_retired h)) as [issue|]; auto;
    rewrite Hd.
  - rewrite Hnow,Nat.eqb_refl. auto.
  - assert ((d+2 =? observed_round h) = false) as Hneq by (apply Nat.eqb_neq; lia).
    rewrite Hneq. auto.
Qed.

Theorem selected_step_progress resources h :
  observed_wf h -> observed_tail_pending h -> observed_retired h < observed_issued h ->
  selected_status_at (observed_step resources None h) (observed_retired h) =
  selected_advance (selected_status_at h (observed_retired h)).
Proof.
  intros Hwf Htail Hlive. destruct (selected_issue_exists h Hlive) as [issue Hissue].
  unfold selected_status_at at 1.
  rewrite selected_retire_after,selected_gate_keeps_issue_history,Hissue,
    selected_decode_after by exact (proj1 Hwf).
  unfold selected_status_at. rewrite selected_no_retire,Hissue.
  destruct (nth_error (observed_decodes h) (observed_retired h)) as [d|] eqn:Hdecode.
  - unfold observed_retire_enabled. rewrite Hdecode.
    pose proof (observed_pending_decoded_finishes_soon h _ d (proj1 (proj2 Hwf)) Htail
      (Nat.le_refl _) Hdecode) as [Hnow|Hnext].
    + rewrite Hnow,Nat.eqb_refl. reflexivity.
    + assert ((d+2 =? observed_round h) = false) as Hneq by (apply Nat.eqb_neq; lia).
      rewrite Hneq. change (SelectedPending (if d+2 =? S (observed_round h) then ControlMEM else ControlEX) =
        SelectedPending ControlMEM). rewrite Hnext,Nat.eqb_refl. reflexivity.
  - unfold observed_retire_enabled. rewrite Hdecode.
    rewrite (selected_undecoded_guard resources h issue (proj1 Hwf) Hissue Hdecode).
    pose proof (selected_ready_within_one h issue (proj1 (proj2 Hwf)) Hissue) as Hready.
    destruct (observed_ready issue <=? observed_round h) eqn:Henabled.
    + change (SelectedPending (if observed_round h+2 =? S (observed_round h) then ControlMEM else ControlEX) =
        SelectedPending ControlEX).
      assert ((observed_round h+2 =? S (observed_round h)) = false) as Hneq by (apply Nat.eqb_neq; lia).
      rewrite Hneq. reflexivity.
    + change (SelectedPending (if observed_ready issue <=? S (observed_round h) then ControlDI else ControlFI) =
        SelectedPending ControlDI).
      assert ((observed_ready issue <=? S (observed_round h)) = true) as Hnext by (apply Nat.leb_le; exact Hready).
      now rewrite Hnext.
Qed.

Theorem selected_retirement_exact resources h :
  observed_retired (observed_step resources None h) =
  if observed_retire_enabled h then S (observed_retired h) else observed_retired h.
Proof.
  unfold observed_retired,observed_step; simpl. destruct (observed_retire_enabled h);
    rewrite ?length_app; simpl; lia.
Qed.
Theorem selected_no_younger_retirement resources h i :
  observed_retired h < i ->
  nth_error (observed_retires (observed_step resources None h)) i = None.
Proof.
  intros Hi. apply nth_error_None. change (observed_retired (observed_step resources None h) <= i).
  rewrite selected_retirement_exact. destruct (observed_retire_enabled h); lia.
Qed.
Theorem selected_not_done_retirement_stays resources h :
  selected_status_at (observed_step resources None h) (observed_retired h) <> SelectedDone ->
  observed_retired (observed_step resources None h) = observed_retired h.
Proof.
  intros Hnot. rewrite selected_retirement_exact. destruct (observed_retire_enabled h) eqn:Hret; auto.
  exfalso; apply Hnot. unfold selected_status_at. rewrite selected_retire_after,Hret. reflexivity.
Qed.

Definition selected_stage_evidence h stage :=
  match stage with
  | ControlFI => exists issue,
      nth_error (observed_issues h) (observed_retired h) = Some issue /\
      nth_error (observed_decodes h) (observed_retired h) = None /\
      observed_ready issue = S (observed_round h)
  | ControlDI => exists issue,
      nth_error (observed_issues h) (observed_retired h) = Some issue /\
      nth_error (observed_decodes h) (observed_retired h) = None /\
      observed_ready issue <= observed_round h
  | ControlEX => exists d,
      nth_error (observed_decodes h) (observed_retired h) = Some d /\
      d+2 = S (observed_round h)
  | ControlMEM => exists d,
      nth_error (observed_decodes h) (observed_retired h) = Some d /\
      d+2 = observed_round h
  end.
Theorem selected_phase_characterization h :
  observed_wf h -> observed_tail_pending h -> observed_retired h < observed_issued h ->
  exists stage, selected_status_at h (observed_retired h) = SelectedPending stage /\
    selected_stage_evidence h stage.
Proof.
  intros Hwf Htail Hlive. destruct (selected_issue_exists h Hlive) as [issue Hissue].
  unfold selected_status_at. rewrite selected_no_retire,Hissue.
  destruct (nth_error (observed_decodes h) (observed_retired h)) as [d|] eqn:Hd.
  - pose proof (observed_pending_decoded_finishes_soon h _ d (proj1 (proj2 Hwf)) Htail
      (Nat.le_refl _) Hd) as Htime.
    destruct (d+2 =? observed_round h) eqn:Hnow.
    + apply Nat.eqb_eq in Hnow. exists ControlMEM; split; [reflexivity|]. exists d; auto.
    + apply Nat.eqb_neq in Hnow. exists ControlEX; split; [reflexivity|]. exists d; split; [exact Hd|lia].
  - pose proof (selected_ready_within_one h issue (proj1 (proj2 Hwf)) Hissue).
    destruct (observed_ready issue <=? observed_round h) eqn:Hready.
    + apply Nat.leb_le in Hready. exists ControlDI; split; [reflexivity|]. exists issue; auto.
    + apply Nat.leb_gt in Hready. exists ControlFI; split; [reflexivity|]. exists issue; repeat split; auto; lia.
Qed.

(* This driver stops at the selected completion. A later round may otherwise
   retire a younger task; it is not part of this local control observation. *)
Inductive selected_drain resources selected : observed_prefix -> nat -> observed_prefix -> Prop :=
| selected_drain_stop h : selected_status_at h selected = SelectedDone ->
    selected_drain resources selected h 0 h
| selected_drain_round h stage rounds final :
    selected_status_at h selected = SelectedPending stage -> observed_retired h = selected ->
    selected_drain resources selected (observed_step resources None h) rounds final ->
    selected_drain resources selected h (S rounds) final.

Lemma selected_pending_has_issue h i stage :
  selected_status_at h i = SelectedPending stage -> i < observed_issued h.
Proof.
  unfold selected_status_at. destruct (nth_error (observed_retires h) i); try discriminate.
  destruct (nth_error (observed_issues h) i) eqn:Hissue; try discriminate.
  intros _. eapply observed_nth_bound; eauto.
Qed.
Lemma selected_drain_completes_rank resources bound : forall h selected stage,
  control_stage_rank stage <= bound -> observed_wf h -> observed_tail_pending h ->
  observed_retired h = selected -> selected_status_at h selected = SelectedPending stage ->
  exists final, selected_drain resources selected h (control_stage_rank stage) final.
Proof.
  induction bound as [|bound IH]; intros h selected stage Hbound Hwf Htail Hselected Hstatus.
  - destruct stage; simpl in Hbound; lia.
  - assert (Hlive : observed_retired h < observed_issued h).
    { rewrite Hselected. eapply selected_pending_has_issue; exact Hstatus. }
    pose proof (selected_step_progress resources h Hwf Htail Hlive) as Hprogress.
    rewrite Hselected,Hstatus in Hprogress.
    assert (Hwfnext : observed_wf (observed_step resources None h)) by (apply observed_step_wf; exact Hwf).
    assert (Htailnext : observed_tail_pending (observed_step resources None h)).
    { apply observed_step_tail_pending; [exact (proj1 (proj2 (proj2 Hwf)))|exact Htail]. }
    destruct (selected_advance (SelectedPending stage)) as [|nextStage|] eqn:Hadvance.
    + destruct stage; discriminate.
    + assert (Hrank : control_stage_rank stage = S (control_stage_rank nextStage)).
      { destruct stage; simpl in Hadvance; inversion Hadvance; reflexivity. }
      assert (HnextSelected : observed_retired (observed_step resources None h) = selected).
      { rewrite <- Hselected. apply selected_not_done_retirement_stays.
        rewrite Hselected,Hprogress. discriminate. }
      destruct (IH (observed_step resources None h) selected nextStage ltac:(lia)
        Hwfnext Htailnext HnextSelected Hprogress) as [final Hrun].
      exists final. rewrite Hrank. econstructor; eauto.
    + assert (Hrank : control_stage_rank stage = 1).
      { destruct stage; simpl in Hadvance; try discriminate; reflexivity. }
      exists (observed_step resources None h). rewrite Hrank.
      econstructor; eauto using selected_drain_stop.
Qed.

Theorem selected_drain_final_done resources selected h rounds final :
  selected_drain resources selected h rounds final -> selected_status_at final selected = SelectedDone.
Proof. intros H; induction H; assumption. Qed.
Theorem selected_drain_round_count resources selected h rounds final :
  selected_drain resources selected h rounds final -> observed_round final = observed_round h + rounds.
Proof. intros H; induction H; simpl; [lia|]. rewrite IHselected_drain.
  unfold observed_step; simpl; lia. Qed.
Theorem selected_drain_issue_history resources selected h rounds final :
  selected_drain resources selected h rounds final -> observed_issues final = observed_issues h.
Proof. intros H; induction H; auto. Qed.
Theorem selected_drain_stops_done resources selected h rounds final :
  selected_drain resources selected h rounds final -> selected_status_at h selected = SelectedDone ->
  rounds = 0 /\ final = h.
Proof. intros H; inversion H; subst; intros; try congruence; auto. Qed.

Theorem selected_prefix_completes resources h :
  observed_wf h -> observed_tail_pending h -> observed_retired h < observed_issued h ->
  exists stage final,
    selected_status_at h (observed_retired h) = SelectedPending stage /\
    selected_stage_evidence h stage /\
    selected_drain resources (observed_retired h) h (control_stage_rank stage) final /\
    selected_status_at final (observed_retired h) = SelectedDone /\
    observed_round final = observed_round h + control_stage_rank stage /\
    observed_issues final = observed_issues h /\ control_stage_rank stage <= 4.
Proof.
  intros Hwf Htail Hlive.
  destruct (selected_phase_characterization h Hwf Htail Hlive) as [stage [Hstatus Hevidence]].
  assert (Hrank : control_stage_rank stage <= 4) by (destruct stage; simpl; lia).
  destruct (selected_drain_completes_rank resources 4 h (observed_retired h) stage
    Hrank Hwf Htail eq_refl Hstatus) as [final Hrun].
  exists stage,final. split; [exact Hstatus|]. split; [exact Hevidence|]. split; [exact Hrun|].
  split; [eapply selected_drain_final_done; exact Hrun|].
  split; [eapply selected_drain_round_count; exact Hrun|].
  split; [eapply selected_drain_issue_history; exact Hrun|exact Hrank].
Qed.
Theorem selected_prefix_completes_computed resources h :
  observed_wf h -> observed_tail_pending h -> observed_retired h < observed_issued h ->
  exists final,
    selected_drain resources (observed_retired h) h
      (selected_rank (selected_status_at h (observed_retired h))) final /\
    selected_status_at final (observed_retired h) = SelectedDone /\
    observed_round final = observed_round h + selected_rank (selected_status_at h (observed_retired h)) /\
    selected_rank (selected_status_at h (observed_retired h)) <= 4.
Proof.
  intros Hwf Htail Hlive.
  destruct (selected_prefix_completes resources h Hwf Htail Hlive)
    as [stage [final [Hstatus [_ [Hrun [Hdone [Hround [_ Hrank]]]]]]]].
  exists final. rewrite Hstatus. simpl. auto.
Qed.

(* The same derived phase starts the existing metadata driver. Its target and
   service projections remain subject to the arbitrary accepted stage update;
   no instruction-result value is fabricated by the scheduling proof. *)
Theorem selected_prefix_metadata_driver {Snapshot History : Type}
    resources h (advance_metadata : control_stage -> nat -> History -> nat * History)
    (currentCache snapshot : Snapshot) target history :
  observed_wf h -> observed_tail_pending h -> observed_retired h < observed_issued h ->
  exists stage finalPrefix finalTarget finalHistory,
    selected_status_at h (observed_retired h) = SelectedPending stage /\
    selected_drain resources (observed_retired h) h (control_stage_rank stage) finalPrefix /\
    control_driver advance_metadata currentCache (observed_retired h)
      [ControlPending stage (observed_retired h) snapshot target history]
      (control_stage_rank stage)
      [ControlDone (observed_retired h) snapshot finalTarget finalHistory].
Proof.
  intros Hwf Htail Hlive.
  destruct (selected_prefix_completes resources h Hwf Htail Hlive)
    as [stage [final [Hstatus [_ [Hrun _]]]]].
  destruct (control_pending_context_completes advance_metadata currentCache
    (observed_retired h) [] [] stage snapshot target history (Forall_nil _) (Forall_nil _))
    as [finalTarget [finalHistory Hdriver]].
  exists stage,final,finalTarget,finalHistory. auto.
Qed.

Print Assumptions selected_update_before_isolate.
Print Assumptions selected_step_progress.
Print Assumptions selected_no_younger_retirement.
Print Assumptions selected_prefix_completes.
Print Assumptions selected_prefix_completes_computed.
Print Assumptions selected_prefix_metadata_driver.
