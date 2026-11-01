(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.

   Arrival-only ownership for unfinished LR requests.  The partition retains
   stable request identifiers and never reads a departure time.  An owner is
   the identifier of the first request of its computed virtual busy period.
   Annotating a prefix and then extending it leaves every previous annotation
   unchanged.  The bridge to LRHistory is proved for EVERY assignment to that
   older representation's finishing-time field: that field is not a premise
   establishing completion here.

   This is the computed virtual partition.  Its correspondence with the
   paper's maximal-interval definition remains a separate proof obligation. *)
From Stdlib Require Import QArith Qminmax Lqa Lists.List Bool Arith.
From WcetProof Require Import LRService LRCompletion LRHistory LRPendingEvents.
Import ListNotations.
Local Open Scope Q_scope.

Record lr_pending_period := LRPendingPeriod {
  lr_pending_first : lr_pending_request;
  lr_pending_rest : list lr_pending_request
}.

Definition lr_pending_period_requests period :=
  lr_pending_first period :: lr_pending_rest period.
Definition lr_pending_period_owner period := lr_pending_id (lr_pending_first period).
Definition lr_pending_period_block period : lr_busy_block :=
  {| lr_busy_base := lr_pending_arrival (lr_pending_first period);
     lr_busy_work := lr_event_work (lr_pending_period_requests period) |}.
Definition lr_pending_period_start request := LRPendingPeriod request [].
Definition lr_pending_period_add period request :=
  LRPendingPeriod (lr_pending_first period) (lr_pending_rest period ++ [request]).
Definition lr_pending_period_continues rho period request :=
  Qle_bool (lr_pending_arrival request)
    (lr_busy_end rho (lr_pending_period_block period)).

Record lr_pending_partition_state := LRPendingPartitionState {
  lr_pending_closed : list lr_pending_period;
  lr_pending_current : option lr_pending_period
}.

Definition lr_pending_periods state := lr_pending_closed state ++
  match lr_pending_current state with None => [] | Some period => [period] end.
Definition lr_pending_partition_empty := LRPendingPartitionState [] None.

Definition lr_pending_partition_step rho state request :=
  match lr_pending_current state with
  | None => LRPendingPartitionState (lr_pending_closed state)
      (Some (lr_pending_period_start request))
  | Some period =>
      if lr_pending_period_continues rho period request
      then LRPendingPartitionState (lr_pending_closed state)
        (Some (lr_pending_period_add period request))
      else LRPendingPartitionState (lr_pending_closed state ++ [period])
        (Some (lr_pending_period_start request))
  end.

Fixpoint lr_pending_partition_fold rho requests state :=
  match requests with
  | [] => state
  | request :: rest => lr_pending_partition_fold rho rest
      (lr_pending_partition_step rho state request)
  end.

Definition lr_pending_partition rho requests :=
  lr_pending_periods (lr_pending_partition_fold rho requests lr_pending_partition_empty).

Definition lr_pending_history_image (finish : lr_pending_request -> Q) request :=
  LRHistoryRequest (lr_pending_arrival request) (lr_pending_size request) (finish request).
Definition lr_pending_period_image finish period :=
  LRHistoryPeriod (lr_pending_arrival (lr_pending_first period))
    (map (lr_pending_history_image finish) (lr_pending_period_requests period)).
Definition lr_pending_state_image finish state :=
  LRHistoryPartitionState (map (lr_pending_period_image finish) (lr_pending_closed state))
    (option_map (lr_pending_period_image finish) (lr_pending_current state)).

Lemma lr_pending_history_work_image finish requests :
  lr_history_work (map (lr_pending_history_image finish) requests) = lr_event_work requests.
Proof. induction requests; simpl; [reflexivity|rewrite IHrequests; reflexivity]. Qed.

Lemma lr_pending_period_block_image finish period :
  lr_period_block (lr_pending_period_image finish period) = lr_pending_period_block period.
Proof.
  unfold lr_period_block, lr_pending_period_image, lr_pending_period_block; simpl.
  rewrite lr_pending_history_work_image. reflexivity.
Qed.

Lemma lr_pending_start_image finish request :
  lr_pending_period_image finish (lr_pending_period_start request) =
    lr_period_start (lr_pending_history_image finish request).
Proof. reflexivity. Qed.

Lemma lr_pending_add_image finish period request :
  lr_pending_period_image finish (lr_pending_period_add period request) =
    lr_period_add (lr_pending_period_image finish period)
      (lr_pending_history_image finish request).
Proof.
  unfold lr_pending_period_image, lr_pending_period_add, lr_pending_period_requests,
    lr_period_add; simpl. rewrite map_app; reflexivity.
Qed.

Lemma lr_pending_continue_image finish rho period request :
  lr_period_continues rho (lr_pending_period_image finish period)
    (lr_pending_history_image finish request) = lr_pending_period_continues rho period request.
Proof.
  unfold lr_period_continues, lr_pending_period_continues.
  rewrite lr_pending_period_block_image. reflexivity.
Qed.

Theorem lr_pending_step_image finish rho state request :
  lr_pending_state_image finish (lr_pending_partition_step rho state request) =
    lr_history_step rho (lr_pending_state_image finish state)
      (lr_pending_history_image finish request).
Proof.
  destruct state as [closed [period|]];
    unfold lr_pending_state_image, lr_pending_partition_step, lr_history_step; simpl.
  - rewrite lr_pending_continue_image.
    destruct (lr_pending_period_continues rho period request);
      unfold lr_pending_state_image; simpl.
    + rewrite lr_pending_add_image. reflexivity.
    + rewrite map_app, lr_pending_start_image. reflexivity.
  - unfold lr_pending_state_image; simpl. rewrite lr_pending_start_image. reflexivity.
Qed.

Theorem lr_pending_fold_image finish rho requests state :
  lr_pending_state_image finish (lr_pending_partition_fold rho requests state) =
    lr_history_fold rho (map (lr_pending_history_image finish) requests)
      (lr_pending_state_image finish state).
Proof.
  revert state. induction requests; intros state; simpl; [reflexivity|].
  rewrite IHrequests, lr_pending_step_image. reflexivity.
Qed.

Lemma lr_pending_periods_image finish state :
  map (lr_pending_period_image finish) (lr_pending_periods state) =
    lr_state_periods (lr_pending_state_image finish state).
Proof.
  destruct state as [closed [period|]];
    unfold lr_pending_periods, lr_pending_state_image, lr_state_periods; simpl;
    rewrite map_app; reflexivity.
Qed.

(* This quantification over arbitrary [finish] is the finish-independence
   theorem.  The projection is a structural adapter, never a completed trace. *)
Theorem lr_pending_partition_history_image finish rho requests :
  map (lr_pending_period_image finish) (lr_pending_partition rho requests) =
    lr_history_partition rho (map (lr_pending_history_image finish) requests).
Proof.
  unfold lr_pending_partition, lr_history_partition.
  rewrite lr_pending_periods_image, lr_pending_fold_image. reflexivity.
Qed.

Lemma lr_pending_partition_fold_app rho first second state :
  lr_pending_partition_fold rho (first ++ second) state =
    lr_pending_partition_fold rho second (lr_pending_partition_fold rho first state).
Proof. revert state; induction first; intros; simpl; [reflexivity|apply IHfirst]. Qed.

Definition lr_pending_period_extends first second :=
  lr_pending_first first = lr_pending_first second /\
  exists later, lr_pending_rest second = lr_pending_rest first ++ later.

Lemma lr_pending_period_extends_refl period : lr_pending_period_extends period period.
Proof. split; [reflexivity|exists []; rewrite app_nil_r; reflexivity]. Qed.

Lemma lr_pending_period_extends_trans first middle last :
  lr_pending_period_extends first middle -> lr_pending_period_extends middle last ->
  lr_pending_period_extends first last.
Proof.
  intros [Hfirst [later Hlater]] [Hmiddle [lastLater Hlast]].
  split; [congruence|]. exists (later ++ lastLater).
  rewrite Hlast, Hlater, app_assoc. reflexivity.
Qed.

Lemma lr_pending_period_extension_keeps_owner first second :
  lr_pending_period_extends first second ->
  lr_pending_period_owner first = lr_pending_period_owner second /\
  lr_busy_base (lr_pending_period_block first) = lr_busy_base (lr_pending_period_block second).
Proof. intros [Hfirst _]. unfold lr_pending_period_owner, lr_pending_period_block; simpl.
  rewrite Hfirst; auto. Qed.

Theorem lr_pending_step_preserves_owner rho state request period :
  In period (lr_pending_periods state) ->
  exists extended, In extended (lr_pending_periods (lr_pending_partition_step rho state request)) /\
    lr_pending_period_extends period extended.
Proof.
  destruct state as [closed [active|]];
    unfold lr_pending_partition_step, lr_pending_periods; simpl.
  - intros Hin. apply in_app_iff in Hin as [Hclosed|Hactive].
    + exists period. split; [|apply lr_pending_period_extends_refl].
      destruct (lr_pending_period_continues rho active request); simpl;
        apply in_or_app; left; [exact Hclosed|apply in_or_app; left; exact Hclosed].
    + destruct Hactive as [<-|[]].
      destruct (lr_pending_period_continues rho active request).
      * exists (lr_pending_period_add active request). split.
        -- apply in_or_app; right; simpl; auto.
        -- split; [reflexivity|exists [request]; reflexivity].
      * exists active. split; [|apply lr_pending_period_extends_refl].
        apply in_or_app; left. apply in_or_app; right; simpl; auto.
  - rewrite app_nil_r. intros Hin. exists period.
    split; [apply in_or_app; left; exact Hin|apply lr_pending_period_extends_refl].
Qed.

Theorem lr_pending_fold_preserves_owner rho requests state period :
  In period (lr_pending_periods state) ->
  exists extended, In extended (lr_pending_periods (lr_pending_partition_fold rho requests state)) /\
    lr_pending_period_extends period extended.
Proof.
  revert state period. induction requests as [|request rest IH]; intros state period Hin; simpl.
  - exists period; split; [exact Hin|apply lr_pending_period_extends_refl].
  - destruct (lr_pending_step_preserves_owner rho state request period Hin)
      as [middle [Hmiddle Hextends]].
    destruct (IH _ middle Hmiddle) as [last [Hlast HlastExtends]].
    exists last; split; [exact Hlast|eapply lr_pending_period_extends_trans; eauto].
Qed.

Lemma lr_pending_step_current rho state request :
  exists period before,
    lr_pending_current (lr_pending_partition_step rho state request) = Some period /\
    lr_pending_period_requests period = before ++ [request] /\
    In period (lr_pending_periods (lr_pending_partition_step rho state request)).
Proof.
  destruct state as [closed [active|]]; unfold lr_pending_partition_step; simpl.
  - destruct (lr_pending_period_continues rho active request).
    + exists (lr_pending_period_add active request), (lr_pending_period_requests active).
      split; [reflexivity|split; [reflexivity|]].
      unfold lr_pending_periods; simpl. apply in_or_app; right; simpl; auto.
    + exists (lr_pending_period_start request), [].
      split; [reflexivity|split; [reflexivity|]].
      unfold lr_pending_periods; simpl. apply in_or_app; right; simpl; auto.
  - exists (lr_pending_period_start request), [].
    split; [reflexivity|split; [reflexivity|]].
    unfold lr_pending_periods; simpl. apply in_or_app; right; simpl; auto.
Qed.

Theorem lr_pending_request_owner_stable rho before request after :
  exists prefix whole earlier later,
    lr_pending_current (lr_pending_partition_step rho
      (lr_pending_partition_fold rho before lr_pending_partition_empty) request) = Some prefix /\
    lr_pending_period_requests prefix = earlier ++ [request] /\
    In whole (lr_pending_partition rho (before ++ request :: after)) /\
    lr_pending_period_owner prefix = lr_pending_period_owner whole /\
    lr_busy_base (lr_pending_period_block prefix) = lr_busy_base (lr_pending_period_block whole) /\
    lr_pending_period_requests whole = earlier ++ request :: later.
Proof.
  destruct (lr_pending_step_current rho
    (lr_pending_partition_fold rho before lr_pending_partition_empty) request)
    as [prefix [earlier [Hcurrent [Hrequests Hin]]]].
  destruct (lr_pending_fold_preserves_owner rho after _ prefix Hin)
    as [whole [Hwhole Hextends]].
  destruct (lr_pending_period_extension_keeps_owner prefix whole Hextends) as [Howner Hbase].
  destruct Hextends as [Hfirst [later Hlater]].
  exists prefix, whole, earlier, later. repeat split; try assumption.
  - unfold lr_pending_partition. rewrite lr_pending_partition_fold_app; simpl; exact Hwhole.
  - unfold lr_pending_period_requests in *. rewrite <- Hfirst, Hlater.
    change ((lr_pending_first prefix :: lr_pending_rest prefix) ++ later = earlier ++ request :: later).
    rewrite Hrequests, <- app_assoc. reflexivity.
Qed.

Definition lr_pending_assign_owner owner request :=
  LRPendingRequest (lr_pending_id request) owner (lr_pending_arrival request) (lr_pending_size request).

Definition lr_pending_step_owner rho state request :=
  match lr_pending_current (lr_pending_partition_step rho state request) with
  | Some period => lr_pending_period_owner period
  | None => lr_pending_id request
  end.

Definition lr_pending_step_block rho state request :=
  match lr_pending_current (lr_pending_partition_step rho state request) with
  | Some period => lr_pending_period_block period
  | None => {| lr_busy_base := lr_pending_arrival request; lr_busy_work := lr_pending_size request |}
  end.

Fixpoint lr_pending_annotate rho requests state : list lr_pending_request :=
  match requests with
  | [] => []
  | request :: rest =>
      lr_pending_assign_owner (lr_pending_step_owner rho state request) request ::
      lr_pending_annotate rho rest (lr_pending_partition_step rho state request)
  end.

Definition lr_pending_catalogue rho requests :=
  lr_pending_annotate rho requests lr_pending_partition_empty.

Definition lr_pending_state_requests state :=
  concat (map lr_pending_period_requests (lr_pending_periods state)).

Lemma lr_pending_step_requests rho state request :
  lr_pending_state_requests (lr_pending_partition_step rho state request) =
    lr_pending_state_requests state ++ [request].
Proof.
  destruct state as [closed [active|]];
    unfold lr_pending_state_requests, lr_pending_partition_step, lr_pending_periods; simpl.
  - destruct (lr_pending_period_continues rho active request); simpl;
      rewrite !map_app, !concat_app; simpl;
      unfold lr_pending_period_requests, lr_pending_period_start, lr_pending_period_add; simpl;
      rewrite !app_nil_r, <- ?app_assoc; reflexivity.
  - rewrite !map_app, !concat_app; simpl; rewrite !app_nil_r; reflexivity.
Qed.

Lemma lr_pending_fold_requests rho requests state :
  lr_pending_state_requests (lr_pending_partition_fold rho requests state) =
    lr_pending_state_requests state ++ requests.
Proof.
  revert state. induction requests; intros; simpl; [rewrite app_nil_r; reflexivity|].
  rewrite IHrequests, lr_pending_step_requests, <- app_assoc; reflexivity.
Qed.

Theorem lr_pending_partition_exact rho requests :
  concat (map lr_pending_period_requests (lr_pending_partition rho requests)) = requests.
Proof.
  change (lr_pending_state_requests
    (lr_pending_partition_fold rho requests lr_pending_partition_empty) = requests).
  rewrite lr_pending_fold_requests; reflexivity.
Qed.

Definition lr_pending_period_catalogue period :=
  map (lr_pending_assign_owner (lr_pending_period_owner period))
    (lr_pending_period_requests period).
Definition lr_pending_state_catalogue state :=
  concat (map lr_pending_period_catalogue (lr_pending_periods state)).

Lemma lr_pending_step_catalogue rho state request :
  lr_pending_state_catalogue (lr_pending_partition_step rho state request) =
    lr_pending_state_catalogue state ++
      [lr_pending_assign_owner (lr_pending_step_owner rho state request) request].
Proof.
  destruct state as [closed [active|]];
    unfold lr_pending_state_catalogue, lr_pending_step_owner,
      lr_pending_partition_step, lr_pending_periods; simpl.
  - destruct (lr_pending_period_continues rho active request); simpl;
      rewrite !map_app, !concat_app; simpl;
      unfold lr_pending_period_catalogue, lr_pending_period_owner,
        lr_pending_period_requests, lr_pending_period_start, lr_pending_period_add; simpl;
      rewrite ?map_app, !app_nil_r, <- ?app_assoc; reflexivity.
  - rewrite !map_app, !concat_app; simpl; rewrite !app_nil_r; reflexivity.
Qed.

Theorem lr_pending_fold_catalogue rho requests state :
  lr_pending_state_catalogue (lr_pending_partition_fold rho requests state) =
    lr_pending_state_catalogue state ++ lr_pending_annotate rho requests state.
Proof.
  revert state. induction requests; intros; simpl; [rewrite app_nil_r; reflexivity|].
  rewrite IHrequests, lr_pending_step_catalogue, <- app_assoc; reflexivity.
Qed.

Theorem lr_pending_catalogue_partition rho requests :
  lr_pending_catalogue rho requests =
    concat (map lr_pending_period_catalogue (lr_pending_partition rho requests)).
Proof.
  change (lr_pending_catalogue rho requests = lr_pending_state_catalogue
    (lr_pending_partition_fold rho requests lr_pending_partition_empty)).
  rewrite lr_pending_fold_catalogue; reflexivity.
Qed.

Theorem lr_pending_annotate_app rho before after state :
  lr_pending_annotate rho (before ++ after) state =
    lr_pending_annotate rho before state ++
    lr_pending_annotate rho after (lr_pending_partition_fold rho before state).
Proof. revert state; induction before; intros; simpl; [reflexivity|rewrite IHbefore; reflexivity]. Qed.

Theorem lr_pending_catalogue_extension rho before after :
  exists later, lr_pending_catalogue rho (before ++ after) = lr_pending_catalogue rho before ++ later.
Proof.
  unfold lr_pending_catalogue. rewrite lr_pending_annotate_app.
  eexists; reflexivity.
Qed.

Lemma lr_pending_annotation_ids rho requests state :
  map lr_pending_id (lr_pending_annotate rho requests state) = map lr_pending_id requests.
Proof. revert state; induction requests; intros; simpl; [reflexivity|rewrite IHrequests; reflexivity]. Qed.

Theorem lr_pending_catalogue_stable_ids rho requests :
  lr_event_stable_ids requests -> lr_event_stable_ids (lr_pending_catalogue rho requests).
Proof. unfold lr_event_stable_ids, lr_pending_catalogue. rewrite lr_pending_annotation_ids; auto. Qed.

Lemma lr_pending_annotation_sizes rho requests state :
  map lr_pending_size (lr_pending_annotate rho requests state) = map lr_pending_size requests.
Proof. revert state; induction requests; intros; simpl; [reflexivity|rewrite IHrequests; reflexivity]. Qed.

Theorem lr_pending_annotation_positive rho requests state :
  lr_event_positive requests -> lr_event_positive (lr_pending_annotate rho requests state).
Proof.
  intros Hpositive. revert state. induction Hpositive; intros; simpl; constructor; simpl; auto.
  apply IHHpositive.
Qed.

(* The owner used in the executable event catalogue is the owner of the
   current computed period at issue time, and the same owner survives every
   later extension of the arrival history. *)
Theorem lr_pending_catalogue_request_owner rho before request after :
  exists prefix whole earlier later,
    In (lr_pending_assign_owner (lr_pending_period_owner prefix) request)
      (lr_pending_catalogue rho (before ++ request :: after)) /\
    lr_pending_period_requests prefix = earlier ++ [request] /\
    In whole (lr_pending_partition rho (before ++ request :: after)) /\
    lr_pending_period_owner prefix = lr_pending_period_owner whole /\
    lr_pending_period_requests whole = earlier ++ request :: later.
Proof.
  destruct (lr_pending_request_owner_stable rho before request after)
    as [prefix [whole [earlier [later [Hcurrent [Hrequests [Hin [Howner [Hbase Hwhole]]]]]]]]].
  exists prefix, whole, earlier, later. repeat split; try assumption.
  unfold lr_pending_catalogue. rewrite lr_pending_annotate_app; simpl.
  apply in_or_app; right. unfold lr_pending_step_owner. rewrite Hcurrent. simpl; auto.
Qed.

Lemma lr_pending_catalogue_owner_positive rho requests owner :
  lr_event_positive requests ->
  lr_event_positive (lr_event_owner_requests owner (lr_pending_catalogue rho requests)).
Proof.
  intros Hpositive.
  pose proof (lr_pending_annotation_positive rho requests lr_pending_partition_empty Hpositive) as Hcatalogue.
  unfold lr_event_positive in *. apply Forall_forall. intros request Hin.
  apply Forall_forall with (x := request) in Hcatalogue; [exact Hcatalogue|].
  exact (proj1 (lr_event_owner_member owner (lr_pending_catalogue rho requests) request Hin)).
Qed.

(* Here the owner is computed from the arrival prefix.  The supplied split
   is checked against the computed catalogue and identifies the required
   prefix work.  FIFO and pending service remain semantic premises. *)
Theorem lr_pending_computed_owner_completion theta rho before request after
    ownerBefore ownerAfter trace :
  let owner := lr_pending_step_owner rho
    (lr_pending_partition_fold rho before lr_pending_partition_empty) request in
  let selected := lr_pending_assign_owner owner request in
  let catalogue := lr_pending_catalogue rho (before ++ request :: after) in
  let base := lr_busy_base (lr_pending_step_block rho
    (lr_pending_partition_fold rho before lr_pending_partition_empty) request) in
  0 <= theta -> 0 < rho ->
  lr_event_positive (before ++ request :: after) ->
  lr_event_owner_requests owner catalogue = ownerBefore ++ selected :: ownerAfter ->
  lr_event_fifo (lr_event_owner_requests owner catalogue) trace ->
  lr_pending_service theta rho
    {| lr_busy_base := base; lr_busy_work := lr_event_work (ownerBefore ++ [selected]) |}
    (lr_event_owner_service owner catalogue trace) ->
  lr_event_completed_by trace request
    (lr_busy_deadline theta rho
      {| lr_busy_base := base; lr_busy_work := lr_event_work (ownerBefore ++ [selected]) |}).
Proof.
  cbv zeta. intros Htheta Hrate Hpositive Hsplit Hfifo Hservice.
  pose proof (lr_event_pending_deadline_completion theta rho _ _ ownerBefore _ ownerAfter
    trace _ Htheta Hrate Hsplit
    (lr_pending_catalogue_owner_positive rho _ _ Hpositive) Hfifo Hservice) as Hcomplete.
  exact Hcomplete.
Qed.

Print Assumptions lr_pending_partition_history_image.
Print Assumptions lr_pending_request_owner_stable.
Print Assumptions lr_pending_catalogue_extension.
Print Assumptions lr_pending_catalogue_stable_ids.
Print Assumptions lr_pending_catalogue_request_owner.
Print Assumptions lr_pending_computed_owner_completion.
