(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Ordered finite blocking schedules compose the coherent-history LR adapter.
   Each immutable request has a natural number of preceding idle rounds.  Its
   arrival equals the preceding post-clock plus that gap.  This is operational
   scheduling information, not a timing inequality or assumed LR recurrence.

   The same complete request history supplies every busy-period service and
   FIFO premise.  Canonical boundaries retain the computed virtual prefix;
   rational observation equivalence transports between representations.
   The proof composes collecting-domain transformers from the initial (0,0).
   Histories contain existing finishes: neither termination of an infinite
   machine execution nor correspondence to pipeline events is asserted here. *)
From Stdlib Require Import QArith Qminmax List Lqa ZArith.
From WcetProof Require Import LRArithmetic LRService LRHistory LRSemantics
  LRStateDomain LRAbstraction LRHistoryEmbedding.
Import ListNotations.
Local Open Scope Q_scope.

Record lr_scheduled_request := LRScheduledRequest {
  lr_scheduled_idle_gap : nat;
  lr_scheduled_request_value : lr_history_request
}.
Definition lr_scheduled_requests (schedule : list lr_scheduled_request) :=
  map lr_scheduled_request_value schedule.
Fixpoint lr_scheduled_events (schedule : list lr_scheduled_request) :=
  match schedule with
  | [] => []
  | item :: rest => repeat LRServiceIdle (lr_scheduled_idle_gap item) ++
      LRServiceRequest (lr_request_size (lr_scheduled_request_value item)) ::
      lr_scheduled_events rest
  end.
Fixpoint lr_idle_clock gap clock : Q :=
  match gap with O => clock | S rest => lr_idle_clock rest (clock + 1) end.
Definition lr_request_post_clock request :=
  Qmax (lr_request_arrival request + 1) (lr_request_finish request).
Fixpoint lr_scheduled_aligned clock (schedule : list lr_scheduled_request) : Prop :=
  match schedule with
  | [] => True
  | item :: rest =>
      lr_request_arrival (lr_scheduled_request_value item) ==
        lr_idle_clock (lr_scheduled_idle_gap item) clock /\
      lr_scheduled_aligned (lr_request_post_clock (lr_scheduled_request_value item)) rest
  end.
Fixpoint lr_scheduled_final_clock clock (schedule : list lr_scheduled_request) : Q :=
  match schedule with
  | [] => clock
  | item :: rest =>
      lr_scheduled_final_clock (lr_request_post_clock (lr_scheduled_request_value item)) rest
  end.
Definition lr_history_boundary theta rho requests clock : lr_service_state :=
  {| lr_service_clock := clock;
     lr_service_block := lr_history_active_block theta
       (lr_history_fold rho requests lr_history_empty) |}.

Lemma lr_idle_clock_add gap clock :
  lr_idle_clock gap clock == clock + inject_Z (Z.of_nat gap).
Proof.
  revert clock. induction gap; intros clock; [simpl; ring|].
  change (lr_idle_clock gap (clock + 1) == clock + inject_Z (Z.of_nat (S gap))).
  rewrite IHgap, Nat2Z.inj_succ. unfold Z.succ. rewrite inject_Z_plus. ring.
Qed.
Lemma lr_idle_clock_nonnegative gap clock :
  0 <= clock -> 0 <= lr_idle_clock gap clock.
Proof. revert clock. induction gap; intros clock Hclock; simpl; [exact Hclock|apply IHgap; lra]. Qed.

Lemma lr_scheduled_idle_run theta rho gap clock block :
  lr_service_run theta rho (repeat LRServiceIdle gap)
    {| lr_service_clock := clock; lr_service_block := block |}
    {| lr_service_clock := lr_idle_clock gap clock; lr_service_block := block |}.
Proof.
  revert clock. induction gap; intros clock; simpl; [constructor|].
  econstructor; [constructor|apply IHgap].
Qed.
Lemma lr_scheduled_abstract_run_app theta rho first last abstract :
  lr_abstract_run theta rho (first ++ last) abstract =
    lr_abstract_run theta rho last (lr_abstract_run theta rho first abstract).
Proof. revert abstract. induction first; intros abstract; simpl; [reflexivity|apply IHfirst]. Qed.

Lemma lr_embedding_observation_transport theta rho abstract source target :
  lr_service_clock source == lr_service_clock target ->
  lr_service_envelope theta rho source == lr_service_envelope theta rho target ->
  lr_embedding_gamma theta rho abstract source -> lr_embedding_gamma theta rho abstract target.
Proof.
  intros Hclock Henvelope Hmember. apply lr_embedding_gamma_member in Hmember.
  apply lr_embedding_gamma_member.
  eapply lr_pair_closed; [|exact Hmember]. unfold lr_pair_le, lr_service_observation; simpl.
  split; lra.
Qed.
Lemma lr_history_boundary_envelope theta rho requests clock :
  lr_service_envelope theta rho (lr_history_boundary theta rho requests clock) ==
    lr_history_envelope theta rho requests.
Proof.
  unfold lr_service_envelope, lr_history_boundary, lr_history_envelope; simpl.
  apply lr_history_active_envelope.
Qed.

(* Fixed full-history assumptions are reused at every request; the suffix
   recursion never replaces them by a new or independently supplied history. *)
Theorem lr_scheduled_embedding_from_boundary theta rho full schedule :
  0 <= theta -> 0 < rho ->
  lr_history_positive full -> lr_history_fifo full ->
  (forall p, In p (lr_history_partition rho full) -> lr_period_service theta rho p) ->
  forall before clock abstract,
    full = before ++ lr_scheduled_requests schedule ->
    0 <= clock -> lr_scheduled_aligned clock schedule ->
    lr_embedding_gamma theta rho abstract (lr_history_boundary theta rho before clock) ->
    lr_embedding_gamma theta rho
      (lr_abstract_run theta rho (lr_scheduled_events schedule) abstract)
      (lr_history_boundary theta rho full (lr_scheduled_final_clock clock schedule)).
Proof.
  intros Htheta Hrate Hpositive Hfifo Hserver.
  induction schedule as [|[gap request] rest IH]; intros before clock abstract Hfull Hclock Haligned Hmember.
  - simpl in Hfull. rewrite app_nil_r in Hfull. subst full. exact Hmember.
  - simpl in Haligned. destruct Haligned as [Harrival Hrest].
    assert (HarrivalNonnegative : 0 <= lr_request_arrival request).
    { pose proof (lr_idle_clock_nonnegative gap clock Hclock). lra. }
    pose proof (lr_scheduled_idle_run theta rho gap clock
      (lr_service_block (lr_history_boundary theta rho before clock))) as Hidle.
    assert (HidleMember : lr_embedding_gamma theta rho
      (lr_abstract_run theta rho (repeat LRServiceIdle gap) abstract)
      {| lr_service_clock := lr_idle_clock gap clock;
         lr_service_block := lr_service_block (lr_history_boundary theta rho before clock) |}).
    { eapply lr_embedding_run_sound; eauto. }
    assert (HrequestMember : lr_embedding_gamma theta rho
      (lr_abstract_run theta rho (repeat LRServiceIdle gap) abstract)
      (lr_history_request_before theta rho before request)).
    { eapply lr_embedding_observation_transport; [| |exact HidleMember].
      - simpl. symmetry. exact Harrival.
      - reflexivity. }
    assert (HrequestStep : lr_service_step theta rho
      (LRServiceRequest (lr_request_size request))
      (lr_history_request_before theta rho before request)
      (lr_history_request_after theta rho before request)).
    { eapply lr_history_request_service_step with (requests:=full)
        (after:=lr_scheduled_requests rest); eauto. }
    pose proof (lr_embedding_step_sound theta rho
      (LRServiceRequest (lr_request_size request)) _ _ _
      Htheta Hrate HrequestMember HrequestStep) as HafterMember.
    assert (HboundaryMember : lr_embedding_gamma theta rho
      (lr_abstract_event theta rho (LRServiceRequest (lr_request_size request))
        (lr_abstract_run theta rho (repeat LRServiceIdle gap) abstract))
      (lr_history_boundary theta rho (before ++ [request]) (lr_request_post_clock request))).
    { eapply lr_embedding_observation_transport; [| |exact HafterMember].
      - reflexivity.
      - rewrite lr_history_request_after_envelope by assumption.
        symmetry. apply lr_history_boundary_envelope. }
    simpl. rewrite lr_scheduled_abstract_run_app. simpl.
    eapply IH with (before:=before ++ [request]); [| |exact Hrest|exact HboundaryMember].
    + rewrite Hfull. unfold lr_scheduled_requests; simpl. rewrite <- app_assoc; reflexivity.
    + unfold lr_request_post_clock. pose proof (Q.le_max_l
        (lr_request_arrival request + 1) (lr_request_finish request)). lra.
Qed.

Theorem lr_scheduled_embedding_initial theta rho schedule :
  0 <= theta -> 0 < rho ->
  lr_history_positive (lr_scheduled_requests schedule) ->
  lr_history_fifo (lr_scheduled_requests schedule) ->
  (forall p, In p (lr_history_partition rho (lr_scheduled_requests schedule)) ->
    lr_period_service theta rho p) ->
  lr_scheduled_aligned 0 schedule ->
  lr_embedding_gamma theta rho
    (lr_abstract_run theta rho (lr_scheduled_events schedule) (lr_pair_principal (0,0)))
    (lr_history_boundary theta rho (lr_scheduled_requests schedule)
      (lr_scheduled_final_clock 0 schedule)).
Proof.
  intros Htheta Hrate Hpositive Hfifo Hserver Haligned.
  eapply lr_scheduled_embedding_from_boundary with (before:=[]) (clock:=0); eauto.
  - apply Qle_refl.
  - change (lr_embedding_gamma theta rho (lr_pair_principal (0,0)) (lr_service_initial theta)).
    apply lr_embedding_initial.
Qed.

Lemma lr_scheduled_abstract_run_monotone theta rho events first second :
  lr_pair_included first second ->
  lr_pair_included (lr_abstract_run theta rho events first)
    (lr_abstract_run theta rho events second).
Proof.
  revert first second. induction events; intros first second Hincluded; simpl.
  - exact Hincluded.
  - apply IHevents, lr_abstract_event_monotone, Hincluded.
Qed.

Theorem lr_scheduled_abstract_principal theta rho events A V :
  0 < rho ->
  lr_pair_included
    (lr_abstract_run theta rho events (lr_pair_principal (A,V)))
    (lr_pair_principal (lr_observation_run theta rho events A V)).
Proof.
  intros Hrate. revert A V. induction events as [|event rest IH]; intros A V; simpl.
  - apply lr_pair_included_refl.
  - eapply lr_pair_included_trans; [|apply IH].
    apply lr_scheduled_abstract_run_monotone.
    intros pair Hmember. apply (proj1 (lr_pair_lift_principal
      (lr_pair_event theta rho event) (A,V)
      (fun p q H => lr_pair_event_monotone theta rho event p q Hrate H) pair)). exact Hmember.
Qed.

(* A final principal summary may conservatively contain the collecting result.
   This is a domain inclusion premise, not a desired actual-clock inequality. *)
Corollary lr_scheduled_principal_bound theta rho schedule A V :
  0 <= theta -> 0 < rho ->
  lr_history_positive (lr_scheduled_requests schedule) ->
  lr_history_fifo (lr_scheduled_requests schedule) ->
  (forall p, In p (lr_history_partition rho (lr_scheduled_requests schedule)) ->
    lr_period_service theta rho p) ->
  lr_scheduled_aligned 0 schedule ->
  lr_pair_included
    (lr_abstract_run theta rho (lr_scheduled_events schedule) (lr_pair_principal (0,0)))
    (lr_pair_principal (A,V)) ->
  lr_scheduled_final_clock 0 schedule <= A /\
  lr_history_envelope theta rho (lr_scheduled_requests schedule) <= V.
Proof.
  intros Htheta Hrate Hpositive Hfifo Hserver Haligned Hincluded.
  pose proof (lr_scheduled_embedding_initial theta rho schedule
    Htheta Hrate Hpositive Hfifo Hserver Haligned) as Hmember.
  apply (lr_embedding_gamma_monotone theta rho _ _ Hincluded) in Hmember.
  apply lr_embedding_gamma_principal in Hmember.
  destruct Hmember as [Hclock Henvelope]. split; [exact Hclock|].
  change (lr_service_envelope theta rho
    (lr_history_boundary theta rho (lr_scheduled_requests schedule)
      (lr_scheduled_final_clock 0 schedule)) <= V) in Henvelope.
  setoid_rewrite lr_history_boundary_envelope in Henvelope. exact Henvelope.
Qed.

(* The deterministic principal calculation supplies its own proved inclusion;
   this final bound needs no supplied inclusion witness.  Collecting states
   remain the semantic domain used by the preceding compositional theorem. *)
Corollary lr_scheduled_computed_bound theta rho schedule :
  0 <= theta -> 0 < rho ->
  lr_history_positive (lr_scheduled_requests schedule) ->
  lr_history_fifo (lr_scheduled_requests schedule) ->
  (forall p, In p (lr_history_partition rho (lr_scheduled_requests schedule)) ->
    lr_period_service theta rho p) ->
  lr_scheduled_aligned 0 schedule ->
  lr_scheduled_final_clock 0 schedule <=
    fst (lr_observation_run theta rho (lr_scheduled_events schedule) 0 0) /\
  lr_history_envelope theta rho (lr_scheduled_requests schedule) <=
    snd (lr_observation_run theta rho (lr_scheduled_events schedule) 0 0).
Proof.
  intros Htheta Hrate Hpositive Hfifo Hserver Haligned.
  eapply lr_scheduled_principal_bound; eauto.
  pose proof (lr_scheduled_abstract_principal theta rho
    (lr_scheduled_events schedule) 0 0 Hrate) as Hincluded.
  destruct (lr_observation_run theta rho (lr_scheduled_events schedule) 0 0).
  exact Hincluded.
Qed.

Print Assumptions lr_scheduled_embedding_from_boundary.
Print Assumptions lr_scheduled_embedding_initial.
Print Assumptions lr_scheduled_principal_bound.
Print Assumptions lr_scheduled_computed_bound.
