(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Concrete LR instances of the independent service interfaces. The semantic
   machine here is only the service fragment: it has no instruction, cache,
   pipeline, CFG or WCET-acceptance claim. Its idle transition demonstrates
   that local progress is not a global termination theorem.

   Pending contexts retain independent traces, the completed history, current
   service state, request identity and size. Requests have no assumed finish.
   Every trace/ownership/service premise of LRRoundHistory remains explicit.
   This module neither implements an arbiter nor derives the pending contract
   from the representation adjunction. *)
From Stdlib Require Import List QArith Qminmax Lqa.
From WcetProof Require Import SemanticInterfaces ServiceInterfaces LRArithmetic
  LRService LRCompletion LRSemantics LRStateDomain LRAbstraction LRPendingEvents
  LRPendingOwnership LRPendingStreams LRDepartureIdentity LRStreamRecurrence LRRoundHistory.
Import ListNotations.
Local Open Scope Q_scope.
Set Implicit Arguments.

Record lr_interface_parameters := LRInterfaceParameters {
  lr_interface_theta : Q;
  lr_interface_rho : Q
}.
Definition lr_interface_admitted parameters :=
  0 <= lr_interface_theta parameters /\ 0 < lr_interface_rho parameters.

Definition lr_semantic_machine : semantic_machine unit lr_interface_parameters lr_service_state lr_service_event :=
  {| semantic_admitted := fun _ => lr_interface_admitted;
     semantic_wf := fun _ _ state => lr_service_work_nonnegative state /\ 0 <= lr_service_clock state;
     semantic_initial := fun _ parameters state => state = lr_service_initial (lr_interface_theta parameters);
     semantic_step := fun _ parameters before event after =>
       lr_service_step (lr_interface_theta parameters) (lr_interface_rho parameters) event before after;
     semantic_terminal := fun _ _ _ => False;
     semantic_clock := lr_service_clock |}.

Theorem lr_semantic_machine_laws : semantic_machine_laws lr_semantic_machine.
Proof.
  constructor; cbn.
  - intros [] parameters state Hadmitted ->. split.
    + apply lr_service_initial_work_nonnegative.
    + apply Qle_refl.
  - intros [] parameters before event after Hadmitted [Hwork Hclock] Hstep. split.
    + eapply lr_service_step_preserves_work; eauto.
    + pose proof (lr_service_step_clock_advances _ _ _ _ _ Hstep); lra.
  - intros [] parameters before event after Hadmitted Hwf Hstep.
    pose proof (lr_service_step_clock_advances _ _ _ _ _ Hstep); lra.
  - intros [] parameters state Hadmitted Hwf Hterminal. contradiction.
Qed.

Theorem lr_semantic_progress_laws :
  semantic_progress_laws lr_semantic_machine (fun _ _ _ => True).
Proof.
  constructor. intros [] parameters state Hadmitted Hwf Hscope. right.
  exists LRServiceIdle, {| lr_service_clock := lr_service_clock state + 1;
    lr_service_block := lr_service_block state |}. constructor.
Qed.

Definition lr_service_embedding :
    service_embedding lr_interface_parameters lr_service_state lr_service_event lr_pair_domain :=
  {| service_model_admitted := lr_interface_admitted;
     service_transition := fun parameters =>
       lr_service_step (lr_interface_theta parameters) (lr_interface_rho parameters);
     service_initial_state := fun parameters => lr_service_initial (lr_interface_theta parameters);
     service_initial_abstract := fun _ => lr_pair_principal (0,0);
     service_order := lr_pair_included;
     service_alpha := fun parameters => lr_embedding_alpha (lr_interface_theta parameters) (lr_interface_rho parameters);
     service_gamma := fun parameters => lr_embedding_gamma (lr_interface_theta parameters) (lr_interface_rho parameters);
     service_transformer := fun parameters =>
       lr_abstract_event (lr_interface_theta parameters) (lr_interface_rho parameters) |}.

Theorem lr_service_embedding_laws : service_embedding_laws lr_service_embedding.
Proof.
  constructor; cbn.
  - apply lr_pair_included_refl.
  - exact lr_pair_included_trans.
  - intros parameters states abstract. apply lr_embedding_adjunction.
  - intros parameters Hadmitted. apply lr_embedding_initial.
  - intros parameters event abstract before after [Htheta Hrate] Hgamma Hstep.
    eapply lr_embedding_step_sound; eauto.
Qed.

Theorem lr_interface_best_abstraction parameters states abstract :
  (forall state, states state -> service_gamma lr_service_embedding parameters abstract state) ->
  service_order lr_service_embedding (service_alpha lr_service_embedding parameters states) abstract.
Proof. apply (service_best_abstraction lr_service_embedding_laws). Qed.

Theorem lr_interface_transformer_sound parameters event abstract :
  lr_interface_admitted parameters ->
  service_order lr_service_embedding
    (service_alpha lr_service_embedding parameters (fun after => exists before,
      service_gamma lr_service_embedding parameters abstract before /\
      service_transition lr_service_embedding parameters event before after))
    (service_transformer lr_service_embedding parameters event abstract).
Proof. apply (service_transformer_containment lr_service_embedding_laws). Qed.

Record lr_interface_pending_context := LRInterfacePendingContext {
  lr_context_parameters : lr_interface_parameters;
  lr_context_arrivals : lr_arrival_trace;
  lr_context_departures : lr_departure_trace;
  lr_context_history : list lr_pending_request;
  lr_context_state : lr_service_state;
  lr_context_next_id : nat;
  lr_context_size : Q
}.
Definition lr_context_request context :=
  lr_round_request (lr_context_next_id context) (lr_context_size context) (lr_context_state context).
Definition lr_context_deadline context :=
  lr_finish (lr_interface_theta (lr_context_parameters context))
    (lr_interface_rho (lr_context_parameters context))
    (lr_service_clock (lr_context_state context))
    (lr_pending_prefix_envelope (lr_interface_theta (lr_context_parameters context))
      (lr_interface_rho (lr_context_parameters context)) (lr_context_history context))
    (lr_context_size context).
Definition lr_context_after context departure :=
  lr_round_after (lr_interface_rho (lr_context_parameters context))
    (lr_context_state context) (lr_context_request context) departure.

Record lr_context_contract context : Prop := {
  lr_context_parameters_valid : lr_interface_admitted (lr_context_parameters context);
  lr_context_history_matches :
    lr_round_history_matches (lr_interface_theta (lr_context_parameters context))
      (lr_interface_rho (lr_context_parameters context)) (lr_context_history context) (lr_context_state context);
  lr_context_arrivals_coherent : lr_arrival_prefix_coherent (lr_context_arrivals context);
  lr_context_positive : lr_stream_positive (lr_context_arrivals context);
  lr_context_stable_ids : lr_stream_stable_ids (lr_context_arrivals context);
  lr_context_fifo : lr_stream_fifo (lr_interface_rho (lr_context_parameters context))
    (lr_context_arrivals context) (lr_context_departures context);
  lr_context_selected : lr_stream_selection (lr_context_arrivals context)
    (lr_context_history context) (lr_context_request context);
  lr_context_causal : lr_stream_departures_causal (lr_context_arrivals context) (lr_context_departures context);
  lr_context_departures_coherent : lr_departure_prefix_coherent (lr_context_departures context);
  lr_context_departures_unique : lr_departure_ids_unique (lr_context_departures context);
  lr_context_pending_service :
    lr_pending_service (lr_interface_theta (lr_context_parameters context))
      (lr_interface_rho (lr_context_parameters context))
      (lr_pending_step_block (lr_interface_rho (lr_context_parameters context))
        (lr_stream_selected_state (lr_interface_rho (lr_context_parameters context))
          (lr_context_history context)) (lr_context_request context))
      (lr_stream_service (lr_interface_rho (lr_context_parameters context))
        (lr_context_arrivals context) (lr_context_departures context)
        (lr_stream_selected_owner (lr_interface_rho (lr_context_parameters context))
          (lr_context_history context) (lr_context_request context)))
}.

Definition lr_context_completed context departure :=
  In departure (lr_context_departures context (lr_context_deadline context)) /\
  lr_departure_id departure = lr_context_next_id context /\
  lr_service_clock (lr_context_state context) <= lr_departure_time departure /\
  lr_service_clock (lr_context_after context departure) <=
    Qmax (lr_service_clock (lr_context_state context) + 1) (lr_context_deadline context) /\
  lr_service_step (lr_interface_theta (lr_context_parameters context))
    (lr_interface_rho (lr_context_parameters context)) (LRServiceRequest (lr_context_size context))
    (lr_context_state context) (lr_context_after context departure) /\
  lr_round_history_matches (lr_interface_theta (lr_context_parameters context))
    (lr_interface_rho (lr_context_parameters context))
    (lr_context_history context ++ [lr_context_request context]) (lr_context_after context departure).

Definition lr_pending_service_interface : pending_service_interface lr_interface_pending_context lr_departure_event :=
  {| pending_service_contract := lr_context_contract;
     pending_service_deadline := lr_context_deadline;
     pending_service_completed := lr_context_completed;
     pending_service_completion_time := lr_departure_time |}.

Theorem lr_pending_service_interface_laws : pending_service_laws lr_pending_service_interface.
Proof.
  constructor. intros context Hcontract.
  destruct Hcontract as [[Htheta Hrate] Hhistory Hcoherent Hpositive Hids Hfifo Hselected
    Hcausal Hdepartures Hunique Hpending].
  destruct (lr_round_pending_progress _ _ _ _ _ _ _ _ Htheta Hrate Hhistory
    Hcoherent Hpositive Hids Hfifo Hselected Hcausal Hdepartures Hunique Hpending)
    as [departure [Hin [Hid [Harrival [Hdeadline [Hclock [Hstep Hafter]]]]]]].
  exists departure. split; [|exact Hdeadline].
  exact (conj Hin (conj Hid (conj Harrival (conj Hclock (conj Hstep Hafter))))).
Qed.

Theorem lr_interface_pending_completion context :
  lr_context_contract context -> exists departure,
    lr_context_completed context departure /\ lr_departure_time departure <= lr_context_deadline context.
Proof. apply (pending_service_progress lr_pending_service_interface_laws context). Qed.

Theorem lr_interface_pending_embedding context abstract :
  lr_context_contract context ->
  service_gamma lr_service_embedding (lr_context_parameters context) abstract (lr_context_state context) ->
  exists departure,
    lr_context_completed context departure /\
    lr_departure_time departure <= lr_context_deadline context /\
    service_gamma lr_service_embedding (lr_context_parameters context)
      (service_transformer lr_service_embedding (lr_context_parameters context)
        (LRServiceRequest (lr_context_size context)) abstract) (lr_context_after context departure).
Proof.
  intros Hcontract Hgamma.
  destruct (lr_interface_pending_completion Hcontract) as [departure [Hcompleted Hdeadline]].
  exists departure. split; [exact Hcompleted|]. split; [exact Hdeadline|].
  destruct Hcompleted as [_ [_ [_ [_ [Hstep _]]]]].
  destruct (lr_context_parameters_valid Hcontract) as [Htheta Hrate].
  eapply lr_embedding_step_sound; [exact Htheta|exact Hrate|exact Hgamma|exact Hstep].
Qed.

Print Assumptions lr_semantic_machine_laws.
Print Assumptions lr_semantic_progress_laws.
Print Assumptions lr_service_embedding_laws.
Print Assumptions lr_pending_service_interface_laws.
Print Assumptions lr_interface_pending_embedding.
