(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE. *)
From Stdlib Require Import List QArith Lqa.
From WcetProof Require Import SemanticInterfaces ServiceInterfaces LRArithmetic LRService
  LRSemantics LRStateDomain LRAbstraction LRPendingEvents LRRoundHistory
  LRServiceInterface LRRoundHistoryTests.
Import ListNotations.
Local Open Scope Q_scope.

Definition lsi_parameters := LRInterfaceParameters 1 1.
Definition lsi_context := LRInterfacePendingContext lsi_parameters
  rh_arrivals rh_departures [] rh_initial 29 1.

Example lsi_valid_model : lr_interface_admitted lsi_parameters.
Proof. split; cbn; lra. Qed.

Example lsi_zero_rate_is_not_admitted : ~ lr_interface_admitted (LRInterfaceParameters 1 0).
Proof. intros [_ H]; cbn in H; lra. Qed.

Example lsi_context_has_all_external_premises : lr_context_contract lsi_context.
Proof.
  constructor; cbn [lsi_context lsi_parameters lr_context_parameters lr_context_arrivals
    lr_context_departures lr_context_history lr_context_state lr_context_next_id lr_context_size
    lr_context_request].
  - exact lsi_valid_model.
  - split; [cbv; easy|split; reflexivity].
  - exact rh_arrivals_coherent.
  - exact rh_arrivals_positive.
  - exact rh_arrivals_unique.
  - exact rh_departures_fifo.
  - exact rh_selected.
  - exact rh_departures_causal.
  - exact rh_departures_coherent.
  - exact rh_departures_unique.
  - exact rh_pending_contract.
Qed.

Example lsi_pending_contract_produces_actual_bounded_completion :
  exists departure, lr_context_completed lsi_context departure /\ lr_departure_time departure <= 2.
Proof. exact (lr_interface_pending_completion lsi_context_has_all_external_premises). Qed.

Example lsi_pending_context_keeps_request_identity :
  lr_pending_id (lr_context_request lsi_context) = 29%nat /\
  lr_pending_arrival (lr_context_request lsi_context) = lr_service_clock rh_initial /\
  lr_pending_size (lr_context_request lsi_context) = 1.
Proof. repeat split; reflexivity. Qed.

Example lsi_pending_completion_composes_with_embedding :
  exists departure,
    lr_context_completed lsi_context departure /\ lr_departure_time departure <= 2 /\
    service_gamma lr_service_embedding lsi_parameters
      (service_transformer lr_service_embedding lsi_parameters (LRServiceRequest 1)
        (lr_pair_principal (0,0))) (lr_context_after lsi_context departure).
Proof.
  apply (lr_interface_pending_embedding lsi_context_has_all_external_premises).
  apply lr_embedding_gamma_principal. split; cbv; easy.
Qed.

Example lsi_semantic_fragment_may_always_idle state :
  exists after, semantic_step lr_semantic_machine tt lsi_parameters state LRServiceIdle after.
Proof. eexists; constructor. Qed.

Example lsi_semantic_fragment_claims_no_source_exit state :
  ~ semantic_terminal lr_semantic_machine tt lsi_parameters state.
Proof. exact (fun H => H). Qed.
