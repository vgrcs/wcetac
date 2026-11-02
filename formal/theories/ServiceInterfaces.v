(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Service embedding and pending completion are separate interfaces. A
   representation adjunction or sound transformer never substitutes for a
   service guarantee while a request is pending. Contexts retain every input
   needed by the selected service model, not only an instruction/finish time. *)
From Stdlib Require Import List QArith.
Import ListNotations.
Set Implicit Arguments.
Local Open Scope Q_scope.

Record service_embedding (Model State Event Abstract : Type) := {
  service_model_admitted : Model -> Prop;
  service_transition : Model -> Event -> State -> State -> Prop;
  service_initial_state : Model -> State;
  service_initial_abstract : Model -> Abstract;
  service_order : Abstract -> Abstract -> Prop;
  service_alpha : Model -> (State -> Prop) -> Abstract;
  service_gamma : Model -> Abstract -> State -> Prop;
  service_transformer : Model -> Event -> Abstract -> Abstract
}.

Record service_embedding_laws {M S E A} (service : service_embedding M S E A) : Prop := {
  service_order_reflexive : forall a, service_order service a a;
  service_order_transitive : forall a b c,
    service_order service a b -> service_order service b c -> service_order service a c;
  service_adjunction : forall model states abstract,
    service_order service (service_alpha service model states) abstract <->
    forall state, states state -> service_gamma service model abstract state;
  service_initial_coverage : forall model,
    service_model_admitted service model ->
    service_gamma service model (service_initial_abstract service model) (service_initial_state service model);
  service_transition_coverage : forall model event abstract before after,
    service_model_admitted service model -> service_gamma service model abstract before ->
    service_transition service model event before after ->
    service_gamma service model (service_transformer service model event abstract) after
}.

Theorem service_best_abstraction {M S E A} (service : service_embedding M S E A)
    (laws : service_embedding_laws service) model states abstract :
  (forall state, states state -> service_gamma service model abstract state) ->
  service_order service (service_alpha service model states) abstract.
Proof. apply (service_adjunction laws). Qed.

Theorem service_transformer_containment {M S E A} (service : service_embedding M S E A)
    (laws : service_embedding_laws service) model event abstract :
  service_model_admitted service model ->
  service_order service
    (service_alpha service model (fun after => exists before,
      service_gamma service model abstract before /\ service_transition service model event before after))
    (service_transformer service model event abstract).
Proof.
  intros Hadmitted. apply (service_adjunction laws).
  intros after [before [Hgamma Hstep]]. eapply service_transition_coverage; eauto.
Qed.

Record pending_service_interface (Context Completion : Type) := {
  pending_service_contract : Context -> Prop;
  pending_service_deadline : Context -> Q;
  pending_service_completed : Context -> Completion -> Prop;
  pending_service_completion_time : Completion -> Q
}.

Record pending_service_laws {C D} (service : pending_service_interface C D) : Prop := {
  pending_service_progress : forall context, pending_service_contract service context ->
    exists completion, pending_service_completed service context completion /\
      pending_service_completion_time service completion <= pending_service_deadline service context
}.

Theorem pending_service_no_stuck_request {C D} (service : pending_service_interface C D)
    (laws : pending_service_laws service) context :
  pending_service_contract service context ->
  ~ (forall completion, ~ pending_service_completed service context completion).
Proof.
  intros Hcontract Hstuck.
  destruct (pending_service_progress laws context Hcontract) as [completion [Hcomplete _]].
  exact (Hstuck completion Hcomplete).
Qed.

Print Assumptions service_best_abstraction.
Print Assumptions service_transformer_containment.
Print Assumptions pending_service_no_stuck_request.
