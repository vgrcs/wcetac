(* SPDX-License-Identifier: BSD-3-Clause
   LR abstract-interpretation embedding, independent of certificate checking.

   The concrete side is the service/ownership transition of LRSemantics, not
   a relation postulating the desired finish bound.  Its representation keeps
   local time and the virtual busy-prefix deadline.  LRStateDomain supplies
   the semantic complete preorder.  No solver, checker or certificate is a
   premise of the theorems below.  This proves a local LR service embedding;
   machine/pipeline events and coherent whole service streams need their own
   correspondence with this admitted transition relation. *)
From Stdlib Require Import QArith Qminmax List Lqa.
From WcetProof Require Import LRRepresentation LRArithmetic LRService
  LRSemantics LRStateDomain.
Import ListNotations.
Local Open Scope Q_scope.

Definition lr_service_observation theta rho (s : lr_service_state) : lr_pair :=
  (lr_service_clock s, lr_service_envelope theta rho s).
Definition lr_embedding_beta theta rho s :=
  lr_pair_principal (lr_service_observation theta rho s).
Definition lr_embedding_alpha theta rho (X : lr_service_state -> Prop) :=
  abstraction lr_pair_join (lr_embedding_beta theta rho) X.
Definition lr_embedding_gamma theta rho a s :=
  concretization lr_pair_included (lr_embedding_beta theta rho) a s.

Theorem lr_embedding_adjunction theta rho X a :
  lr_pair_included (lr_embedding_alpha theta rho X) a <->
  (forall s, X s -> lr_embedding_gamma theta rho a s).
Proof.
  apply (representation_adjunction lr_pair_included lr_pair_included_trans
    lr_pair_join lr_pair_join_upper lr_pair_join_least (lr_embedding_beta theta rho)).
Qed.
Theorem lr_embedding_gamma_member theta rho a s :
  lr_embedding_gamma theta rho a s <->
  lr_pair_member a (lr_service_observation theta rho s).
Proof. apply lr_pair_gamma_member. Qed.
Theorem lr_embedding_gamma_principal theta rho p s :
  lr_embedding_gamma theta rho (lr_pair_principal p) s <->
  lr_pair_le (lr_service_observation theta rho s) p.
Proof. apply lr_pair_principal_order. Qed.
Theorem lr_embedding_alpha_sound theta rho X s :
  X s -> lr_embedding_gamma theta rho (lr_embedding_alpha theta rho X) s.
Proof. apply (proj1 (lr_embedding_adjunction theta rho X _) (lr_pair_included_refl _)). Qed.
Theorem lr_embedding_alpha_best theta rho X a :
  (forall s, X s -> lr_embedding_gamma theta rho a s) ->
  lr_pair_included (lr_embedding_alpha theta rho X) a.
Proof. apply lr_embedding_adjunction. Qed.
Theorem lr_embedding_gamma_monotone theta rho a b :
  lr_pair_included a b ->
  forall s, lr_embedding_gamma theta rho a s -> lr_embedding_gamma theta rho b s.
Proof.
  intros H s Hs. apply lr_embedding_gamma_member in Hs.
  apply lr_embedding_gamma_member, H, Hs.
Qed.

Definition lr_pair_event theta rho event (p : lr_pair) : lr_pair :=
  (lr_event_clock theta rho event (fst p) (snd p),
   lr_event_envelope theta rho event (fst p) (snd p)).
Definition lr_abstract_event theta rho event a :=
  lr_pair_lift (lr_pair_event theta rho event) a.
Definition lr_concrete_event theta rho event (X : lr_service_state -> Prop) :=
  fun t => exists s, X s /\ lr_service_step theta rho event s t.

Theorem lr_pair_event_monotone theta rho event p q :
  0 < rho -> lr_pair_le p q ->
  lr_pair_le (lr_pair_event theta rho event p) (lr_pair_event theta rho event q).
Proof.
  intros Hr [Ha Hv]. apply lr_event_observation_monotone; assumption.
Qed.
Theorem lr_embedding_step_sound theta rho event a s t :
  0 <= theta -> 0 < rho ->
  lr_embedding_gamma theta rho a s -> lr_service_step theta rho event s t ->
  lr_embedding_gamma theta rho (lr_abstract_event theta rho event a) t.
Proof.
  intros Ht Hr Hs Hstep. apply lr_embedding_gamma_member in Hs.
  apply lr_embedding_gamma_member, lr_pair_lift_member.
  exists (lr_service_observation theta rho s). split; [exact Hs|].
  eapply lr_service_step_observation; eauto; apply Qle_refl.
Qed.

(* alpha o F o gamma <= F#: this theorem composes the representation
   adjunction with service-derived transformer containment.  No equality
   with concrete finishing times or interleaving analysis is asserted. *)
Theorem lr_embedding_transformer_sound theta rho event a :
  0 <= theta -> 0 < rho ->
  lr_pair_included
    (lr_embedding_alpha theta rho
      (lr_concrete_event theta rho event (lr_embedding_gamma theta rho a)))
    (lr_abstract_event theta rho event a).
Proof.
  intros Ht Hr. apply lr_embedding_adjunction.
  intros t [s [Hs Hstep]]. eapply lr_embedding_step_sound; eauto.
Qed.
Theorem lr_abstract_event_monotone theta rho event a b :
  lr_pair_included a b ->
  lr_pair_included (lr_abstract_event theta rho event a) (lr_abstract_event theta rho event b).
Proof. apply lr_pair_lift_monotone. Qed.
Theorem lr_abstract_event_collect theta rho event ps :
  0 < rho ->
  lr_pair_equiv (lr_abstract_event theta rho event (lr_pair_collect ps))
    (lr_pair_collect (map (lr_pair_event theta rho event) ps)).
Proof.
  intros Hr. apply lr_pair_lift_collect. intros x y H.
  apply lr_pair_event_monotone; assumption.
Qed.

Theorem lr_embedding_initial theta rho :
  lr_embedding_gamma theta rho (lr_pair_principal (0, 0)) (lr_service_initial theta).
Proof.
  apply lr_embedding_gamma_principal. unfold lr_pair_le, lr_service_observation; simpl.
  destruct (lr_service_initial_observation theta rho) as [Ha Hv].
  split; [apply Qle_refl|rewrite Hv; apply Qle_refl].
Qed.
Fixpoint lr_abstract_run theta rho events a :=
  match events with
  | [] => a
  | e :: rest => lr_abstract_run theta rho rest (lr_abstract_event theta rho e a)
  end.
Theorem lr_embedding_run_sound theta rho events s t a :
  0 <= theta -> 0 < rho -> lr_service_run theta rho events s t ->
  lr_embedding_gamma theta rho a s ->
  lr_embedding_gamma theta rho (lr_abstract_run theta rho events a) t.
Proof.
  intros Ht Hr Hrun. revert a. induction Hrun; intros a Ha; simpl.
  - exact Ha.
  - apply IHHrun. eapply lr_embedding_step_sound; eauto.
Qed.
Theorem lr_embedding_initial_run_sound theta rho events t :
  0 <= theta -> 0 < rho ->
  lr_service_run theta rho events (lr_service_initial theta) t ->
  lr_embedding_gamma theta rho
    (lr_abstract_run theta rho events (lr_pair_principal (0, 0))) t.
Proof.
  intros Ht Hr Hrun. eapply lr_embedding_run_sound; eauto. apply lr_embedding_initial.
Qed.

(* Initial inclusion and domain-theoretic closure suffice.  This is semantic
   fixed-point induction, with no invariant-search or finite-convergence
   requirement.  Absolute clocks here are proof instruments, not a proposal
   to add accumulated time to the prototype's normalized invariant format. *)
Inductive lr_embedding_reachable theta rho
    (initial : lr_service_state -> Prop) (events : lr_service_event -> Prop) :
    lr_service_state -> Prop :=
| lr_embedding_reachable_initial s : initial s ->
    lr_embedding_reachable theta rho initial events s
| lr_embedding_reachable_step e s t : events e ->
    lr_embedding_reachable theta rho initial events s ->
    lr_service_step theta rho e s t ->
    lr_embedding_reachable theta rho initial events t.

Definition lr_embedding_post theta rho initial events (X : lr_service_state -> Prop) :=
  fun t => initial t \/ exists e s, events e /\ X s /\ lr_service_step theta rho e s t.
Definition lr_abstract_post theta rho initial events a :=
  lr_pair_join (fun b => b = lr_embedding_alpha theta rho initial \/
    exists e, events e /\ b = lr_abstract_event theta rho e a).

Theorem lr_embedding_post_monotone theta rho initial events X Y :
  (forall s, X s -> Y s) ->
  forall t, lr_embedding_post theta rho initial events X t ->
    lr_embedding_post theta rho initial events Y t.
Proof.
  intros H t [Hi|[e [s [He [Hs Hstep]]]]].
  - left. exact Hi.
  - right. exists e, s. split; [exact He|]. split; [apply H, Hs|exact Hstep].
Qed.
Theorem lr_abstract_post_monotone theta rho initial events a b :
  lr_pair_included a b ->
  lr_pair_included (lr_abstract_post theta rho initial events a)
    (lr_abstract_post theta rho initial events b).
Proof.
  intros H p [c [[->|[e [He ->]]] Hp]].
  - exists (lr_embedding_alpha theta rho initial). split; [left; reflexivity|exact Hp].
  - exists (lr_abstract_event theta rho e b). split.
    + right. exists e. auto.
    + eapply lr_abstract_event_monotone; eauto.
Qed.

Theorem lr_embedding_post_sound theta rho initial events a :
  0 <= theta -> 0 < rho ->
  lr_pair_included
    (lr_embedding_alpha theta rho
      (lr_embedding_post theta rho initial events (lr_embedding_gamma theta rho a)))
    (lr_abstract_post theta rho initial events a).
Proof.
  intros Ht Hr. apply lr_embedding_adjunction. intros t [Hi|[e [s [He [Hs Hstep]]]]].
  - eapply lr_embedding_gamma_monotone; [|apply lr_embedding_alpha_sound, Hi].
    apply lr_pair_join_upper. left. reflexivity.
  - eapply lr_embedding_gamma_monotone; [|eapply lr_embedding_step_sound; eauto].
    apply lr_pair_join_upper. right. exists e. auto.
Qed.
Theorem lr_embedding_reachable_fixed theta rho initial events s :
  lr_embedding_post theta rho initial events
    (lr_embedding_reachable theta rho initial events) s <->
  lr_embedding_reachable theta rho initial events s.
Proof.
  split.
  - intros [Hi|[e [t [He [Ht Hstep]]]]].
    + apply lr_embedding_reachable_initial, Hi.
    + eapply lr_embedding_reachable_step; eauto.
  - intros H. inversion H; subst.
    + left. assumption.
    + right. eauto.
Qed.
Theorem lr_embedding_reachable_least theta rho initial events X :
  (forall s, lr_embedding_post theta rho initial events X s -> X s) ->
  forall s, lr_embedding_reachable theta rho initial events s -> X s.
Proof.
  intros Hclosed s Hreach. induction Hreach.
  - apply Hclosed. left. assumption.
  - apply Hclosed. right. eauto.
Qed.
Theorem lr_embedding_fixpoint_sound theta rho initial events a :
  0 <= theta -> 0 < rho ->
  lr_pair_included (lr_abstract_post theta rho initial events a) a ->
  forall s, lr_embedding_reachable theta rho initial events s ->
    lr_embedding_gamma theta rho a s.
Proof.
  intros Ht Hr Hclosed. apply lr_embedding_reachable_least.
  intros s Hs. eapply lr_embedding_gamma_monotone; [exact Hclosed|].
  apply (proj1 (lr_embedding_adjunction theta rho _ _)
    (lr_embedding_post_sound theta rho initial events a Ht Hr)). exact Hs.
Qed.

(* Coarser diagonal charges used by the blocking model are justified from
   the service embedding.  Choosing a bound does not discard other states. *)
Theorem lr_embedding_rounded_request theta rho size upperSize clock s t :
  0 <= theta -> 0 < rho -> size <= upperSize ->
  lr_embedding_gamma theta rho (lr_pair_principal (clock, clock)) s ->
  lr_service_step theta rho (LRServiceRequest size) s t ->
  lr_embedding_gamma theta rho
    (lr_pair_principal
      (clock + inject_Z (lr_ceiling theta rho upperSize),
       clock + inject_Z (lr_ceiling theta rho upperSize))) t.
Proof.
  intros Ht Hr Hsize Hs Hstep. apply lr_embedding_gamma_principal in Hs.
  apply lr_embedding_gamma_principal.
  eapply lr_pair_le_trans with
    (q := lr_pair_request theta rho size (lr_service_observation theta rho s)).
  - exact (lr_service_step_observation theta rho (LRServiceRequest size) s t
      (lr_service_clock s) (lr_service_envelope theta rho s)
      Ht Hr Hstep (Qle_refl _) (Qle_refl _)).
  - apply lr_pair_request_rounded; assumption.
Qed.

Print Assumptions lr_embedding_adjunction.
Print Assumptions lr_embedding_transformer_sound.
Print Assumptions lr_embedding_initial_run_sound.
Print Assumptions lr_embedding_fixpoint_sound.
Print Assumptions lr_embedding_rounded_request.
