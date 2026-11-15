(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Arbitrary maximal owners of multi-unit request prefixes. *)
From Stdlib Require Import List Arith ZArith Lia QArith Lqa.
From WcetProof Require Import LRHistory LRIntervalDemand LRCycleBusy LRDiscreteService
  RoundRobinResource RoundRobinFIFO RoundRobinOwnerArrival RoundRobinOwnerService
  RoundRobinHistoryUnits RoundRobinExpansionDemand RoundRobinObservedFIFO
  RoundRobinRequestCredits RoundRobinObservationSelection RoundRobinFiniteOwnerService.
Import ListNotations.
Local Open Scope nat_scope.
Definition rr_expanded_history requests :=
  map rr_unit_history_request (map fst (rr_expand_requests requests)).

Lemma rr_expand_units requests :
  map (fun a => (a,1)) (map fst (rr_expand_requests requests)) = rr_expand_requests requests.
Proof.
  induction requests as [|[a s] rest IH]; [reflexivity|].
  change (map (fun a => (a,1)) (map fst (repeat (a,1) s ++ rr_expand_requests rest)) =
    repeat (a,1) s ++ rr_expand_requests rest).
  rewrite !map_app,!map_repeat,IH. reflexivity.
Qed.
Lemma rr_expanded_history_equiv requests :
  rr_natural_history (rr_expand_requests requests) = rr_expanded_history requests.
Proof.
  rewrite <- rr_expand_units at 1. unfold rr_natural_history,rr_expanded_history.
  rewrite map_map. reflexivity.
Qed.
Lemma rr_expanded_history_cons a s rest :
  rr_expanded_history ((a,s)::rest) =
    repeat (rr_unit_history_request a) s ++ rr_expanded_history rest.
Proof.
  unfold rr_expanded_history,rr_expand_requests. cbn [map concat fst snd].
  rewrite !map_app,!map_repeat. reflexivity.
Qed.
Lemma rr_expanded_arrival_origin requests r :
  In r (rr_expanded_history requests) ->
  exists request, In request requests /\ lr_request_arrival r = rr_qnat (fst request).
Proof.
  induction requests as [|[a s] rest IH]; intros Hin; [contradiction|].
  rewrite rr_expanded_history_cons in Hin. apply in_app_iff in Hin as [Hin|Hin].
  - apply repeat_spec in Hin. subst r. exists (a,s); split; [left; reflexivity|reflexivity].
  - destruct (IH Hin) as [q [Hq E]]. exists q; split; [right; exact Hq|exact E].
Qed.
Lemma rr_history_order_cons head rest :
  (forall r, In r rest -> (lr_request_arrival head <= lr_request_arrival r)%Q) ->
  lr_history_arrival_ordered rest -> lr_history_arrival_ordered (head::rest).
Proof.
  intros Hhead Htail before r after E later Hin. destruct before as [|q before].
  - simpl in E. inversion E; subst; apply Hhead; exact Hin.
  - simpl in E. inversion E; subst; eapply Htail; eauto.
Qed.
Lemma rr_ordered_repeated_prefix head count rest :
  (forall r, In r rest -> (lr_request_arrival head <= lr_request_arrival r)%Q) ->
  lr_history_arrival_ordered rest -> lr_history_arrival_ordered (repeat head count ++ rest).
Proof.
  intros Hhead Htail. induction count; [exact Htail|]. simpl. apply rr_history_order_cons; [|exact IHcount].
  intros r Hin. apply in_app_iff in Hin as [Hin|Hin].
  - apply repeat_spec in Hin; subst; apply Qle_refl.
  - apply Hhead; exact Hin.
Qed.
Theorem rr_expansion_chronological requests :
  lr_history_arrival_ordered (rr_natural_history requests) ->
  lr_history_arrival_ordered (rr_expanded_history requests).
Proof.
  induction requests as [|[a s] rest IH]; intros Ho.
  - intros before r after E. destruct before; discriminate.
  - rewrite rr_expanded_history_cons. apply rr_ordered_repeated_prefix.
    + intros r Hin. destruct (rr_expanded_arrival_origin rest r Hin) as [q [Hq E]].
      rewrite E. apply (Ho [] (rr_request_history (a,s)) (rr_natural_history rest) eq_refl
        (rr_request_history q)). apply in_map; exact Hq.
    + apply IH. apply lr_history_arrival_ordered_segment with
        (before:=[rr_request_history (a,s)]) (after:=[]).
      rewrite app_nil_r. exact Ho.
Qed.
Lemma rr_zip_map_inputs {A B C} (f : A -> B) (accept : B -> bool) inputs (outputs : list C) :
  rr_zip_selected accept (map f inputs) outputs =
    rr_zip_selected (fun x => accept (f x)) inputs outputs.
Proof.
  revert outputs. induction inputs; intros outputs; destruct outputs; [reflexivity|reflexivity|reflexivity|].
  unfold rr_zip_selected in *. cbn [map combine filter fst].
  destruct (accept (f a)); cbn [map snd]; rewrite IHinputs; reflexivity.
Qed.
Lemma rr_unit_selection_as_zip accept requests finishes :
  rr_selected_units accept requests finishes =
    rr_zip_selected accept (map fst (rr_expand_requests requests)) finishes.
Proof. rewrite rr_zip_map_inputs. reflexivity. Qed.

Theorem rr_multi_filtered_owner_service requests others target order groups final lo hi :
  NoDup order -> In target order -> Forall (fun request => 0 < snd request) requests ->
  lr_history_arrival_ordered (rr_natural_history requests) ->
  rr_observed_fifo requests others 0 target order = Some (groups,final) ->
  lr_cycle_maximal (1/rr_qnat (length order)) (rr_natural_history requests) lo hi ->
  lr_cycle_owner_service (fun _ : nat => 1%Q) rr_completed_unit
    (rr_qnat (length order-1)) (1/rr_qnat (length order)) lo
    (rr_selected_units (rr_in_interval lo hi) requests (concat groups)).
Proof.
  intros Hnd Hin Hp Ho Hrun Hmax. rewrite rr_unit_selection_as_zip.
  apply rr_finite_maximal_owner_service with (others:=others) (target:=target) (final:=final); try assumption.
  - apply rr_expansion_chronological; exact Ho.
  - rewrite rr_expand_units. eapply rr_observed_fifo_expanded; eauto.
  - change (lr_cycle_maximal (1/rr_qnat (length order)) (rr_expanded_history requests) lo hi).
    rewrite <- rr_expanded_history_equiv. apply rr_expansion_cycle_maximal; exact Hmax.
Qed.

Theorem rr_original_stream_owner_service stream n others target order lo hi :
  NoDup order -> In target order ->
  Forall (fun request => 0 < snd request) (map stream (seq 0 n)) ->
  lr_history_arrival_ordered (rr_natural_history (map stream (seq 0 n))) ->
  lr_cycle_maximal (1/rr_qnat (length order)) (rr_natural_history (map stream (seq 0 n))) lo hi ->
  lr_cycle_owner_service (fun id => rr_qnat (snd (stream id)))
    (rr_request_credit stream others 0 target order)
    (rr_qnat (length order-1)) (1/rr_qnat (length order)) lo
    (filter (fun id => rr_in_interval lo hi (fst (stream id))) (seq 0 n)).
Proof.
  intros Hnd Hin Hp Ho Hmax.
  destruct (rr_fifo_completion (map stream (seq 0 n)) others 0 target order (rr_qnat 0)
    Hnd Hin ltac:(apply Qle_refl)) as [finishes [final [Hrun [_ _]]]].
  destruct (rr_observed_fifo_from_execution _ _ _ _ _ _ _ Hp Hnd Hin Hrun)
    as [groups [Hobs Hgroups]].
  eapply rr_filtered_owner_stream_service; [exact Hobs|exact Hgroups|].
  eapply rr_multi_filtered_owner_service; eauto.
Qed.
Print Assumptions rr_expansion_chronological.
Print Assumptions rr_multi_filtered_owner_service.
Print Assumptions rr_original_stream_owner_service.
