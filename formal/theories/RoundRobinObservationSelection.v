(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Exact ordered correspondence between selected original-request groups and
   selected unit completions. Lists preserve multiplicity throughout. *)
From Stdlib Require Import List Arith Lia QArith.
From WcetProof Require Import RoundRobinHistoryUnits RoundRobinIndexedOwner.
Import ListNotations.
Local Open Scope nat_scope.

Definition rr_selected_groups (accept : nat -> bool) requests groups :=
  map snd (filter (fun event : (nat*nat)*list nat => accept (fst (fst event)))
    (combine requests groups)).
Definition rr_selected_units (accept : nat -> bool) requests finishes :=
  map snd (filter (fun event : (nat*nat)*nat => accept (fst (fst event)))
    (combine (rr_expand_requests requests) finishes)).

Lemma rr_combine_append {A B} (xs xs' : list A) (ys ys' : list B) :
  length xs = length ys -> combine (xs++xs') (ys++ys') = combine xs ys ++ combine xs' ys'.
Proof.
  revert ys. induction xs as [|x xs IH]; intros ys H; destruct ys; simpl in *;
    try discriminate; [reflexivity|]. rewrite IH by lia; reflexivity.
Qed.
Lemma rr_select_repeated_units accept arrival size units :
  length units = size ->
  map snd (filter (fun event : (nat*nat)*nat => accept (fst (fst event)))
    (combine (repeat (arrival,1) size) units)) = if accept arrival then units else [].
Proof.
  revert units. induction size; intros units Hlen; destruct units; simpl in Hlen; try discriminate.
  - simpl. destruct (accept arrival); reflexivity.
  - cbn [repeat combine filter fst]. destruct (accept arrival) eqn:E; cbn [map snd].
    + rewrite IHsize by lia. reflexivity.
    + rewrite IHsize by lia. reflexivity.
Qed.

Theorem rr_expanded_observation_selection requests groups accept :
  Forall2 (fun request units => length units = snd request) requests groups ->
  rr_selected_units accept requests (concat groups) = concat (rr_selected_groups accept requests groups).
Proof.
  intros H. induction H as [|[arrival size] units rest groups Hlength Hrest IH]; [reflexivity|].
  unfold rr_selected_units in *. cbn [rr_expand_requests map concat fst snd].
  rewrite rr_combine_append by (rewrite repeat_length; simpl in Hlength; lia).
  rewrite filter_app,map_app,rr_select_repeated_units by exact Hlength.
  fold (rr_expand_requests rest). rewrite IH. unfold rr_selected_groups. cbn [combine filter fst snd map concat].
  destruct (accept arrival); reflexivity.
Qed.

Lemma rr_selection_by_index stream globals ids groups accept :
  Forall2 (fun id units => nth_error globals id = Some units) ids groups ->
  rr_selected_groups accept (map stream ids) groups =
    rr_owner_groups globals (filter (fun id => accept (fst (stream id))) ids).
Proof.
  intros H. induction H as [|id units ids groups Hnth Htail IH]; [reflexivity|].
  assert (E : nth id globals [] = units) by (eapply nth_error_nth; exact Hnth).
  unfold rr_selected_groups in *. cbn [map combine filter fst snd].
  unfold rr_owner_groups in *.
  destruct (accept (fst (stream id))); cbn [map snd]; rewrite IH; try rewrite E; reflexivity.
Qed.

Lemma rr_forall2_indices {A B} (relation : A -> B -> Prop) xs ys :
  length xs = length ys ->
  (forall k x y, nth_error xs k = Some x -> nth_error ys k = Some y -> relation x y) ->
  Forall2 relation xs ys.
Proof.
  revert ys. induction xs as [|x xs IH]; intros ys Hlength Hpoint; destruct ys; simpl in Hlength;
    try discriminate; [constructor|]. constructor.
  - apply (Hpoint 0 x b); reflexivity.
  - apply IH; [lia|]. intros k a c Hx Hy. apply (Hpoint (S k) a c); assumption.
Qed.

From WcetProof Require Import RoundRobinRequestCredits RoundRobinUnitAccounting RoundRobinObservedFIFO.
Lemma rr_sequence_group_indices (groups : list (list nat)) n :
  length groups = n ->
  Forall2 (fun id units => nth_error groups id = Some units) (seq 0 n) groups.
Proof.
  intros Hlen. apply rr_forall2_indices; [rewrite length_seq; lia|].
  intros k id units Hid Hu.
  assert (Hk : k < n).
  { assert (k < length groups) by (apply nth_error_Some; rewrite Hu; discriminate). lia. }
  pose proof (rr_prefix_at (fun x => x) n k Hk) as E.
  rewrite map_id in E. rewrite Hid in E. inversion E; subst; exact Hu.
Qed.

Theorem rr_prefix_owner_observations stream clock n finishes groups accept :
  rr_grouped_observations clock (map stream (seq 0 n)) finishes groups ->
  rr_selected_units accept (map stream (seq 0 n)) (concat groups) =
    concat (rr_owner_groups groups (filter (fun id => accept (fst (stream id))) (seq 0 n))).
Proof.
  intros Hobs. pose proof (rr_grouped_sizes _ _ _ _ Hobs) as Hsizes.
  rewrite (rr_expanded_observation_selection _ _ accept Hsizes).
  rewrite (rr_selection_by_index stream groups (seq 0 n) groups accept); [reflexivity|]. apply rr_sequence_group_indices.
  apply Forall2_length in Hsizes. rewrite length_map,length_seq in Hsizes; lia.
Qed.
Print Assumptions rr_expanded_observation_selection.
Print Assumptions rr_prefix_owner_observations.

Definition rr_zip_selected {A B} (accept : A -> bool) (inputs : list A) (outputs : list B) :=
  map snd (filter (fun event => accept (fst event)) (combine inputs outputs)).
Lemma rr_zip_selected_length {A B} (accept : A -> bool) inputs (outputs : list B) :
  length inputs = length outputs ->
  length (rr_zip_selected accept inputs outputs) = length (filter accept inputs).
Proof.
  revert outputs. induction inputs as [|x xs IH]; intros outputs H; destruct outputs;
    simpl in H; try discriminate; [reflexivity|].
  unfold rr_zip_selected in *. cbn [combine filter fst].
  destruct (accept x); cbn [map length]; rewrite IH by lia; reflexivity.
Qed.
Lemma rr_zip_selected_all {A B} (accept : A -> bool) inputs (outputs : list B) :
  length inputs = length outputs -> Forall (fun x => accept x = true) inputs ->
  rr_zip_selected accept inputs outputs = outputs.
Proof.
  revert outputs. induction inputs as [|x xs IH]; intros outputs Hlen H; destruct outputs;
    simpl in Hlen; try discriminate; [reflexivity|].
  inversion H; subst. unfold rr_zip_selected in *. cbn [combine filter fst].
  rewrite H2. cbn [map snd]. rewrite IH; [reflexivity|lia|assumption].
Qed.
Lemma rr_zip_selected_app {A B} (accept : A -> bool) xs xs' (ys ys' : list B) :
  length xs = length ys ->
  rr_zip_selected accept (xs++xs') (ys++ys') =
    rr_zip_selected accept xs ys ++ rr_zip_selected accept xs' ys'.
Proof. intros H. unfold rr_zip_selected. rewrite rr_combine_append by exact H.
  rewrite filter_app,map_app; reflexivity. Qed.

Theorem rr_selected_component {A B} (accept : A -> bool)
    before current after (earlier selected later : list B) :
  length before = length earlier -> length current = length selected -> length after = length later ->
  filter accept (before++current++after) = current ->
  rr_zip_selected accept (before++current++after) (earlier++selected++later) = selected.
Proof.
  intros Hbefore Hcurrent Hafter Hfilter.
  assert (Hall : Forall (fun x => accept x = true) current).
  { apply Forall_forall; intros x Hin. rewrite <- Hfilter in Hin. apply filter_In in Hin; tauto. }
  assert (Hmiddle : filter accept current = current).
  { clear -Hall. induction Hall; simpl; [reflexivity|rewrite H,IHHall; reflexivity]. }
  rewrite !filter_app,Hmiddle in Hfilter.
  assert (Hb : length (filter accept before) = 0 /\ length (filter accept after) = 0).
  { pose proof (f_equal (@length A) Hfilter) as H. rewrite !length_app in H; lia. }
  assert (He : rr_zip_selected accept before earlier = []).
  { apply length_zero_iff_nil. rewrite rr_zip_selected_length by exact Hbefore. tauto. }
  assert (Hl : rr_zip_selected accept after later = []).
  { apply length_zero_iff_nil. rewrite rr_zip_selected_length by exact Hafter. tauto. }
  rewrite rr_zip_selected_app by exact Hbefore.
  rewrite rr_zip_selected_app by exact Hcurrent.
  rewrite He,Hl,(rr_zip_selected_all accept current selected Hcurrent Hall).
  simpl. apply app_nil_r.
Qed.
Print Assumptions rr_selected_component.

From WcetProof Require Import LRDiscreteService RoundRobinResource RoundRobinOwnerService.
Theorem rr_filtered_owner_stream_service stream others clock target order n groups final finishes accept theta rho base :
  rr_observed_fifo (map stream (seq 0 n)) others clock target order = Some (groups,final) ->
  rr_grouped_observations clock (map stream (seq 0 n)) finishes groups ->
  lr_cycle_owner_service (fun _ : nat => 1%Q) rr_completed_unit theta rho base
    (rr_selected_units accept (map stream (seq 0 n)) (concat groups)) ->
  lr_cycle_owner_service (fun id => rr_qnat (snd (stream id)))
    (rr_request_credit stream others clock target order) theta rho base
    (filter (fun id => accept (fst (stream id))) (seq 0 n)).
Proof.
  intros Hrun Hobs Hservice.
  eapply rr_indexed_owner_service; [exact Hrun|exact Hobs| |].
  - apply Forall_forall; intros id Hin. apply filter_In in Hin as [Hin _].
    apply in_seq in Hin; lia.
  - rewrite <- (rr_prefix_owner_observations stream clock n finishes groups accept Hobs).
    exact Hservice.
Qed.
Print Assumptions rr_filtered_owner_stream_service.
