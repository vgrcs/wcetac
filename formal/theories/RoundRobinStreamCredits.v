(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   One executable completion/credit function for all prefixes of a stream.
   Identities are stream indices, not completion times. *)
From Stdlib Require Import List Arith Lia QArith Lqa.
From WcetProof Require Import RoundRobinFIFO RoundRobinOwnerService.
Import ListNotations.
Local Open Scope nat_scope.

Definition rr_stream_finish stream others clock target order k : option nat :=
  match rr_fifo (map stream (seq 0 (S k))) others clock target order with
  | None => None | Some (finishes,_) => nth_error finishes k end.

Definition rr_stream_credit stream others clock target order k time :=
  match rr_stream_finish stream others clock target order k with
  | None => 0%Q | Some finish => rr_completed_unit finish time end.

Lemma rr_nth_firstn {A} (xs : list A) n k :
  k < n -> nth_error (firstn n xs) k = nth_error xs k.
Proof.
  revert xs k. induction n; intros xs k H; [lia|].
  destruct xs; destruct k; simpl; auto. apply IHn; lia.
Qed.

Theorem rr_stream_finish_prefix stream others clock target order n finishes final k :
  k < n ->
  rr_fifo (map stream (seq 0 n)) others clock target order = Some (finishes,final) ->
  rr_stream_finish stream others clock target order k = nth_error finishes k.
Proof.
  intros Hk Hrun.
  replace n with (S k + (n-S k)) in Hrun by lia.
  rewrite seq_app, map_app in Hrun.
  destruct (rr_fifo_prefix_stable _ _ _ _ _ _ _ _ Hrun)
    as [earlier [boundary [He Hfirst]]].
  unfold rr_stream_finish. rewrite He.
  rewrite length_map, length_seq in Hfirst.
  rewrite <- Hfirst. apply rr_nth_firstn; lia.
Qed.

Theorem rr_stream_finish_departure stream others clock target order k finish :
  rr_stream_finish stream others clock target order k = Some finish <->
  rr_fifo_stream_departure stream others clock target order k finish.
Proof.
  unfold rr_stream_finish, rr_fifo_stream_departure.
  destruct (rr_fifo _ _ _ _ _) as [[fs final]|] eqn:E.
  - split; [intros H; exists fs,final; auto|].
    intros [xs [last [H Hnth]]]. inversion H; subst; exact Hnth.
  - split; [discriminate|]. intros [xs [last [H _]]]; discriminate.
Qed.

Theorem rr_stream_finish_total stream others clock target order k :
  NoDup order -> In target order ->
  exists finish, rr_stream_finish stream others clock target order k = Some finish.
Proof.
  intros Hnd Hin.
  destruct (rr_fifo_every_stream_request_completes stream others clock target order
    (RoundRobinResource.rr_qnat clock) Hnd Hin ltac:(apply Qle_refl) k)
    as [finish [bound [_ [H _]]]].
  exists finish. apply rr_stream_finish_departure; exact H.
Qed.

Theorem rr_stream_credit_prefix stream others clock target order n finishes final k finish time :
  k < n ->
  rr_fifo (map stream (seq 0 n)) others clock target order = Some (finishes,final) ->
  nth_error finishes k = Some finish ->
  rr_stream_credit stream others clock target order k time = rr_completed_unit finish time.
Proof.
  intros Hk Hrun Hnth. unfold rr_stream_credit.
  rewrite (rr_stream_finish_prefix _ _ _ _ _ _ _ _ _ Hk Hrun), Hnth. reflexivity.
Qed.
Print Assumptions rr_stream_finish_prefix.
Print Assumptions rr_stream_finish_total.
Print Assumptions rr_stream_credit_prefix.

From WcetProof Require Import LRUnitService LRDiscreteService RoundRobinOwnerIdentity.

Lemma rr_service_extensional {A} (first second : A -> Q -> Q) ids time :
  (forall id, In id ids -> first id time = second id time) ->
  unit_service first ids time = unit_service second ids time.
Proof.
  induction ids as [|id rest IH]; intros H; simpl; [reflexivity|].
  rewrite (H id (or_introl eq_refl)), IH; [reflexivity|].
  intros x Hin. apply H; right; exact Hin.
Qed.

Lemma rr_owner_service_extensional {A} (first second : A -> Q -> Q)
    (size : A -> Q) theta rho base ids :
  (forall id time, In id ids -> first id time = second id time) ->
  lr_cycle_owner_service size first theta rho base ids ->
  lr_cycle_owner_service size second theta rho base ids.
Proof.
  intros Heq Howner cycle Hcycle [id [Hin Hp]].
  rewrite <- (Heq id _ Hin) in Hp.
  specialize (Howner cycle Hcycle ltac:(exists id; auto)).
  rewrite (rr_service_extensional first second ids _ ltac:(intros; apply Heq; assumption))
    in Howner. exact Howner.
Qed.

(* Catalogue alignment is an index/encoding condition, not a service premise.
   Once it holds, a proved finite-owner contract applies to the single stream
   credit function at ALL observation times, including after this prefix. *)
Theorem rr_stream_owner_from_catalogue stream others clock target order n finishes final
    events ids theta rho base :
  rr_fifo (map stream (seq 0 n)) others clock target order = Some (finishes,final) ->
  (forall id, In id ids -> exists finish,
    rr_lookup_finish id events = Some finish /\
    nth_error finishes id = Some finish /\ id < n) ->
  lr_cycle_owner_service (fun _ : nat => 1%Q) (rr_identity_credit events)
    theta rho base ids ->
  lr_cycle_owner_service (fun _ : nat => 1%Q)
    (rr_stream_credit stream others clock target order) theta rho base ids.
Proof.
  intros Hrun Halign Howner.
  eapply rr_owner_service_extensional; [|exact Howner].
  intros id time Hin.
  destruct (Halign id Hin) as [finish [Hlookup [Hnth Hlt]]].
  unfold rr_identity_credit. rewrite Hlookup.
  symmetry. eapply rr_stream_credit_prefix; eauto.
Qed.
Print Assumptions rr_stream_owner_from_catalogue.

Lemma rr_catalogue_index (events : list (nat * nat)) start id finish :
  map fst events = seq start (length events) ->
  In (id,finish) events ->
  nth_error (map snd events) (id-start) = Some finish /\
  start <= id < start + length events.
Proof.
  revert start. induction events as [|[head value] rest IH]; intros start E Hin;
    [contradiction|].
  cbn in E. injection E as Hhead Etail. subst head.
  destruct Hin as [H|Hin].
  - inversion H; subst. rewrite Nat.sub_diag. simpl. split; [reflexivity|lia].
  - destruct (IH (S start) Etail Hin) as [Hnth Hrange].
    replace (id-start) with (S (id-S start)) by lia.
    simpl. split; [exact Hnth|simpl; lia].
Qed.

From WcetProof Require Import RoundRobinGlobalCredits RoundRobinComposition
  RoundRobinPartitionExecution RoundRobinOwnerArrival LRHistory RoundRobinResource.

Lemma rr_all_events_finishes blocks grouped population :
  Forall2 (rr_block_covered population) blocks grouped ->
  Forall (fun b => length (rr_block_ids b) = length (rr_block_arrivals b)) blocks ->
  map snd (rr_all_events blocks grouped) = concat grouped.
Proof.
  intros Hcovered. induction Hcovered; intros Hsizes; simpl; [reflexivity|].
  inversion Hsizes; subst.
  destruct H as [Hlen _].
  rewrite map_app.
  destruct (rr_combine_projections (rr_block_ids x) y ltac:(lia)) as [_ E].
  rewrite E, IHHcovered; auto.
Qed.

Lemma rr_block_has_finishes population blocks grouped block :
  Forall2 (rr_block_covered population) blocks grouped -> In block blocks ->
  exists finishes, In (block,finishes) (combine blocks grouped).
Proof.
  intros H. induction H; intros Hin; [contradiction|].
  destruct Hin as [E|Hin].
  - subst x. exists y; simpl; auto.
  - destruct (IHForall2 Hin) as [fs Hfs]. exists fs; simpl; auto.
Qed.

(* A finite computed partition with stream-index IDs establishes service for
   its owners using the ONE continuing-stream function. Later arrivals never
   revise this function's observations for existing request identities. *)
Theorem rr_computed_stream_owner_contract stream n requests blocks others target order :
  NoDup order -> In target order -> lr_history_positive requests ->
  lr_history_partition (1/rr_qnat (length order)) requests = map rr_block_history blocks ->
  Forall (fun b => length (rr_block_ids b) = length (rr_block_arrivals b)) blocks ->
  concat (map rr_block_ids blocks) = seq 0 n ->
  rr_blocks_requests blocks = map stream (seq 0 n) ->
  forall block, In block blocks ->
    lr_cycle_owner_service (fun _ : nat => 1%Q)
      (rr_stream_credit stream others 0 target order)
      (rr_qnat (length order-1)) (1/rr_qnat (length order))
      (Z.of_nat (rr_block_base block)) (rr_block_ids block).
Proof.
  intros Hnd Hin Hp E Hsizes Hids Hrequests block Hblock.
  assert (Hunique : NoDup (concat (map rr_block_ids blocks))).
  { rewrite Hids. apply seq_NoDup. }
  destruct (rr_computed_full_owner_contract requests blocks others target order
    Hnd Hin Hp E Hsizes Hunique) as [grouped [final [Hrun [Hcovered Hcontracts]]]].
  assert (Hpair : exists finishes, In (block,finishes) (combine blocks grouped)).
  { eapply rr_block_has_finishes; eauto. }
  destruct Hpair as [finishes Hpair].
  set (events := rr_all_events blocks grouped).
  assert (Heventids : map fst events = seq 0 n).
  { unfold events. rewrite (rr_all_events_ids _ _ _ Hcovered Hsizes). exact Hids. }
  assert (Heventfinishes : map snd events = concat grouped).
  { unfold events. eapply rr_all_events_finishes; eauto. }
  assert (Hlength : length events = n).
  { pose proof (f_equal (@length nat) Heventids) as H. rewrite length_map, length_seq in H; exact H. }
  eapply rr_stream_owner_from_catalogue with (events:=events) (n:=n)
    (finishes:=concat grouped) (final:=final).
  - rewrite <- Hrequests. exact Hrun.
  - intros id Hid.
    destruct (rr_covered_member _ _ _ _ _ Hcovered Hpair) as [[Hlen _] _].
    pose proof Hsizes as Hsize. apply Forall_forall with (x:=block) in Hsize; [|exact Hblock].
    destruct (rr_combine_projections (rr_block_ids block) finishes ltac:(lia)) as [Hfst _].
    rewrite <- Hfst in Hid. apply in_map_iff in Hid as [[q f] [Heq Hlocal]].
    simpl in Heq; subst q.
    assert (Hglobal : In (id,f) events).
    { unfold events. eapply rr_all_events_contains; eauto. }
    destruct (rr_catalogue_index events 0 id f ltac:(rewrite Hlength; exact Heventids) Hglobal)
      as [Hnth Hrange].
    rewrite Nat.sub_0_r, Heventfinishes in Hnth.
    exists f; split.
    + apply rr_lookup_finish_member; [rewrite Heventids; apply seq_NoDup|exact Hglobal].
    + split; [exact Hnth|lia].
  - exact (Hcontracts block finishes Hpair).
Qed.
Print Assumptions rr_computed_stream_owner_contract.

From WcetProof Require Import LRCycleBusy LRCycleConverse LRIntervalDemand.

Theorem rr_arbitrary_maximal_stream_owner stream n requests blocks others target order lo hi :
  NoDup order -> In target order -> lr_history_positive requests ->
  lr_history_arrival_ordered requests -> lr_integer_arrivals requests ->
  (forall r, In r requests -> (1 <= lr_request_size r)%Q) ->
  lr_history_partition (1/rr_qnat (length order)) requests = map rr_block_history blocks ->
  Forall (fun b => length (rr_block_ids b) = length (rr_block_arrivals b)) blocks ->
  concat (map rr_block_ids blocks) = seq 0 n ->
  rr_blocks_requests blocks = map stream (seq 0 n) ->
  lr_cycle_maximal (1/rr_qnat (length order)) requests lo hi ->
  exists block, In block blocks /\ Z.of_nat (rr_block_base block) = lo /\
    lr_requests_between (inject_Z lo) (inject_Z hi) requests =
      map rr_unit_history_request (rr_block_arrivals block) /\
    lr_cycle_owner_service (fun _ : nat => 1%Q)
      (rr_stream_credit stream others 0 target order)
      (rr_qnat (length order-1)) (1/rr_qnat (length order)) lo (rr_block_ids block).
Proof.
  intros Hnd Hin Hp Ho Hint Hsizes E Hidsizes Hids Hrequests Hmax.
  assert (Hpop : 0 < length order).
  { destruct order; simpl in *; [contradiction|lia]. }
  assert (HN : (1 <= rr_qnat (length order))%Q).
  { change (rr_qnat 1 <= rr_qnat (length order))%Q. apply rr_qnat_le; lia. }
  assert (Hr : (0 < 1 / rr_qnat (length order))%Q).
  { apply Qlt_shift_div_l; lra. }
  assert (Hrate : (1 / rr_qnat (length order) <= 1)%Q).
  { apply Qle_shift_div_r; lra. }
  destruct (maximal_cycle_is_computed _ requests lo hi Hr Hrate Hp Ho Hint Hsizes Hmax)
    as [before [p [after [Epart [Hbase [Hend Howner]]]]]].
  assert (Hpin : In p (map rr_block_history blocks)).
  { rewrite <- E, Epart. apply in_or_app; right; left; reflexivity. }
  apply in_map_iff in Hpin as [block [Ep Hblock]]. subst p.
  assert (Ebase : Z.of_nat (rr_block_base block) = lo).
  { change (inject_Z (Z.of_nat (rr_block_base block)) == inject_Z lo)%Q in Hbase.
    assert (H1 : (Z.of_nat (rr_block_base block) <= lo)%Z).
    { rewrite Zle_Qle. rewrite Hbase. apply Qle_refl. }
    assert (H2 : (lo <= Z.of_nat (rr_block_base block))%Z).
    { rewrite Zle_Qle. rewrite Hbase. apply Qle_refl. } lia. }
  exists block; split; [exact Hblock|]. split; [exact Ebase|].
  split; [exact Howner|]. rewrite <- Ebase.
  eapply rr_computed_stream_owner_contract; eauto.
Qed.
Print Assumptions rr_arbitrary_maximal_stream_owner.
