(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Native ordinary-round observations and guards. Phase progression, issue
   capacity, decoded serial frontier and reservation guards are derived from
   the executable three-slot state and immutable source identity. No past or
   future compatible schedule is supplied and annotations need not be reachable.

   These local bridges do not yet construct a full PipelineObserved history.
   Counter interpretation premises in the prefix corollaries identify counters;
   they do not assert observed_wf, timestamps or an empty-start schedule. A
   nonempty entry needs a residual phase seed. Logical preparation rounds are
   distinct from LR elapsed time; two phase advances are not a WCET charge. *)
From Stdlib Require Import List Bool Arith Lia Sorting.Permutation.
From WcetProof Require Import RegisterIdentity MachineRoundCore MachineRoundOrdering MachineRoundPrefix MachineRoundOwnership
  MachineOwnership PipelineObserved MachineInstructions MachineRoundFacts MachineProgram
  MachineProgramOccurrences MachineProgramRetirement.
Import ListNotations.
Local Open Scope nat_scope.

Theorem machine_observed_execute_advances_memory model core prepared task :
  machine_prepare_round model core = RoundCoreSuccess prepared ->
  In (RoundActive task) (machine_round_slot_list (round_core_slots core)) ->
  round_core_task_phase task = RoundEX ->
  exists after,
    In (RoundActive after) (machine_round_slot_list (round_core_slots (machine_round_prepared_after prepared))) /\
    round_core_task_phase after = RoundMEM /\
    round_core_task_occurrence after = round_core_task_occurrence task.
Proof.
  intros Hp Hin Hphase. apply In_nth_error in Hin as [index Hslot].
  destruct (machine_round_prepare_advance_at _ _ _ _ _ Hp Hslot) as [output Hadvance].
  destruct (machine_round_advance_nonmem_active _ _ _ _ _ _ Hadvance ltac:(congruence))
    as [after [Hafter Ho]].
  pose proof (machine_round_active_advance_visible _ _ _ _ _ _ Hp Hslot Hadvance) as Hvisible.
  rewrite Hafter in Hvisible.
  destruct (machine_round_advance_active_shape _ _ _ _ _ _ _ Hadvance Hafter) as [_ Hphaseafter].
  rewrite Hphase in Hphaseafter.
  exists after. split; [eapply nth_error_In; exact Hvisible|auto].
Qed.

Theorem machine_observed_decode_two_round_retirement
    model core first service1 second service2 third task :
  machine_prepare_round model core = RoundCoreSuccess first ->
  machine_round_decoding model core = Some task ->
  machine_prepare_round model (machine_round_set_service (machine_round_prepared_after first) service1) =
    RoundCoreSuccess second ->
  machine_prepare_round model (machine_round_set_service (machine_round_prepared_after second) service2) =
    RoundCoreSuccess third ->
  In (round_core_task_occurrence task) (machine_round_observed_retires third).
Proof.
  intros Hfirst Hdecode Hsecond Hthird.
  destruct (machine_round_observed_decode_published _ _ _ _ Hfirst Hdecode) as [index [_ Hpublished]].
  assert (Hex : In (RoundActive (machine_round_task_decoded core task))
    (machine_round_slot_list (round_core_slots
      (machine_round_set_service (machine_round_prepared_after first) service1)))).
  { eapply nth_error_In; exact Hpublished. }
  destruct (machine_observed_execute_advances_memory _ _ _ _ Hsecond Hex eq_refl)
    as [after [Hin [Hmem Ho]]].
  apply (machine_round_observed_retire_source _ _ _ _ Hthird).
  exists after. split; [exact Hin|]. split; [exact Hmem|].
  rewrite Ho; reflexivity.
Qed.

Print Assumptions machine_observed_execute_advances_memory.
Print Assumptions machine_observed_decode_two_round_retirement.

Definition machine_observed_live_count core :=
  length (flat_map machine_round_slot_id (machine_round_slot_list (round_core_slots core))).

Lemma machine_observed_live_interval_count model core retired :
  machine_round_core_admitted model core = true -> machine_round_live_interval core retired ->
  machine_observed_live_count core = round_core_next_issue core - retired.
Proof.
  intros Hadmitted [Hbound Hinterval].
  assert (Hnodup : NoDup (flat_map machine_round_slot_id (machine_round_slot_list (round_core_slots core)))).
  { apply frame_nodupb_spec. unfold machine_round_core_admitted in Hadmitted.
    rewrite !andb_true_iff in Hadmitted; tauto. }
  assert (Hperm : Permutation
    (flat_map machine_round_slot_id (machine_round_slot_list (round_core_slots core)))
    (seq retired (round_core_next_issue core - retired))).
  { apply NoDup_Permutation; [exact Hnodup|apply seq_NoDup|].
    intros serial. rewrite <- machine_round_live_iff_ids,Hinterval,in_seq. lia. }
  pose proof (Permutation_length Hperm) as Hlength.
  rewrite length_seq in Hlength. exact Hlength.
Qed.

Lemma machine_observed_reuse_count core :
  (exists index, machine_round_reuse_index (round_core_slots core) = Some index) <->
  machine_observed_live_count core < 3.
Proof.
  unfold machine_observed_live_count.
  destruct (round_core_slots core) as [first second third].
  destruct first as [[|]|first]; destruct second as [[|]|second]; destruct third as [[|]|third];
    cbn [machine_round_slot_list round_core_slot0 round_core_slot1 round_core_slot2 flat_map
      machine_round_slot_id app length machine_round_reuse_index machine_round_find_slot
      machine_round_is_old_done]; split; try (intros; eexists; reflexivity); try lia;
    intros [index H]; discriminate.
Qed.

Theorem machine_observed_issue_guard model core retired :
  machine_round_core_admitted model core = true -> machine_round_live_interval core retired ->
  (exists index, machine_round_reuse_index (round_core_slots core) = Some index) <->
  round_core_next_issue core < retired + 3.
Proof.
  intros Hadmitted Hinterval. rewrite machine_observed_reuse_count.
  rewrite (machine_observed_live_interval_count _ _ _ Hadmitted Hinterval).
  destruct Hinterval as [Hbound _]. lia.
Qed.

Corollary machine_observed_issue_guard_matches_prefix model core retired history :
  machine_round_core_admitted model core = true -> machine_round_live_interval core retired ->
  observed_issued history = round_core_next_issue core -> observed_retired history = retired ->
  (exists index, machine_round_reuse_index (round_core_slots core) = Some index) <->
  observed_issue_enabled history = true.
Proof.
  intros Hadmitted Hinterval Hissued Hretired. unfold observed_issue_enabled.
  rewrite Nat.ltb_lt,Hissued,Hretired.
  eapply machine_observed_issue_guard; eauto.
Qed.

Print Assumptions machine_observed_issue_guard.
Print Assumptions machine_observed_issue_guard_matches_prefix.

Definition machine_observed_decoded_task task := match round_core_task_phase task with
| RoundEX | RoundMEM => true | _ => false end.
Definition machine_observed_decoded_live core serial := exists task,
  In (RoundActive task) (machine_round_slot_list (round_core_slots core)) /\
  machine_round_task_serial task = serial /\ machine_observed_decoded_task task = true.
Definition machine_observed_decoded_liveb core serial :=
  existsb (fun slot => match slot with
  | RoundReusable _ => false
  | RoundActive task => Nat.eqb (machine_round_task_serial task) serial &&
      machine_observed_decoded_task task end)
    (machine_round_slot_list (round_core_slots core)).

Lemma machine_observed_decoded_liveb_spec core serial :
  machine_observed_decoded_liveb core serial = true <-> machine_observed_decoded_live core serial.
Proof.
  unfold machine_observed_decoded_liveb,machine_observed_decoded_live.
  rewrite existsb_exists. split.
  - intros [[reuse|task] [Hin H]]; [discriminate|].
    apply andb_true_iff in H as [Hserial Hphase]. apply Nat.eqb_eq in Hserial. eauto.
  - intros [task [Hin [Hserial Hphase]]]. exists (RoundActive task). split; [exact Hin|].
    apply andb_true_iff. split; [now apply Nat.eqb_eq|exact Hphase].
Qed.

Lemma machine_observed_decoded_live_downward model core retired older younger :
  machine_round_core_admitted model core = true -> machine_round_ordered core ->
  machine_round_live_interval core retired -> retired <= older -> older <= younger ->
  machine_observed_decoded_live core younger -> machine_observed_decoded_live core older.
Proof.
  intros Hadmitted Hordered Hinterval Hlower Hle [later [Hinlater [Hlater Hphase]]].
  assert (Hyoungerlive : machine_round_live core younger) by (exists later; auto).
  destruct Hinterval as [Hbound Hinterval].
  pose proof (proj1 (Hinterval younger) Hyoungerlive) as Hrange.
  destruct (proj2 (Hinterval older) ltac:(lia)) as [earlier [Hinearlier Hearlier]].
  exists earlier. split; [exact Hinearlier|]. split; [exact Hearlier|].
  destruct (Nat.eq_dec older younger) as [Heq|Hne].
  - assert (earlier = later).
    { eapply machine_round_admitted_serial_unique; eauto. unfold machine_round_task_serial in *. congruence. }
    now subst earlier.
  - specialize (Hordered earlier later Hinearlier Hinlater).
    unfold machine_round_tasks_ordered in Hordered. rewrite Hearlier,Hlater in Hordered.
    specialize (Hordered ltac:(lia)).
    unfold machine_observed_decoded_task in *.
    destruct (round_core_task_phase earlier), (round_core_task_phase later);
      cbn [machine_round_phase_rank] in *; try discriminate; try lia; reflexivity.
Qed.

Lemma machine_observed_boolean_prefix (p : nat -> bool) lower count :
  (forall i j, lower <= i -> i <= j -> j < lower + count -> p j = true -> p i = true) ->
  exists size, size <= count /\ forall serial,
    lower <= serial -> serial < lower + count -> (p serial = true <-> serial < lower + size).
Proof.
  induction count as [|count IH]; intros Hdown.
  - exists 0. split; [lia|]. intros; lia.
  - destruct (p (lower + count)) eqn:Hlast.
    + exists (S count). split; [lia|]. intros serial Hlo Hhi. split; [lia|]. intros _.
      eapply Hdown with (j:=lower+count); eauto; lia.
    + destruct (IH ltac:(intros; eapply Hdown; eauto; lia)) as [size [Hsize Hprefix]].
      exists size. split; [lia|]. intros serial Hlo Hhi.
      destruct (Nat.eq_dec serial (lower+count)) as [->|Hne].
      * rewrite Hlast. split; [discriminate|lia].
      * apply Hprefix; lia.
Qed.

Definition machine_observed_decoded_interval core retired decoded :=
  retired <= decoded /\ decoded <= round_core_next_issue core /\
  forall serial, machine_observed_decoded_live core serial <-> retired <= serial /\ serial < decoded.

Theorem machine_observed_decoded_frontier_exists model core retired :
  machine_round_core_admitted model core = true -> machine_round_ordered core ->
  machine_round_live_interval core retired ->
  exists decoded, machine_observed_decoded_interval core retired decoded.
Proof.
  intros Hadmitted Hordered Hinterval.
  destruct Hinterval as [Hbound Hlive].
  destruct (machine_observed_boolean_prefix (machine_observed_decoded_liveb core)
    retired (round_core_next_issue core-retired)) as [size [Hsize Hprefix]].
  - intros i j Hlo Hle Hhi Hj. apply machine_observed_decoded_liveb_spec.
    apply machine_observed_decoded_liveb_spec in Hj.
    eapply machine_observed_decoded_live_downward; eauto. split; eauto.
  - exists (retired+size). split; [lia|]. split; [lia|]. intros serial. split.
    + intros Hdecoded.
      assert (Hserial : retired <= serial /\ serial < round_core_next_issue core).
      { apply Hlive. destruct Hdecoded as [task [Hin [Hid _]]]. exists task; auto. }
      split; [lia|]. apply (proj1 (Hprefix serial ltac:(lia) ltac:(lia))).
      now apply machine_observed_decoded_liveb_spec.
    + intros [Hlo Hhi]. apply machine_observed_decoded_liveb_spec.
      apply (proj2 (Hprefix serial ltac:(lia) ltac:(lia))). lia.
Qed.

Print Assumptions machine_observed_decoded_frontier_exists.

Theorem machine_observed_selected_di_frontier model core retired decoded index selected :
  machine_round_core_admitted model core = true -> machine_round_ordered core ->
  machine_round_live_interval core retired -> machine_observed_decoded_interval core retired decoded ->
  nth_error (machine_round_slot_list (round_core_slots core)) index = Some (RoundActive selected) ->
  round_core_task_phase selected = RoundDI ->
  machine_round_chosen (machine_round_decode_index (round_core_slots core)) index = true ->
  machine_round_task_serial selected = decoded.
Proof.
  intros Hadmitted Hordered [Hbound Hlive] [Hrd [Hdi Hdecoded]] Hslot Hphase Hchosen.
  pose proof (nth_error_In _ _ Hslot) as Hinselected.
  assert (Hselectedlive : machine_round_live core (machine_round_task_serial selected)).
  { exists selected. auto. }
  pose proof (proj1 (Hlive _) Hselectedlive) as Hselectedrange.
  assert (Hselected_ge : decoded <= machine_round_task_serial selected).
  { destruct (Nat.lt_ge_cases (machine_round_task_serial selected) decoded) as [Hlt|Hge]; [|exact Hge].
    destruct (proj2 (Hdecoded (machine_round_task_serial selected)) ltac:(lia)) as [other [Hinother [Hsame Hdone]]].
    assert (other = selected) by (eapply machine_round_admitted_serial_unique; eauto).
    subst other. unfold machine_observed_decoded_task in Hdone. rewrite Hphase in Hdone. discriminate. }
  destruct (Nat.eq_dec (machine_round_task_serial selected) decoded) as [Heq|Hneq]; [exact Heq|].
  destruct (proj2 (Hlive decoded) ltac:(lia)) as [oldest [Hinoldest Holdest]].
  assert (Hnotdone : machine_observed_decoded_task oldest = false).
  { destruct (machine_observed_decoded_task oldest) eqn:Hdone; [|reflexivity].
    exfalso. assert (Hbad : machine_observed_decoded_live core decoded) by (exists oldest; auto).
    apply Hdecoded in Hbad. lia. }
  assert (Holdestphase : round_core_task_phase oldest = RoundDI).
  { pose proof (Hordered oldest selected Hinoldest Hinselected) as Horder.
    unfold machine_round_tasks_ordered in Horder. rewrite Holdest in Horder.
    specialize (Horder ltac:(lia)). rewrite Hphase in Horder.
    unfold machine_observed_decoded_task in Hnotdone.
    destruct (round_core_task_phase oldest); cbn [machine_round_phase_rank] in *;
      try discriminate; try lia; reflexivity. }
  pose proof (machine_round_decode_selected_minimum _ _ _ _ Hslot Hchosen Hinoldest Holdestphase).
  rewrite Holdest in H. lia.
Qed.

Print Assumptions machine_observed_selected_di_frontier.

Definition machine_observed_resources_agree model core (resources : nat -> list nat) :=
  forall task instruction,
    In (RoundActive task) (machine_round_slot_list (round_core_slots core)) ->
    machine_round_instruction model (round_core_task_occurrence task) = Some instruction ->
    resources (machine_round_task_serial task) = machine_dependency_keys instruction.

Definition machine_program_resources program serial :=
  match nth_error (machine_program_code program) serial with
  | Some instruction => machine_dependency_keys instruction | None => [] end.

Theorem machine_program_source_resources_agree program parameters core :
  machine_program_occurrences_aligned program core ->
  machine_observed_resources_agree (machine_program_model program parameters) core
    (machine_program_resources program).
Proof.
  intros Haligned task instruction Hin Hi. unfold machine_program_resources.
  now rewrite (machine_program_aligned_instruction _ _ _ _ _ Haligned Hin Hi).
Qed.

Lemma machine_observed_reserved_key model core resources retired decoded key :
  machine_round_core_admitted model core = true ->
  machine_observed_resources_agree model core resources ->
  machine_observed_decoded_interval core retired decoded ->
  (In key (machine_round_reservations model core) <->
    exists serial, retired <= serial /\ serial < decoded /\ In key (resources serial)).
Proof.
  intros Hadmitted Hagree [_ [_ Hinterval]]. unfold machine_round_reservations.
  rewrite in_flat_map. split.
  - intros [[reuse|task] [Hin Hkey]]; [contradiction|].
    unfold machine_round_slot_reservations in Hkey.
    destruct (round_core_task_phase task) eqn:Hp; try contradiction;
      destruct (machine_round_instruction model (round_core_task_occurrence task)) as [instruction|] eqn:Hi;
      try contradiction.
    all: exists (machine_round_task_serial task); rewrite (Hagree _ _ Hin Hi);
      assert (Hdecoded : machine_observed_decoded_live core (machine_round_task_serial task)) by
        (exists task; repeat split; auto; unfold machine_observed_decoded_task; now rewrite Hp);
      apply Hinterval in Hdecoded; intuition.
  - intros [serial [Hlo [Hhi Hkey]]].
    destruct (proj2 (Hinterval serial) (conj Hlo Hhi)) as [task [Hin [Hserial Hphase]]].
    pose proof (machine_round_admitted_slots _ _ Hadmitted) as Hslots.
    apply forallb_forall with (x:=RoundActive task) in Hslots; [|exact Hin].
    change (machine_round_task_admitted model core task = true) in Hslots.
    destruct (machine_round_admitted_task_instruction _ _ _ Hslots) as [instruction Hi].
    exists (RoundActive task). split; [exact Hin|].
    pose proof (Hagree task instruction Hin Hi) as Hresources. rewrite Hserial in Hresources.
    rewrite Hresources in Hkey. unfold machine_round_slot_reservations.
    unfold machine_observed_decoded_task in Hphase.
    destruct (round_core_task_phase task); try discriminate; now rewrite Hi.
Qed.

Lemma machine_observed_conflict_spec resources older younger :
  observed_conflict resources older younger = true <->
  exists key, In key (resources older) /\ In key (resources younger).
Proof.
  unfold observed_conflict. rewrite existsb_exists. split.
  - intros [key [Hold Hnew]]. apply existsb_exists in Hnew as [other [Hnew Heq]].
    apply Nat.eqb_eq in Heq. subst other. eauto.
  - intros [key [Hold Hnew]]. exists key. split; [exact Hold|].
    apply existsb_exists. exists key. split; [exact Hnew|apply Nat.eqb_refl].
Qed.

Theorem machine_observed_dependency_guard model core resources retired decoded instruction :
  machine_round_core_admitted model core = true ->
  machine_observed_resources_agree model core resources ->
  machine_observed_decoded_interval core retired decoded ->
  resources decoded = machine_dependency_keys instruction ->
  (machine_round_dependencies_clear model core instruction = true <->
    forall serial, retired <= serial -> serial < decoded -> observed_conflict resources serial decoded = false).
Proof.
  intros Hadmitted Hagree Hinterval Hcurrent.
  unfold machine_round_dependencies_clear. rewrite forallb_forall. split.
  - intros Hclear serial Hlo Hhi. apply Bool.not_true_is_false. intros Hconflict.
    apply machine_observed_conflict_spec in Hconflict as [key [Hold Hnew]].
    rewrite Hcurrent in Hnew. specialize (Hclear key Hnew). apply negb_true_iff in Hclear.
    assert (Hreserved : In key (machine_round_reservations model core)).
    { apply (proj2 (machine_observed_reserved_key _ _ _ _ _ _ Hadmitted Hagree Hinterval)).
      exists serial. auto. }
    assert (Hexists : existsb (Nat.eqb key) (machine_round_reservations model core) = true).
    { apply existsb_exists. exists key. split; [exact Hreserved|apply Nat.eqb_refl]. }
    congruence.
  - intros Hfree key Hkey. apply negb_true_iff. apply Bool.not_true_is_false. intros Hex.
    apply existsb_exists in Hex as [other [Hin Heq]]. apply Nat.eqb_eq in Heq. subst other.
    apply (proj1 (machine_observed_reserved_key _ _ _ _ _ _ Hadmitted Hagree Hinterval)) in Hin
      as [serial [Hlo [Hhi Hold]]].
    assert (Hconflict : observed_conflict resources serial decoded = true).
    { apply machine_observed_conflict_spec. exists key. rewrite Hcurrent. auto. }
    specialize (Hfree serial Hlo Hhi). congruence.
Qed.

Corollary machine_observed_dependency_guard_matches_prefix model core resources retired decoded instruction history :
  machine_round_core_admitted model core = true ->
  machine_observed_resources_agree model core resources ->
  machine_observed_decoded_interval core retired decoded ->
  resources decoded = machine_dependency_keys instruction ->
  observed_retired history = retired -> observed_decoded history = decoded ->
  machine_round_dependencies_clear model core instruction = observed_reservations_free resources history.
Proof.
  intros Hadmitted Hagree Hinterval Hcurrent Hretired Hdecoded.
  apply Bool.eq_true_iff_eq. rewrite (machine_observed_dependency_guard _ _ _ _ _ _ Hadmitted Hagree Hinterval Hcurrent).
  unfold observed_reservations_free. rewrite Hretired,Hdecoded,forallb_forall.
  destruct Hinterval as [Hbound _]. split.
  - intros H serial Hin. apply negb_true_iff,H; apply in_seq in Hin; lia.
  - intros H serial Hlo Hhi. apply negb_true_iff,H,in_seq; lia.
Qed.

Print Assumptions machine_program_source_resources_agree.
Print Assumptions machine_observed_dependency_guard_matches_prefix.
