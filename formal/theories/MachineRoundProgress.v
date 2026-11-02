(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Logical progress of the executable ordinary core. Stage work is a natural
   well-founded measure, not an instruction timing constant or an LR charge.
   Successful preparation drains existing work or admits at most four units of
   new stage work. The result applies to arbitrary admitted representations;
   it assumes no supplied schedule, reachability, or completed LR request. *)
From Stdlib Require Import List Bool Arith Lia.
From WcetProof Require Import RegisterIdentity MachineInstructions MachineRoundCore
  MachineRoundFacts MachineRoundStructure.
Import ListNotations.
Local Open Scope nat_scope.

Definition machine_round_slot_work slot := match slot with
| RoundReusable _ => 0
| RoundActive task => match round_core_task_phase task with
  | RoundMissFI => 4 | RoundDI => 3 | RoundEX => 2 | RoundMEM => 1 end end.
Definition machine_round_work core :=
  machine_round_slot_work (round_core_slot0 (round_core_slots core)) +
  machine_round_slot_work (round_core_slot1 (round_core_slots core)) +
  machine_round_slot_work (round_core_slot2 (round_core_slots core)).
Definition machine_round_slot_waiting slot := match slot with
| RoundReusable _ => True | RoundActive task => round_core_task_phase task = RoundDI end.

Lemma machine_round_advance_work model core chosen index slot output :
  machine_round_advance_slot model core chosen index slot = RoundCoreSuccess output ->
  machine_round_slot_work (machine_round_output_slot output) <= machine_round_slot_work slot.
Proof.
  destruct slot as [reuse|task]; [intros H; inversion H; reflexivity|].
  unfold machine_round_advance_slot.
  destruct (machine_round_instruction model (round_core_task_occurrence task)); [|discriminate].
  destruct (round_core_task_phase task) eqn:Hphase;
    try destruct (machine_round_chosen chosen index && machine_round_dependencies_clear model core m);
    try destruct (machine_eval_concrete _ _ _); try discriminate;
    intros H; inversion H; cbn [machine_round_output_slot machine_round_slot_work
      machine_round_task_phase_set machine_round_task_decoded machine_round_task_executed
      round_core_task_phase]; rewrite ?Hphase; lia.
Qed.

Lemma machine_round_equal_work_waiting model core chosen index slot output :
  machine_round_advance_slot model core chosen index slot = RoundCoreSuccess output ->
  machine_round_slot_work (machine_round_output_slot output) = machine_round_slot_work slot ->
  machine_round_slot_waiting slot.
Proof.
  destruct slot as [reuse|task]; [easy|].
  unfold machine_round_advance_slot.
  destruct (machine_round_instruction model (round_core_task_occurrence task)); [|discriminate].
  destruct (round_core_task_phase task) eqn:Hphase;
    try destruct (machine_round_chosen chosen index && machine_round_dependencies_clear model core m);
    try destruct (machine_eval_concrete _ _ _); try discriminate;
    intros H; inversion H; cbn [machine_round_output_slot machine_round_slot_work
      machine_round_task_phase_set machine_round_task_decoded machine_round_task_executed
      round_core_task_phase machine_round_slot_waiting]; rewrite ?Hphase; intuition discriminate.
Qed.

Lemma machine_round_waiting_reservations model slot :
  machine_round_slot_waiting slot -> machine_round_slot_reservations model slot = [].
Proof. destruct slot as [reuse|task]; [reflexivity|]. intros H. unfold machine_round_slot_reservations. now rewrite H. Qed.

Lemma machine_round_no_reservations_clear model core instruction :
  machine_round_reservations model core = [] ->
  machine_round_dependencies_clear model core instruction = true.
Proof.
  intros H. unfold machine_round_dependencies_clear. rewrite H.
  induction (machine_dependency_keys instruction); simpl; auto.
Qed.

Lemma machine_round_oldest_di_cons slot slots start selected age :
  machine_round_oldest_di (slot::slots) start = Some (selected,age) ->
  (exists task, slot = RoundActive task /\ round_core_task_phase task = RoundDI /\ selected = start) \/
  machine_round_oldest_di slots (S start) = Some (selected,age).
Proof.
  cbn [machine_round_oldest_di]. destruct slot as [reuse|task]; [auto|].
  destruct (round_core_task_phase task) eqn:Hp; try auto.
  destruct (machine_round_oldest_di slots (S start)) as [[other otherage]|] eqn:Hl.
  - destruct (occurrence_number (round_core_task_occurrence task) <=? otherage).
    + intros H; inversion H; subst. left; exists task; auto.
    + auto.
  - intros H; inversion H; subst. left; exists task; auto.
Qed.

Lemma machine_round_oldest_di_selected slots start selected age :
  machine_round_oldest_di slots start = Some (selected,age) ->
  exists offset task, selected = start + offset /\
    nth_error slots offset = Some (RoundActive task) /\ round_core_task_phase task = RoundDI.
Proof.
  revert start selected age. induction slots as [|slot slots IH]; intros start selected age H; [discriminate|].
  destruct (machine_round_oldest_di_cons _ _ _ _ _ H) as [[task [-> [Hp ->]]]|Hlater].
  - exists 0,task. simpl. auto.
  - destruct (IH _ _ _ Hlater) as [offset [task [Hindex [Hslot Hp]]]].
    exists (S offset),task. simpl. repeat split; auto; lia.
Qed.

Lemma machine_round_oldest_di_none slots start :
  machine_round_oldest_di slots start = None ->
  Forall (fun slot => machine_round_is_phase RoundDI slot = false) slots.
Proof.
  revert start. induction slots as [|slot slots IH]; intros start H; [constructor|].
  destruct slot as [reuse|task]; cbn [machine_round_oldest_di] in H.
  - constructor; [reflexivity|eapply IH; exact H].
  - destruct (round_core_task_phase task) eqn:Hp;
      try (constructor; [cbn [machine_round_is_phase]; rewrite Hp; reflexivity|eapply IH; exact H]).
    destruct (machine_round_oldest_di slots (S start)) as [[other age]|]; [destruct (_ <=? _)|]; discriminate.
Qed.

Lemma machine_round_no_di_waiting_zero slot :
  machine_round_slot_waiting slot -> machine_round_is_phase RoundDI slot = false ->
  machine_round_slot_work slot = 0.
Proof.
  destruct slot as [reuse|task]; [reflexivity|].
  intros Hp. unfold machine_round_is_phase; rewrite Hp; discriminate.
Qed.

Lemma machine_round_selected_clear_decreases model core index task output :
  machine_round_decode_index (round_core_slots core) = Some index ->
  round_core_task_phase task = RoundDI ->
  machine_round_reservations model core = [] ->
  machine_round_advance_slot model core (machine_round_decode_index (round_core_slots core)) index
    (RoundActive task) = RoundCoreSuccess output ->
  machine_round_slot_work (machine_round_output_slot output) < machine_round_slot_work (RoundActive task).
Proof.
  intros Hindex Hphase Hreservations. unfold machine_round_advance_slot.
  destruct (machine_round_instruction model (round_core_task_occurrence task)) as [instruction|]; [|discriminate].
  rewrite Hphase,Hindex. unfold machine_round_chosen. rewrite Nat.eqb_refl.
  rewrite (machine_round_no_reservations_clear _ _ _ Hreservations).
  intros H; inversion H. cbn [machine_round_output_slot machine_round_slot_work machine_round_task_decoded round_core_task_phase].
  rewrite Hphase; lia.
Qed.

Theorem machine_round_advance_three_progress model core first second third :
  machine_round_advance_slot model core (machine_round_decode_index (round_core_slots core)) 0
    (round_core_slot0 (round_core_slots core)) = RoundCoreSuccess first ->
  machine_round_advance_slot model core (machine_round_decode_index (round_core_slots core)) 1
    (round_core_slot1 (round_core_slots core)) = RoundCoreSuccess second ->
  machine_round_advance_slot model core (machine_round_decode_index (round_core_slots core)) 2
    (round_core_slot2 (round_core_slots core)) = RoundCoreSuccess third ->
  0 < machine_round_work core ->
  machine_round_slot_work (machine_round_output_slot first) +
  machine_round_slot_work (machine_round_output_slot second) +
  machine_round_slot_work (machine_round_output_slot third) < machine_round_work core.
Proof.
  intros Hfirst Hsecond Hthird Hpositive.
  pose proof (machine_round_advance_work _ _ _ _ _ _ Hfirst) as H0.
  pose proof (machine_round_advance_work _ _ _ _ _ _ Hsecond) as H1.
  pose proof (machine_round_advance_work _ _ _ _ _ _ Hthird) as H2.
  unfold machine_round_work in *.
  destruct (Nat.lt_ge_cases
    (machine_round_slot_work (machine_round_output_slot first) +
     machine_round_slot_work (machine_round_output_slot second) +
     machine_round_slot_work (machine_round_output_slot third))
    (machine_round_slot_work (round_core_slot0 (round_core_slots core)) +
     machine_round_slot_work (round_core_slot1 (round_core_slots core)) +
     machine_round_slot_work (round_core_slot2 (round_core_slots core)))) as [Hlt|Hnot]; [exact Hlt|].
  exfalso.
  assert (E0 : machine_round_slot_work (machine_round_output_slot first) =
    machine_round_slot_work (round_core_slot0 (round_core_slots core))) by lia.
  assert (E1 : machine_round_slot_work (machine_round_output_slot second) =
    machine_round_slot_work (round_core_slot1 (round_core_slots core))) by lia.
  assert (E2 : machine_round_slot_work (machine_round_output_slot third) =
    machine_round_slot_work (round_core_slot2 (round_core_slots core))) by lia.
  pose proof (machine_round_equal_work_waiting _ _ _ _ _ _ Hfirst E0) as W0.
  pose proof (machine_round_equal_work_waiting _ _ _ _ _ _ Hsecond E1) as W1.
  pose proof (machine_round_equal_work_waiting _ _ _ _ _ _ Hthird E2) as W2.
  assert (Hreservations : machine_round_reservations model core = []).
  { unfold machine_round_reservations,machine_round_slot_list. cbn [flat_map].
    rewrite (machine_round_waiting_reservations _ _ W0),
      (machine_round_waiting_reservations _ _ W1),(machine_round_waiting_reservations _ _ W2). reflexivity. }
  destruct (machine_round_oldest_di (machine_round_slot_list (round_core_slots core)) 0)
    as [[selected age]|] eqn:Hselected.
  - assert (Hdecode : machine_round_decode_index (round_core_slots core) = Some selected).
    { unfold machine_round_decode_index. now rewrite Hselected. }
    destruct (machine_round_oldest_di_selected _ _ _ _ Hselected)
      as [offset [task [Hindex [Hslot Hp]]]]. simpl in Hindex; subst selected.
    destruct offset as [|[|[|offset]]]; cbn [machine_round_slot_list nth_error] in Hslot; try discriminate.
    + injection Hslot as Hslot. rewrite Hslot in Hfirst,E0.
      pose proof (machine_round_selected_clear_decreases _ _ _ _ _ Hdecode Hp Hreservations Hfirst). lia.
    + injection Hslot as Hslot. rewrite Hslot in Hsecond,E1.
      pose proof (machine_round_selected_clear_decreases _ _ _ _ _ Hdecode Hp Hreservations Hsecond). lia.
    + injection Hslot as Hslot. rewrite Hslot in Hthird,E2.
      pose proof (machine_round_selected_clear_decreases _ _ _ _ _ Hdecode Hp Hreservations Hthird). lia.
    + destruct offset; discriminate.
  - pose proof (machine_round_oldest_di_none _ _ Hselected) as Hnone.
    inversion Hnone as [|? ? N0 Hrest]; subst.
    inversion Hrest as [|? ? N1 Hrest']; subst.
    inversion Hrest' as [|? ? N2 Hnil]; subst.
    pose proof (machine_round_no_di_waiting_zero _ W0 N0).
    pose proof (machine_round_no_di_waiting_zero _ W1 N1).
    pose proof (machine_round_no_di_waiting_zero _ W2 N2). lia.
Qed.

Lemma machine_round_issue_work model core issue :
  machine_round_prepare_issue model core = RoundCoreSuccess issue ->
  machine_round_slot_work (machine_round_issue_slot issue) <=
    match machine_round_issue_occurrence issue with Some _ => 4 | None => 0 end.
Proof.
  unfold machine_round_prepare_issue.
  destruct (occurrence_pc (Some (InstructionOccurrence (round_core_next_issue core) (round_core_fetch_pc core)))); [|discriminate].
  destruct (round_core_model_image model (round_core_fetch_pc core));
    [destruct (machine_round_instruction model (InstructionOccurrence (round_core_next_issue core) (round_core_fetch_pc core))); [|discriminate]|];
    intros H; inversion H; cbn [machine_round_issue_slot machine_round_issue_occurrence machine_round_slot_work round_core_task_phase];
    try destruct (CacheLRU.cache_hit (round_core_cache core) (round_core_fetch_pc core)); lia.
Qed.

Lemma machine_round_publication_work model core chosen issue first second third retirement :
  machine_round_work (machine_round_prepared_after
    (machine_round_publish_preparation model core chosen issue first second third retirement)) <=
  machine_round_slot_work (machine_round_output_slot first) +
  machine_round_slot_work (machine_round_output_slot second) +
  machine_round_slot_work (machine_round_output_slot third) +
  machine_round_slot_work (machine_round_issue_slot issue).
Proof.
  unfold machine_round_work,machine_round_publish_preparation.
  destruct chosen as [[|[|[|index]]]|];
    cbn [machine_round_prepared_after round_core_slots round_core_slot0 round_core_slot1 round_core_slot2
      machine_round_chosen Nat.eqb]; lia.
Qed.

Theorem machine_prepare_round_work_bound model core prepared :
  machine_prepare_round model core = RoundCoreSuccess prepared ->
  machine_round_work (machine_round_prepared_after prepared) +
    (if machine_round_work core =? 0 then 0 else 1) <=
  machine_round_work core + 4 *
    (round_core_next_issue (machine_round_prepared_after prepared) - round_core_next_issue core).
Proof.
  intros Hprepare.
  destruct (machine_prepare_round_execution _ _ _ Hprepare)
    as [chosen [issue [first [second [third [retirement
      [Hchosen [Hissue [Hfirst [Hsecond [Hthird [Hretirement Hprepared]]]]]]]]]]]].
  pose proof (machine_round_advance_work _ _ _ _ _ _ Hfirst) as H0.
  pose proof (machine_round_advance_work _ _ _ _ _ _ Hsecond) as H1.
  pose proof (machine_round_advance_work _ _ _ _ _ _ Hthird) as H2.
  pose proof (machine_round_advance_three_progress _ _ _ _ _ Hfirst Hsecond Hthird) as Hstrict.
  pose proof (machine_round_publication_work model core chosen issue first second third retirement) as Hpublish.
  rewrite <- Hprepared in Hpublish.
  assert (Hissuework : machine_round_slot_work (machine_round_issue_slot issue) <=
    match machine_round_issue_occurrence issue with Some _ => 4 | None => 0 end).
  { destruct chosen; [eapply machine_round_issue_work; exact Hissue|inversion Hissue; reflexivity]. }
  assert (Hnext : round_core_next_issue (machine_round_prepared_after prepared) =
    match machine_round_issue_occurrence issue with
    | Some _ => S (round_core_next_issue core) | None => round_core_next_issue core end).
  { rewrite Hprepared; reflexivity. }
  assert (Hsum : machine_round_slot_work (machine_round_output_slot first) +
    machine_round_slot_work (machine_round_output_slot second) +
    machine_round_slot_work (machine_round_output_slot third) <= machine_round_work core).
  { unfold machine_round_work; lia. }
  rewrite Hnext.
  destruct (machine_round_issue_occurrence issue);
    destruct (machine_round_work core =? 0) eqn:Hwork;
    [apply Nat.eqb_eq in Hwork|apply Nat.eqb_neq in Hwork|
     apply Nat.eqb_eq in Hwork|apply Nat.eqb_neq in Hwork]; lia.
Qed.

Corollary machine_prepare_round_no_issue_progress model core prepared :
  machine_prepare_round model core = RoundCoreSuccess prepared ->
  round_core_next_issue (machine_round_prepared_after prepared) = round_core_next_issue core ->
  0 < machine_round_work core ->
  machine_round_work (machine_round_prepared_after prepared) < machine_round_work core.
Proof.
  intros Hprepare Hnext Hpositive.
  pose proof (machine_prepare_round_work_bound _ _ _ Hprepare) as Hbound.
  rewrite Hnext,Nat.sub_diag in Hbound.
  assert (Hzero : (machine_round_work core =? 0) = false) by (apply Nat.eqb_neq; lia).
  rewrite Hzero in Hbound; lia.
Qed.

Corollary machine_prepare_round_work_increase model core prepared :
  machine_prepare_round model core = RoundCoreSuccess prepared ->
  machine_round_work (machine_round_prepared_after prepared) <= machine_round_work core + 4.
Proof.
  intros Hprepare. pose proof (machine_prepare_round_work_bound _ _ _ Hprepare) as Hbound.
  destruct (machine_prepare_round_issue_counter _ _ _ Hprepare) as [Hnext|Hnext]; rewrite Hnext in Hbound;
    destruct (machine_round_work core =? 0); lia.
Qed.

Theorem machine_round_work_zero core :
  machine_round_work core = 0 <->
  forallb (fun slot => match slot with RoundReusable _ => true | RoundActive _ => false end)
    (machine_round_slot_list (round_core_slots core)) = true.
Proof.
  destruct core as [registers pc [first second third] next request cache service].
  unfold machine_round_work,machine_round_slot_list; simpl.
  destruct first as [reuse0|task0]; destruct second as [reuse1|task1]; destruct third as [reuse2|task2];
    cbn [machine_round_slot_work forallb];
    try destruct (round_core_task_phase task0); try destruct (round_core_task_phase task1);
    try destruct (round_core_task_phase task2); simpl; intuition discriminate.
Qed.

Theorem machine_round_work_zero_reuse core :
  machine_round_work core = 0 ->
  exists index, machine_round_reuse_index (round_core_slots core) = Some index.
Proof.
  intros H. apply machine_round_work_zero in H.
  destruct core as [registers pc [first second third] next request cache service].
  cbn [round_core_slots machine_round_slot_list round_core_slot0 round_core_slot1 round_core_slot2 forallb] in H |- *.
  destruct first as [reuse0|task0]; destruct second as [reuse1|task1]; destruct third as [reuse2|task2];
    simpl in H; try discriminate.
  destruct reuse0,reuse1,reuse2; eexists; reflexivity.
Qed.

Theorem machine_round_work_set_service core service :
  machine_round_work (machine_round_set_service core service) = machine_round_work core.
Proof. reflexivity. Qed.

Print Assumptions machine_prepare_round_work_bound.
Print Assumptions machine_prepare_round_no_issue_progress.
Print Assumptions machine_round_work_zero_reuse.
