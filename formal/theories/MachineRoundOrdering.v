(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Ordinary pipeline ordering, derived from executable arbitration. This is a
   representation invariant for arbitrary annotations, not a reachability
   condition. Stage numbers below express order only; they are not WCET costs.
   Operand provenance and actual/calculated timing remain separate obligations. *)
From Stdlib Require Import List Bool Arith Lia.
From WcetProof Require Import RegisterIdentity MachineInstructions MachineRoundCore
  MachineRoundFacts MachineRoundStructure MachineRoundProgress MachineRoundPreservation.
Import ListNotations.
Local Open Scope nat_scope.

Definition machine_round_phase_rank phase := match phase with
| RoundMissFI => 0 | RoundDI => 1 | RoundEX => 2 | RoundMEM => 3 end.
Definition machine_round_task_serial task := occurrence_number (round_core_task_occurrence task).
Definition machine_round_tasks_ordered older younger :=
  machine_round_task_serial older < machine_round_task_serial younger ->
  machine_round_phase_rank (round_core_task_phase younger) <=
    machine_round_phase_rank (round_core_task_phase older).
Definition machine_round_ordered core := forall older younger,
  In (RoundActive older) (machine_round_slot_list (round_core_slots core)) ->
  In (RoundActive younger) (machine_round_slot_list (round_core_slots core)) ->
  machine_round_tasks_ordered older younger.
Definition machine_round_slot_orderb first second := match first,second with
| RoundActive older, RoundActive younger =>
    negb (machine_round_task_serial older <? machine_round_task_serial younger) ||
    (machine_round_phase_rank (round_core_task_phase younger) <=?
      machine_round_phase_rank (round_core_task_phase older))
| _,_ => true end.
Definition machine_round_orderedb core :=
  let slots := machine_round_slot_list (round_core_slots core) in
  forallb (fun first => forallb (machine_round_slot_orderb first) slots) slots.

Theorem machine_round_orderedb_spec core :
  machine_round_orderedb core = true <-> machine_round_ordered core.
Proof.
  unfold machine_round_orderedb, machine_round_ordered.
  rewrite forallb_forall. split.
  - intros H older younger Ho Hy.
    specialize (H _ Ho). apply forallb_forall with (x:=RoundActive younger) in H; [|exact Hy].
    cbn [machine_round_slot_orderb] in H. apply orb_true_iff in H as [H|H].
    + apply negb_true_iff in H. apply Nat.ltb_ge in H.
      unfold machine_round_tasks_ordered; lia.
    + apply Nat.leb_le in H. unfold machine_round_tasks_ordered; auto.
  - intros H first Hfirst. apply forallb_forall. intros second Hsecond.
    destruct first as [reuse|older]; destruct second as [reuse'|younger]; try reflexivity.
    cbn [machine_round_slot_orderb]. destruct (_ <? _) eqn:Hage; simpl; [|reflexivity].
    apply Nat.ltb_lt in Hage. apply Nat.leb_le. now apply H.
Qed.

Theorem machine_round_initial_ordered model registers entry :
  machine_round_ordered (machine_round_initial model registers entry).
Proof. intros older younger H. simpl in H. intuition discriminate. Qed.

Theorem machine_round_set_service_ordered core service :
  machine_round_ordered (machine_round_set_service core service) <-> machine_round_ordered core.
Proof. reflexivity. Qed.

Lemma machine_round_oldest_di_exact slots start selected age :
  machine_round_oldest_di slots start = Some (selected,age) ->
  exists offset task, selected = start + offset /\
    nth_error slots offset = Some (RoundActive task) /\
    round_core_task_phase task = RoundDI /\ machine_round_task_serial task = age.
Proof.
  revert start selected age. induction slots as [|slot slots IH]; intros start selected age H; [discriminate|].
  cbn [machine_round_oldest_di] in H.
  assert (L : machine_round_oldest_di slots (S start) = Some (selected,age) ->
    exists offset task, selected = start + offset /\
      nth_error (slot::slots) offset = Some (RoundActive task) /\
      round_core_task_phase task = RoundDI /\ machine_round_task_serial task = age).
  { intros Hl. destruct (IH _ _ _ Hl) as [offset [task [Hi [Hs [Hp Ha]]]]].
    exists (S offset),task. simpl. repeat split; auto; lia. }
  destruct slot as [reuse|task]; [now apply L|].
  destruct (round_core_task_phase task) eqn:Hp; try (now apply L).
  destruct (machine_round_oldest_di slots (S start)) as [[other otherage]|] eqn:Hl.
  - destruct (_ <=? _) eqn:Hle.
    + inversion H; subst. exists 0,task. simpl. repeat split; auto; lia.
    + apply L. exact H.
  - inversion H; subst. exists 0,task. simpl. repeat split; auto; lia.
Qed.

Lemma machine_round_oldest_di_minimum slots start selected age :
  machine_round_oldest_di slots start = Some (selected,age) ->
  forall task, In (RoundActive task) slots -> round_core_task_phase task = RoundDI ->
  age <= machine_round_task_serial task.
Proof.
  revert start selected age. induction slots as [|slot slots IH]; intros start selected age H task Hin Hp;
    [contradiction|].
  cbn [machine_round_oldest_di] in H. simpl in Hin.
  destruct slot as [reuse|head].
  - destruct Hin as [Hbad|Hin]; [discriminate|]. eapply IH; eauto.
  - destruct (round_core_task_phase head) eqn:Hhead;
      try (destruct Hin as [Heq|Hin]; [inversion Heq; subst; congruence|eapply IH; eauto]).
    destruct (machine_round_oldest_di slots (S start)) as [[other otherage]|] eqn:Hl.
    + destruct (_ <=? _) eqn:Hle; inversion H; subst selected age.
      * apply Nat.leb_le in Hle. destruct Hin as [Heq|Hin].
        -- inversion Heq; subst. reflexivity.
        -- specialize (IH _ _ _ Hl _ Hin Hp). unfold machine_round_task_serial in *; lia.
      * apply Nat.leb_gt in Hle. destruct Hin as [Heq|Hin].
        -- inversion Heq; subst. unfold machine_round_task_serial; lia.
        -- eapply IH; eauto.
    + inversion H; subst. destruct Hin as [Heq|Hin].
      * inversion Heq; subst. reflexivity.
      * pose proof (machine_round_oldest_di_none _ _ Hl) as Hnone.
        apply Forall_forall with (x:=RoundActive task) in Hnone; [|exact Hin].
        cbn [machine_round_is_phase] in Hnone. rewrite Hp in Hnone; discriminate.
Qed.

Theorem machine_round_decode_selected_minimum slots index selected other :
  nth_error (machine_round_slot_list slots) index = Some (RoundActive selected) ->
  machine_round_chosen (machine_round_decode_index slots) index = true ->
  In (RoundActive other) (machine_round_slot_list slots) ->
  round_core_task_phase other = RoundDI ->
  machine_round_task_serial selected <= machine_round_task_serial other.
Proof.
  intros Hslot Hchosen Hother Hp.
  unfold machine_round_decode_index in Hchosen.
  destruct (machine_round_oldest_di (machine_round_slot_list slots) 0) as [[chosen age]|] eqn:Hdi;
    [|discriminate].
  cbn [option_map fst machine_round_chosen] in Hchosen. apply Nat.eqb_eq in Hchosen.
  destruct (machine_round_oldest_di_exact _ _ _ _ Hdi) as [offset [task [Hi [Ht [_ Ha]]]]].
  simpl in Hi. subst chosen. subst offset. rewrite Hslot in Ht. inversion Ht; subst task.
  rewrite Ha. eapply machine_round_oldest_di_minimum; eauto.
Qed.

Lemma machine_round_advance_active_shape model core chosen index before output after :
  machine_round_advance_slot model core chosen index (RoundActive before) = RoundCoreSuccess output ->
  machine_round_output_slot output = RoundActive after ->
  round_core_task_occurrence after = round_core_task_occurrence before /\
  match round_core_task_phase before with
  | RoundMissFI => round_core_task_phase after = RoundDI
  | RoundDI => round_core_task_phase after = RoundDI \/
      (round_core_task_phase after = RoundEX /\ machine_round_chosen chosen index = true)
  | RoundEX => round_core_task_phase after = RoundMEM
  | RoundMEM => False end.
Proof.
  unfold machine_round_advance_slot.
  destruct (machine_round_instruction model (round_core_task_occurrence before)); [|discriminate].
  destruct (round_core_task_phase before) eqn:Hp.
  - intros H; inversion H; subst. simpl. intros Hafter; inversion Hafter; subst; auto.
  - destruct (machine_round_chosen chosen index && machine_round_dependencies_clear model core m) eqn:Hclear;
      intros H; inversion H; subst; simpl; intros Hafter; inversion Hafter; subst.
    + apply andb_true_iff in Hclear as [Hchosen _]. auto.
    + auto.
  - destruct (machine_eval_concrete _ _ _); [|discriminate].
    intros H; inversion H; subst. simpl. intros Hafter; inversion Hafter; subst; auto.
  - intros H; inversion H; subst; discriminate.
Qed.

Definition machine_round_survivor model core after := exists index before output,
  nth_error (machine_round_slot_list (round_core_slots core)) index = Some (RoundActive before) /\
  machine_round_advance_slot model core (machine_round_decode_index (round_core_slots core)) index
    (RoundActive before) = RoundCoreSuccess output /\
  machine_round_output_slot output = RoundActive after.

Lemma machine_round_survivors_ordered model core older younger :
  machine_round_ordered core ->
  machine_round_survivor model core older -> machine_round_survivor model core younger ->
  machine_round_tasks_ordered older younger.
Proof.
  intros Horder [i [before1 [out1 [Hi [H1 E1]]]]] [j [before2 [out2 [Hj [H2 E2]]]]].
  pose proof (machine_round_advance_active_shape _ _ _ _ _ _ _ H1 E1) as [O1 P1].
  pose proof (machine_round_advance_active_shape _ _ _ _ _ _ _ H2 E2) as [O2 P2].
  pose proof (nth_error_In _ _ Hi) as I1. pose proof (nth_error_In _ _ Hj) as I2.
  specialize (Horder _ _ I1 I2). unfold machine_round_tasks_ordered, machine_round_task_serial in *.
  rewrite O1,O2. intros Hage. specialize (Horder Hage).
  assert (Hminimum : machine_round_chosen (machine_round_decode_index (round_core_slots core)) j = true ->
    round_core_task_phase before1 = RoundDI -> False).
  { intros Hselected Hp. pose proof (machine_round_decode_selected_minimum _ _ _ _ Hj Hselected I1 Hp).
    unfold machine_round_task_serial in *; lia. }
  destruct (round_core_task_phase before1) eqn:Hp1;
    destruct (round_core_task_phase before2) eqn:Hp2;
    cbn [machine_round_phase_rank] in Horder; try lia; try contradiction;
    try (rewrite P1,P2; reflexivity);
    repeat match goal with
    | H : _ \/ _ |- _ => destruct H as [H|H]
    | H : _ /\ _ |- _ => destruct H
    end;
    repeat match goal with H : round_core_task_phase _ = _ |- _ => rewrite H end;
    cbn [machine_round_phase_rank]; try lia.
  all: exfalso; eapply Hminimum; eauto.
Qed.

Lemma machine_round_advance_survivor model core index slot output task :
  nth_error (machine_round_slot_list (round_core_slots core)) index = Some slot ->
  machine_round_advance_slot model core (machine_round_decode_index (round_core_slots core)) index slot =
    RoundCoreSuccess output ->
  machine_round_output_slot output = RoundActive task ->
  machine_round_survivor model core task.
Proof.
  intros Hslot Hadvance Hafter. destruct slot as [reuse|before].
  - inversion Hadvance; subst; discriminate.
  - exists index,before,output. auto.
Qed.

Lemma machine_round_survivor_age_phase model core task :
  machine_round_core_admitted model core = true ->
  machine_round_survivor model core task ->
  machine_round_task_serial task < round_core_next_issue core /\
  1 <= machine_round_phase_rank (round_core_task_phase task).
Proof.
  intros Hadmitted [index [before [output [Hslot [Hadvance Hafter]]]]].
  pose proof (machine_round_admitted_slots _ _ Hadmitted) as Hslots.
  apply forallb_forall with (x:=RoundActive before) in Hslots; [|eapply nth_error_In; exact Hslot].
  destruct (machine_round_task_admitted_pc _ _ _ Hslots) as [_ Hage].
  destruct (machine_round_advance_active_shape _ _ _ _ _ _ _ Hadvance Hafter) as [Hidentity Hphase].
  split; [unfold machine_round_task_serial; now rewrite Hidentity|].
  destruct (round_core_task_phase before); try contradiction;
    try (rewrite Hphase; simpl; lia).
  destruct Hphase as [->|[-> _]]; simpl; lia.
Qed.

Lemma machine_round_issue_active_shape model core issue task :
  machine_round_prepare_issue model core = RoundCoreSuccess issue ->
  machine_round_issue_slot issue = RoundActive task ->
  machine_round_task_serial task = round_core_next_issue core /\
  machine_round_phase_rank (round_core_task_phase task) <= 1.
Proof.
  unfold machine_round_prepare_issue.
  destruct (occurrence_pc (Some (InstructionOccurrence (round_core_next_issue core) (round_core_fetch_pc core))));
    [|discriminate].
  destruct (round_core_model_image model (round_core_fetch_pc core));
    [destruct (machine_round_instruction model (InstructionOccurrence (round_core_next_issue core) (round_core_fetch_pc core)));
      [|discriminate]|]; intros H; inversion H; subst; simpl; intros Htask; try discriminate.
  inversion Htask; subst. cbn [machine_round_task_serial round_core_task_occurrence occurrence_number round_core_task_phase].
  destruct (CacheLRU.cache_hit (round_core_cache core) (round_core_fetch_pc core)); simpl; auto.
Qed.

Lemma machine_round_publication_active_origin model core chosen issue first second third retirement task :
  In (RoundActive task) (machine_round_slot_list (round_core_slots (machine_round_prepared_after
    (machine_round_publish_preparation model core chosen issue first second third retirement)))) ->
  In (RoundActive task) [machine_round_output_slot first;machine_round_output_slot second;
    machine_round_output_slot third] \/ machine_round_issue_slot issue = RoundActive task.
Proof.
  cbn [machine_round_publish_preparation machine_round_prepared_after round_core_slots
    machine_round_slot_list round_core_slot0 round_core_slot1 round_core_slot2].
  destruct (machine_round_chosen chosen 0); destruct (machine_round_chosen chosen 1);
    destruct (machine_round_chosen chosen 2); simpl; tauto.
Qed.

Theorem machine_prepare_round_active_origin model core prepared task :
  machine_prepare_round model core = RoundCoreSuccess prepared ->
  In (RoundActive task) (machine_round_slot_list (round_core_slots (machine_round_prepared_after prepared))) ->
  machine_round_survivor model core task \/
  (machine_round_task_serial task = round_core_next_issue core /\
   machine_round_phase_rank (round_core_task_phase task) <= 1).
Proof.
  intros Hprepare Hin.
  destruct (machine_prepare_round_execution _ _ _ Hprepare)
    as [chosen [issue [first [second [third [retirement
      [Hchosen [Hissue [Hfirst [Hsecond [Hthird [Hretirement Hprepared]]]]]]]]]]]].
  rewrite Hprepared in Hin.
  destruct (machine_round_publication_active_origin _ _ _ _ _ _ _ _ _ Hin) as [Hold|Hfresh].
  - left. simpl in Hold. destruct Hold as [E|[E|[E|Hfalse]]]; [| | |contradiction].
    + eapply machine_round_advance_survivor with (index:=0); [reflexivity|exact Hfirst|exact E].
    + eapply machine_round_advance_survivor with (index:=1); [reflexivity|exact Hsecond|exact E].
    + eapply machine_round_advance_survivor with (index:=2); [reflexivity|exact Hthird|exact E].
  - right. destruct chosen.
    + eapply machine_round_issue_active_shape; eauto.
    + inversion Hissue; subst issue; discriminate.
Qed.

Theorem machine_prepare_round_preserves_ordering model core prepared :
  machine_prepare_round model core = RoundCoreSuccess prepared ->
  machine_round_ordered core ->
  machine_round_ordered (machine_round_prepared_after prepared).
Proof.
  intros Hprepare Hordered older younger Ho Hy.
  destruct (machine_prepare_round_inputs _ _ _ Hprepare) as [_ [Hadmitted _]].
  destruct (machine_prepare_round_active_origin _ _ _ _ Hprepare Ho) as [So|[Ao Po]];
    destruct (machine_prepare_round_active_origin _ _ _ _ Hprepare Hy) as [Sy|[Ay Py]].
  - eapply machine_round_survivors_ordered; eauto.
  - destruct (machine_round_survivor_age_phase _ _ _ Hadmitted So) as [Aold Pold].
    unfold machine_round_tasks_ordered; lia.
  - destruct (machine_round_survivor_age_phase _ _ _ Hadmitted Sy) as [Ayoung Pyoung].
    unfold machine_round_tasks_ordered; lia.
  - unfold machine_round_tasks_ordered; lia.
Qed.

Corollary machine_prepare_round_preserves_orderedb model core prepared :
  machine_prepare_round model core = RoundCoreSuccess prepared ->
  machine_round_orderedb core = true ->
  machine_round_orderedb (machine_round_prepared_after prepared) = true.
Proof.
  intros Hprepare Hordered. apply machine_round_orderedb_spec.
  eapply machine_prepare_round_preserves_ordering; [exact Hprepare|now apply machine_round_orderedb_spec].
Qed.

Lemma machine_round_at_most_one_member {A : Type} (items : list A) first second :
  length items <= 1 -> In first items -> In second items -> first = second.
Proof.
  destruct items as [|item items]; simpl; [tauto|].
  destruct items as [|item' items]; simpl; [intuition congruence|lia].
Qed.

Theorem machine_round_admitted_mem_unique model core first second :
  machine_round_core_admitted model core = true ->
  In (RoundActive first) (machine_round_slot_list (round_core_slots core)) ->
  In (RoundActive second) (machine_round_slot_list (round_core_slots core)) ->
  round_core_task_phase first = RoundMEM -> round_core_task_phase second = RoundMEM ->
  first = second.
Proof.
  intros Hadmitted Hfirst Hsecond Pfirst Psecond.
  assert (Hcount : length (filter (machine_round_is_phase RoundMEM)
    (machine_round_slot_list (round_core_slots core))) <= 1).
  { apply Nat.leb_le. unfold machine_round_core_admitted in Hadmitted.
    rewrite !andb_true_iff in Hadmitted. tauto. }
  assert (E : RoundActive first = RoundActive second).
  { eapply machine_round_at_most_one_member; [exact Hcount| |];
      apply filter_In; split; auto; cbn [machine_round_is_phase]; rewrite Pfirst || rewrite Psecond; reflexivity. }
  now inversion E.
Qed.

Theorem machine_round_mem_is_oldest model core retiring other :
  machine_round_core_admitted model core = true -> machine_round_ordered core ->
  In (RoundActive retiring) (machine_round_slot_list (round_core_slots core)) ->
  round_core_task_phase retiring = RoundMEM ->
  In (RoundActive other) (machine_round_slot_list (round_core_slots core)) ->
  machine_round_task_serial retiring <= machine_round_task_serial other.
Proof.
  intros Hadmitted Hordered Hretiring Hmem Hother.
  destruct (Nat.le_gt_cases (machine_round_task_serial retiring) (machine_round_task_serial other)); auto.
  specialize (Hordered _ _ Hother Hretiring H).
  rewrite Hmem in Hordered. destruct (round_core_task_phase other) eqn:Hphase;
    cbn [machine_round_phase_rank] in Hordered; try lia.
  pose proof (machine_round_admitted_mem_unique _ _ _ _ Hadmitted Hretiring Hother Hmem Hphase).
  subst; lia.
Qed.

Theorem machine_round_selected_decode_older_pending core index selected older :
  machine_round_ordered core ->
  nth_error (machine_round_slot_list (round_core_slots core)) index = Some (RoundActive selected) ->
  round_core_task_phase selected = RoundDI ->
  machine_round_chosen (machine_round_decode_index (round_core_slots core)) index = true ->
  In (RoundActive older) (machine_round_slot_list (round_core_slots core)) ->
  machine_round_task_serial older < machine_round_task_serial selected ->
  round_core_task_phase older = RoundEX \/ round_core_task_phase older = RoundMEM.
Proof.
  intros Hordered Hselected Pselected Hchosen Holder Hage.
  assert (Iselected : In (RoundActive selected) (machine_round_slot_list (round_core_slots core)))
    by (eapply nth_error_In; exact Hselected).
  specialize (Hordered _ _ Holder Iselected Hage). rewrite Pselected in Hordered.
  destruct (round_core_task_phase older) eqn:Hphase; auto.
  - cbn [machine_round_phase_rank] in Hordered; lia.
  - pose proof (machine_round_decode_selected_minimum _ _ _ _ Hselected Hchosen Holder Hphase). lia.
Qed.

Definition machine_round_ordered_representation_wf model core :=
  machine_round_representation_wf model core /\ machine_round_ordered core.

Theorem machine_round_initial_ordered_representation_wf model registers entry :
  machine_round_file_admitted registers = true ->
  machine_round_ordered_representation_wf model (machine_round_initial model registers entry).
Proof.
  intros Hfile. split; [now apply machine_round_initial_representation_wf|apply machine_round_initial_ordered].
Qed.

Theorem machine_prepare_round_ordered_representation_wf model core prepared :
  machine_round_ordered_representation_wf model core ->
  machine_prepare_round model core = RoundCoreSuccess prepared ->
  machine_round_ordered_representation_wf model (machine_round_prepared_after prepared).
Proof.
  intros [Hrepresentation Hordered] Hprepare. split.
  - eapply machine_prepare_round_representation_wf; eauto.
  - eapply machine_prepare_round_preserves_ordering; eauto.
Qed.

Print Assumptions machine_round_orderedb_spec.
Print Assumptions machine_round_decode_selected_minimum.
Print Assumptions machine_prepare_round_preserves_ordering.
Print Assumptions machine_prepare_round_preserves_orderedb.
Print Assumptions machine_round_mem_is_oldest.
Print Assumptions machine_round_selected_decode_older_pending.
Print Assumptions machine_prepare_round_ordered_representation_wf.

