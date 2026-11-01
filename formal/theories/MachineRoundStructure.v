(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Structural preservation for successful executable three-slot preparation.
   The proof projects only phases and immutable occurrence identities. It
   quantifies over every admitted incoming core, without a reachability or
   successor-admission premise. Numeric value preservation is separate. *)
From Stdlib Require Import List Bool Arith Lia.
From WcetProof Require Import RegisterIdentity MachineOwnership MachineInstructions MachineRoundCore MachineRoundFacts.
Import ListNotations.
Local Open Scope nat_scope.

Inductive round_structure_slot :=
| StructureReady | StructureDone
| StructureActive (phase : machine_round_phase) (serial : nat).
Definition round_structure_view slot := match slot with
| RoundReusable RoundReady => StructureReady
| RoundReusable RoundOldDone => StructureDone
| RoundActive task => StructureActive (round_core_task_phase task)
    (occurrence_number (round_core_task_occurrence task)) end.
Definition round_structure_id slot := match slot with
| StructureActive _ serial => [serial] | _ => [] end.
Definition round_structure_phase phase slot := match slot with
| StructureActive other _ => machine_round_phase_eqb other phase | _ => false end.
Definition round_structure_done slot := match slot with StructureDone => true | _ => false end.
Definition round_structure_ready slot := match slot with StructureReady => true | _ => false end.
Definition round_structure_wf next slots :=
  forallb (fun serial => serial <? next) (flat_map round_structure_id slots) &&
  frame_nodupb (flat_map round_structure_id slots) &&
  (length (filter (round_structure_phase RoundMissFI) slots) <=? 1) &&
  (length (filter (round_structure_phase RoundEX) slots) <=? 1) &&
  (length (filter (round_structure_phase RoundMEM) slots) <=? 1) &&
  (length (filter round_structure_done slots) <=? 1).
Fixpoint round_structure_find (predicate : round_structure_slot -> bool)
    (slots : list round_structure_slot) (index : nat) := match slots with
| [] => None
| slot :: rest => if predicate slot then Some index else round_structure_find predicate rest (S index) end.
Definition round_structure_reuse slots :=
  match round_structure_find round_structure_done slots 0 with
  | Some index => Some index
  | None => round_structure_find round_structure_ready slots 0 end.
Definition round_structure_advance selected index clear slot := match slot with
| StructureActive RoundMissFI serial => StructureActive RoundDI serial
| StructureActive RoundDI serial =>
    if machine_round_chosen selected index && clear
    then StructureActive RoundEX serial else slot
| StructureActive RoundEX serial => StructureActive RoundMEM serial
| StructureActive RoundMEM _ => StructureDone
| _ => slot end.
Definition round_structure_issue (next : nat) (issued hit : bool) :=
  if issued then StructureActive (if hit then RoundDI else RoundMissFI) next else StructureReady.
Definition round_structure_replace reuse index (issue advanced : round_structure_slot) :=
  if machine_round_chosen reuse index then issue else advanced.
Definition round_structure_after next first second third selected c0 c1 c2 issued hit :=
  let reuse := round_structure_reuse [first;second;third] in
  let issue := round_structure_issue next issued hit in
  [round_structure_replace reuse 0 issue (round_structure_advance selected 0 c0 first);
   round_structure_replace reuse 1 issue (round_structure_advance selected 1 c1 second);
   round_structure_replace reuse 2 issue (round_structure_advance selected 2 c2 third)].

(* Finite slot and resource cases only. Unbounded occurrence identities remain
   symbolic and their freshness is discharged arithmetically. Arbitration may
   choose any one decode slot; its oldest-first policy is not needed here. *)
Ltac round_structure_solve_case selected issued hit c0 c1 c2 :=
  cbv beta iota zeta delta [round_structure_wf round_structure_reuse round_structure_find
      round_structure_id round_structure_phase round_structure_done round_structure_ready
      machine_round_phase_eqb flat_map app filter length frame_nodupb forallb existsb] in *;
    cbn [Nat.eqb Nat.leb andb orb negb] in *;
    try discriminate;
    intros Hwf Hfresh;
    rewrite ?andb_false_r in Hwf; try discriminate;
    (destruct issued; [destruct hit|]);
    cbv beta iota zeta delta [round_structure_wf round_structure_after round_structure_reuse round_structure_find
      round_structure_id round_structure_phase round_structure_done round_structure_ready
      round_structure_replace round_structure_issue round_structure_advance
      machine_round_phase_eqb
      flat_map app filter length frame_nodupb forallb existsb] in *;
    tryif (match goal with |- context [machine_round_chosen selected _] => idtac end)
      then destruct selected as [[|[|[|index]]]|] else idtac;
    cbv beta iota zeta delta [machine_round_chosen] in *;
    cbn [Nat.eqb Nat.leb andb orb negb] in *;
    try (specialize (Hfresh eq_refl); discriminate);
    try (match goal with |- context [c0] => destruct c0 end);
    try (match goal with |- context [c1] => destruct c1 end);
    try (match goal with |- context [c2] => destruct c2 end);
    cbv beta iota zeta delta [round_structure_id round_structure_phase round_structure_done
      machine_round_phase_eqb flat_map app filter length frame_nodupb forallb existsb] in *;
    cbn [Nat.eqb Nat.leb andb orb negb] in *;
    rewrite ?andb_true_iff,?negb_true_iff,?orb_false_iff,?Nat.eqb_neq,?Nat.ltb_lt in *;
    repeat rewrite andb_true_iff in *;
    repeat rewrite negb_true_iff in *;
    repeat rewrite orb_false_iff in *;
    repeat rewrite Nat.eqb_neq in *;
    repeat rewrite Nat.ltb_lt in *;
    intuition lia.

Lemma round_structure_three_preserved next first second third selected c0 c1 c2 issued hit :
  round_structure_wf next [first;second;third] = true ->
  (round_structure_reuse [first;second;third] = None -> issued = false) ->
  round_structure_wf (if issued then S next else next)
    (round_structure_after next first second third selected c0 c1 c2 issued hit) = true.
Proof.
  destruct first as [| |p0 n0]; try destruct p0;
    destruct second as [| |p1 n1]; try destruct p1;
    destruct third as [| |p2 n2]; try destruct p2;
    solve [round_structure_solve_case selected issued hit c0 c1 c2].
Qed.

Definition machine_round_structural_admitted core :=
  let slots := machine_round_slot_list (round_core_slots core) in
  frame_nodupb (flat_map machine_round_slot_id slots) &&
  (length (filter (machine_round_is_phase RoundMissFI) slots) <=? 1) &&
  (length (filter (machine_round_is_phase RoundEX) slots) <=? 1) &&
  (length (filter (machine_round_is_phase RoundMEM) slots) <=? 1) &&
  (length (filter machine_round_is_old_done slots) <=? 1).
Definition machine_round_live_ids_bounded core :=
  forallb (fun serial => serial <? round_core_next_issue core)
    (flat_map machine_round_slot_id (machine_round_slot_list (round_core_slots core))).

Lemma round_structure_ids_view slots :
  flat_map round_structure_id (map round_structure_view slots) = flat_map machine_round_slot_id slots.
Proof.
  induction slots as [|slot slots IH]; simpl; [reflexivity|].
  destruct slot as [[|]|task]; simpl; rewrite IH; reflexivity.
Qed.
Lemma round_structure_phase_view phase slots :
  length (filter (round_structure_phase phase) (map round_structure_view slots)) =
  length (filter (machine_round_is_phase phase) slots).
Proof.
  induction slots as [|slot slots IH]; simpl; [reflexivity|].
  destruct slot as [[|]|task]; simpl; try exact IH.
  destruct (machine_round_phase_eqb (round_core_task_phase task) phase); simpl; congruence.
Qed.
Lemma round_structure_done_view slots :
  length (filter round_structure_done (map round_structure_view slots)) =
  length (filter machine_round_is_old_done slots).
Proof.
  induction slots as [|slot slots IH]; simpl; [reflexivity|].
  destruct slot as [[|]|task]; simpl; congruence.
Qed.
Lemma round_structure_wf_view core :
  round_structure_wf (round_core_next_issue core)
    (map round_structure_view (machine_round_slot_list (round_core_slots core))) =
  (machine_round_live_ids_bounded core && machine_round_structural_admitted core).
Proof.
  unfold round_structure_wf,machine_round_live_ids_bounded,machine_round_structural_admitted.
  rewrite round_structure_ids_view,!round_structure_phase_view,round_structure_done_view.
  now rewrite !andb_assoc.
Qed.

Lemma round_structure_reuse_view slots :
  round_structure_reuse (map round_structure_view (machine_round_slot_list slots)) =
    machine_round_reuse_index slots.
Proof.
  destruct slots as [first second third].
  destruct first as [[|]|first]; destruct second as [[|]|second]; destruct third as [[|]|third]; reflexivity.
Qed.

Definition round_structure_dependency_clear model core slot := match slot with
| RoundReusable _ => false
| RoundActive task => match machine_round_instruction model (round_core_task_occurrence task) with
  | Some instruction => machine_round_dependencies_clear model core instruction
  | None => false end end.
Lemma round_structure_advance_view model core chosen index slot output :
  machine_round_advance_slot model core chosen index slot = RoundCoreSuccess output ->
  round_structure_view (machine_round_output_slot output) =
  round_structure_advance chosen index (round_structure_dependency_clear model core slot)
    (round_structure_view slot).
Proof.
  destruct slot as [reuse|task]; [intros H; inversion H; destruct reuse; reflexivity|].
  unfold machine_round_advance_slot,round_structure_dependency_clear.
  destruct (machine_round_instruction model (round_core_task_occurrence task)) as [instruction|]; [|discriminate].
  destruct (round_core_task_phase task) eqn:Hphase.
  - intros H; inversion H; simpl. now rewrite Hphase.
  - destruct (machine_round_chosen chosen index && machine_round_dependencies_clear model core instruction) eqn:Hchoice;
      intros H; inversion H; simpl; rewrite Hphase; simpl; rewrite Hchoice; reflexivity.
  - destruct (machine_eval_concrete _ _ _); [|discriminate].
    intros H; inversion H; simpl. now rewrite Hphase.
  - intros H; inversion H; simpl. now rewrite Hphase.
Qed.

Definition round_structure_fresh issue := match machine_round_issue_occurrence issue with
| Some _ => true | None => false end.
Lemma round_structure_issue_view model core issue :
  machine_round_prepare_issue model core = RoundCoreSuccess issue ->
  round_structure_view (machine_round_issue_slot issue) =
    round_structure_issue (round_core_next_issue core) (round_structure_fresh issue)
      (machine_round_issue_hit issue).
Proof.
  unfold machine_round_prepare_issue.
  destruct (occurrence_pc (Some (InstructionOccurrence (round_core_next_issue core) (round_core_fetch_pc core)))); [|discriminate].
  destruct (round_core_model_image model (round_core_fetch_pc core));
    [destruct (machine_round_instruction model (InstructionOccurrence (round_core_next_issue core) (round_core_fetch_pc core))); [|discriminate]|];
    intros H; inversion H; reflexivity.
Qed.

Theorem machine_round_reuse_selects_reusable slots selected :
  machine_round_reuse_index slots = Some selected ->
  exists reuse, nth_error (machine_round_slot_list slots) selected = Some (RoundReusable reuse).
Proof.
  destruct slots as [first second third].
  destruct first as [[|]|first]; destruct second as [[|]|second]; destruct third as [[|]|third];
    cbn [machine_round_reuse_index machine_round_find_slot machine_round_slot_list
      round_core_slot0 round_core_slot1 round_core_slot2 machine_round_is_old_done];
    intros H; try discriminate; inversion H; subst; eexists; reflexivity.
Qed.

Theorem machine_round_reuse_never_selects_active slots index task :
  nth_error (machine_round_slot_list slots) index = Some (RoundActive task) ->
  machine_round_chosen (machine_round_reuse_index slots) index = false.
Proof.
  intros Hactive. destruct (machine_round_reuse_index slots) as [selected|] eqn:Hreuse; [|reflexivity].
  unfold machine_round_chosen. apply Nat.eqb_neq. intros Hequal; subst selected.
  destruct (machine_round_reuse_selects_reusable _ _ Hreuse) as [reuse Hslot].
  rewrite Hactive in Hslot; discriminate.
Qed.

Lemma machine_round_admitted_structure model core :
  machine_round_core_admitted model core = true ->
  machine_round_structural_admitted core = true /\ machine_round_live_ids_bounded core = true.
Proof.
  intros Hadmit. split.
  - unfold machine_round_core_admitted in Hadmit.
    unfold machine_round_structural_admitted. rewrite !andb_true_iff in *; tauto.
  - unfold machine_round_live_ids_bounded. apply forallb_forall.
    intros serial Hin. apply in_flat_map in Hin as [slot [Hin Hserial]].
    pose proof (machine_round_admitted_slots _ _ Hadmit) as Hslots.
    rewrite forallb_forall in Hslots. specialize (Hslots slot Hin).
    destruct slot as [reuse|task]; [contradiction|].
    cbn [machine_round_slot_id] in Hserial. destruct Hserial as [<-|[]].
    apply Nat.ltb_lt. exact (proj2 (machine_round_task_admitted_pc _ _ _ Hslots)).
Qed.

Lemma round_structure_publication model core prepared :
  machine_prepare_round model core = RoundCoreSuccess prepared ->
  exists issued hit c0 c1 c2,
    (machine_round_reuse_index (round_core_slots core) = None -> issued = false) /\
    round_core_next_issue (machine_round_prepared_after prepared) =
      (if issued then S (round_core_next_issue core) else round_core_next_issue core) /\
    map round_structure_view (machine_round_slot_list (round_core_slots (machine_round_prepared_after prepared))) =
    round_structure_after (round_core_next_issue core)
      (round_structure_view (round_core_slot0 (round_core_slots core)))
      (round_structure_view (round_core_slot1 (round_core_slots core)))
      (round_structure_view (round_core_slot2 (round_core_slots core)))
      (machine_round_decode_index (round_core_slots core)) c0 c1 c2 issued hit.
Proof.
  intros Hprepare.
  destruct (machine_prepare_round_execution _ _ _ Hprepare)
    as [chosen [issue [first [second [third [retirement
      [Hchosen [Hissue [Hfirst [Hsecond [Hthird [Hretirement Hprepared]]]]]]]]]]]].
  subst chosen.
  assert (Hissueview : round_structure_view (machine_round_issue_slot issue) =
      round_structure_issue (round_core_next_issue core) (round_structure_fresh issue)
        (machine_round_issue_hit issue)).
  { destruct (machine_round_reuse_index (round_core_slots core)).
    - eapply round_structure_issue_view; exact Hissue.
    - inversion Hissue; reflexivity. }
  exists (round_structure_fresh issue),(machine_round_issue_hit issue),
    (round_structure_dependency_clear model core (round_core_slot0 (round_core_slots core))),
    (round_structure_dependency_clear model core (round_core_slot1 (round_core_slots core))),
    (round_structure_dependency_clear model core (round_core_slot2 (round_core_slots core))).
  split.
  - intros Hnone. rewrite Hnone in Hissue. inversion Hissue; reflexivity.
  - split.
    + rewrite Hprepared. unfold machine_round_publish_preparation,round_structure_fresh.
      destruct (machine_round_issue_occurrence issue); reflexivity.
    + rewrite Hprepared.
      cbn [machine_round_publish_preparation machine_round_prepared_after round_core_slots
        machine_round_slot_list round_core_slot0 round_core_slot1 round_core_slot2 map].
      unfold round_structure_after.
      change (round_structure_reuse _ ) with
        (round_structure_reuse (map round_structure_view (machine_round_slot_list (round_core_slots core)))).
      rewrite round_structure_reuse_view.
      unfold round_structure_replace.
      repeat match goal with |- context [round_structure_view (if ?b then _ else _)] =>
        destruct b eqn:?; cbn end;
      rewrite ?Hissueview,?(round_structure_advance_view _ _ _ _ _ _ Hfirst),
        ?(round_structure_advance_view _ _ _ _ _ _ Hsecond),
        ?(round_structure_advance_view _ _ _ _ _ _ Hthird); reflexivity.
Qed.

Theorem machine_prepare_round_structure_and_freshness model core prepared :
  machine_prepare_round model core = RoundCoreSuccess prepared ->
  machine_round_structural_admitted (machine_round_prepared_after prepared) = true /\
  machine_round_live_ids_bounded (machine_round_prepared_after prepared) = true.
Proof.
  intros Hprepare.
  pose proof (machine_prepare_round_inputs _ _ _ Hprepare) as [_ [Hadmit _]].
  destruct (machine_round_admitted_structure _ _ Hadmit) as [Hstructure Hbounds].
  destruct (round_structure_publication _ _ _ Hprepare)
    as [issued [hit [c0 [c1 [c2 [Hfresh [Hnext Hslots]]]]]]].
  assert (Hbefore : round_structure_wf (round_core_next_issue core)
    (map round_structure_view (machine_round_slot_list (round_core_slots core))) = true).
  { rewrite round_structure_wf_view,Hstructure,Hbounds; reflexivity. }
  assert (Hafter : round_structure_wf
    (round_core_next_issue (machine_round_prepared_after prepared))
    (map round_structure_view (machine_round_slot_list (round_core_slots (machine_round_prepared_after prepared)))) = true).
  { rewrite Hnext,Hslots. apply round_structure_three_preserved.
    - exact Hbefore.
    - change (round_structure_reuse (map round_structure_view (machine_round_slot_list (round_core_slots core))) = None -> issued = false).
      now rewrite round_structure_reuse_view. }
  rewrite round_structure_wf_view,andb_true_iff in Hafter. tauto.
Qed.

Theorem machine_prepare_round_structure model core prepared :
  machine_prepare_round model core = RoundCoreSuccess prepared ->
  machine_round_structural_admitted (machine_round_prepared_after prepared) = true.
Proof. intros H; exact (proj1 (machine_prepare_round_structure_and_freshness _ _ _ H)). Qed.
Theorem machine_prepare_round_live_ids_bounded model core prepared :
  machine_prepare_round model core = RoundCoreSuccess prepared ->
  machine_round_live_ids_bounded (machine_round_prepared_after prepared) = true.
Proof. intros H; exact (proj2 (machine_prepare_round_structure_and_freshness _ _ _ H)). Qed.

Print Assumptions machine_prepare_round_structure_and_freshness.
Print Assumptions machine_round_reuse_selects_reusable.
