(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Collecting ordinary rounds. The immutable image and cache capacity are
   independent inputs. Unknown must-cache residency yields both outcomes;
   no outcome is discarded by elapsed cost. All three stage updates use the
   incoming state and are published together, as in MachineRoundCore.

   This structural transfer has no service history or clock field. Its miss
   flag is consumed by the separate bounded local-memory timing contract.
   Legacy preparation is used as the concrete structural reference; none of
   its LR service premises is assumed by the containment theorem. *)
From Stdlib Require Import List Bool Arith ZArith QArith Lia.
From WcetProof Require Import RegisterIdentity Word32 CacheLRU MachineInstructions
  MachineOwnership MachineRetirement MachineRoundCore CollectingCache CollectingSlots.
Import ListNotations.
Local Open Scope Z_scope.

Record collecting_issue := CollectingIssue {
  collecting_issue_slot : collecting_slot;
  collecting_issue_occurrence : option instruction_occurrence;
  collecting_issue_hit : bool;
  collecting_issue_cache : machine_round_cache;
  collecting_issue_next_pc : Z
}.

Definition collecting_idle_issue core :=
  CollectingIssue (CollectingReusable RoundReady) None true
    (collecting_cache core) (collecting_fetch_pc core).

Definition collecting_prepare_issue model core :=
  let occurrence := InstructionOccurrence (collecting_next_issue core) (collecting_fetch_pc core) in
  match occurrence_pc (Some occurrence) with
  | PcUnknown _ => RoundCoreUnknown RoundUnsupportedAddress
  | PcOperand sequential =>
      match round_core_model_image model (collecting_fetch_pc core) with
      | None => RoundCoreSuccess [collecting_idle_issue core]
      | Some _ => match machine_round_instruction model occurrence with
        | None => RoundCoreUnknown RoundUnsupportedInstruction
        | Some _ =>
            let post := cache_must_access Z.eq_dec (round_core_model_capacity model)
              (fun address : Z => address) (collecting_cache core) (collecting_fetch_pc core) in
            RoundCoreSuccess (map (fun hit : bool =>
              CollectingIssue
                (CollectingActive (CollectingTask occurrence sequential
                  (if hit then RoundDI else RoundMissFI)
                  (collecting_capture core occurrence) [] post))
                (Some occurrence) hit post sequential)
              (collecting_cache_outcomes (collecting_cache core) (collecting_fetch_pc core)))
        end end end.

Definition collecting_retirements first second third :=
  (match collecting_output_retirement first with Some r => [r] | None => [] end) ++
  (match collecting_output_retirement second with Some r => [r] | None => [] end) ++
  (match collecting_output_retirement third with Some r => [r] | None => [] end).

Record collecting_prepared := CollectingPrepared {
  collecting_prepared_after : collecting_core;
  collecting_prepared_miss : bool;
  collecting_prepared_events : list machine_round_observation
}.

Definition collecting_publish_preparation core chosen issue first second third retirement :=
  let replace index output := if machine_round_chosen chosen index
    then collecting_issue_slot issue else collecting_output_slot output in
  let fresh := collecting_issue_occurrence issue in
  let miss := match fresh with Some _ => negb (collecting_issue_hit issue) | None => false end in
  let events := (match fresh with
    | Some occurrence => [RoundFetchObservation occurrence (collecting_issue_hit issue)]
    | None => [] end) ++
    match retirement with Some r => [collecting_retired_event r] | None => [] end in
  let after := CollectingCore
    (match retirement with Some r => collecting_retired_registers r | None => collecting_registers core end)
    (collecting_issue_next_pc issue)
    (CollectingSlots (replace 0%nat first) (replace 1%nat second) (replace 2%nat third))
    (match fresh with Some _ => S (collecting_next_issue core) | None => collecting_next_issue core end)
    (if miss then S (collecting_next_request core) else collecting_next_request core)
    (collecting_issue_cache issue) in
  CollectingPrepared after miss events.

Definition collecting_prepare_valid model core :=
  let slots := collecting_core_slots core in
  let decode := collecting_decode_index slots in
  let chosen := collecting_reuse_index slots in
  let issueResult := match chosen with
    | Some _ => collecting_prepare_issue model core
    | None => RoundCoreSuccess [collecting_idle_issue core] end in
  match issueResult with
  | RoundCoreUnknown reason => RoundCoreUnknown reason
  | RoundCoreSuccess issues =>
    match collecting_advance_slot model core decode 0%nat (collecting_slot0 slots) with
    | RoundCoreUnknown reason => RoundCoreUnknown reason
    | RoundCoreSuccess first =>
      match collecting_advance_slot model core decode 1%nat (collecting_slot1 slots) with
      | RoundCoreUnknown reason => RoundCoreUnknown reason
      | RoundCoreSuccess second =>
        match collecting_advance_slot model core decode 2%nat (collecting_slot2 slots) with
        | RoundCoreUnknown reason => RoundCoreUnknown reason
        | RoundCoreSuccess third => match collecting_retirements first second third with
          | [] => RoundCoreSuccess (map (fun issue =>
              collecting_publish_preparation core chosen issue first second third None) issues)
          | [retired] => RoundCoreSuccess (map (fun issue =>
              collecting_publish_preparation core chosen issue first second third (Some retired)) issues)
          | _ => RoundCoreUnknown RoundSimultaneousRetirement end
        end end end end.

Definition collecting_issue_gamma abstract concrete :=
  collecting_slot_gamma (collecting_issue_slot abstract) (machine_round_issue_slot concrete) /\
  collecting_issue_occurrence abstract = machine_round_issue_occurrence concrete /\
  collecting_issue_hit abstract = machine_round_issue_hit concrete /\
  cache_contains (collecting_issue_cache abstract) (machine_round_issue_cache concrete) /\
  collecting_issue_next_pc abstract = machine_round_issue_next_pc concrete.

Definition collecting_prepared_gamma abstract concrete :=
  collecting_core_gamma (collecting_prepared_after abstract) (machine_round_prepared_after concrete) /\
  collecting_prepared_miss abstract =
    (match machine_round_prepared_request concrete with Some _ => true | None => false end) /\
  Forall2 collecting_event_gamma (collecting_prepared_events abstract)
    (machine_round_prepared_events concrete).

Lemma collecting_idle_issue_contains abstract concrete : collecting_core_gamma abstract concrete ->
  collecting_issue_gamma (collecting_idle_issue abstract)
    (MachineRoundIssue (RoundReusable RoundReady) None true
      (round_core_cache concrete) (round_core_fetch_pc concrete)).
Proof.
  intro H; unfold collecting_issue_gamma,collecting_idle_issue; cbn.
  repeat split; auto using collecting_core_cache_contains,collecting_fetch_pc_same.
  constructor.
Qed.



Theorem collecting_prepare_issue_contains model abstract concrete outputs actual :
  collecting_core_gamma abstract concrete ->
  collecting_prepare_issue model abstract = RoundCoreSuccess outputs ->
  machine_round_prepare_issue model concrete = RoundCoreSuccess actual ->
  exists output, In output outputs /\ collecting_issue_gamma output actual.
Proof.
  intros Hcore. unfold collecting_prepare_issue,machine_round_prepare_issue.
  rewrite <- (collecting_fetch_pc_same _ _ Hcore), <- (collecting_next_issue_same _ _ Hcore).
  destruct (occurrence_pc (Some (InstructionOccurrence
    (collecting_next_issue abstract) (collecting_fetch_pc abstract)))) as [pc|] eqn:Hpc;
    [|discriminate].
  destruct (round_core_model_image model (collecting_fetch_pc abstract)) eqn:Himage.
  - destruct (machine_round_instruction model
      (InstructionOccurrence (collecting_next_issue abstract) (collecting_fetch_pc abstract)))
      eqn:Hinstruction; [|discriminate].
    intros Ha Hc; inversion Ha; inversion Hc; subst outputs actual; clear Ha Hc.
    eexists; split.
    + apply in_map. apply collecting_cache_outcomes_contains.
      exact (collecting_core_cache_contains _ _ Hcore).
    + unfold collecting_issue_gamma; cbn.
      assert (Hcache : cache_contains
        (cache_must_access Z.eq_dec (round_core_model_capacity model) (fun address : Z => address)
          (collecting_cache abstract) (collecting_fetch_pc abstract))
        (cache_concrete_access Z.eq_dec (round_core_model_capacity model) (fun address : Z => address)
          (round_core_cache concrete) (collecting_fetch_pc abstract))).
      { apply cache_must_access_contains. exact (collecting_core_cache_contains _ _ Hcore). }
      repeat split; auto.
      constructor. constructor; cbn; auto using collecting_capture_contains; constructor.
  - intros Ha Hc; inversion Ha; inversion Hc; subst outputs actual; clear Ha Hc.
    exists (collecting_idle_issue abstract); split; [now left|].
    rewrite (collecting_fetch_pc_same _ _ Hcore).
    now apply collecting_idle_issue_contains.
Qed.

Lemma collecting_optional_retirement_list a c : collecting_optional_retirement_gamma a c ->
  Forall2 collecting_retirement_gamma
    (match a with Some r => [r] | None => [] end)
    (match c with Some r => [r] | None => [] end).
Proof. intro H; destruct H; cbn; constructor; auto; constructor. Qed.

Lemma collecting_retirements_contains a0 a1 a2 c0 c1 c2 :
  collecting_output_gamma a0 c0 -> collecting_output_gamma a1 c1 -> collecting_output_gamma a2 c2 ->
  Forall2 collecting_retirement_gamma (collecting_retirements a0 a1 a2)
    (machine_round_retirements c0 c1 c2).
Proof.
  intros H0 H1 H2. unfold collecting_retirements,machine_round_retirements.
  apply Forall2_app; [|apply Forall2_app]; apply collecting_optional_retirement_list;
    now apply collecting_output_retirement_contains.
Qed.

Lemma collecting_publish_preparation_contains model abstract concrete chosen ai ci a0 a1 a2 c0 c1 c2 ar cr :
  collecting_core_gamma abstract concrete -> collecting_issue_gamma ai ci ->
  collecting_output_gamma a0 c0 -> collecting_output_gamma a1 c1 -> collecting_output_gamma a2 c2 ->
  collecting_optional_retirement_gamma ar cr ->
  collecting_prepared_gamma
    (collecting_publish_preparation abstract chosen ai a0 a1 a2 ar)
    (machine_round_publish_preparation model concrete chosen ci c0 c1 c2 cr).
Proof.
  intros Hcore [Hslot [Hocc [Hhit [Hcache Hpc]]]] H0 H1 H2 Hr.
  unfold collecting_prepared_gamma,collecting_publish_preparation,machine_round_publish_preparation.
  rewrite Hocc,Hhit. cbn [collecting_prepared_after collecting_prepared_miss collecting_prepared_events
    machine_round_prepared_after machine_round_prepared_request machine_round_prepared_events].
  split.
  - constructor; cbn.
    + destruct Hr; cbn; [exact (collecting_registers_contain _ _ Hcore)|].
      exact (collecting_retired_registers_contain _ _ H).
    + exact Hpc.
    + constructor; cbn; destruct (machine_round_chosen chosen _);
        auto using collecting_output_slot_contains.
    + destruct (machine_round_issue_occurrence ci); cbn; now rewrite (collecting_next_issue_same _ _ Hcore).
    + destruct (machine_round_issue_occurrence ci); cbn;
        [destruct (machine_round_issue_hit ci); cbn|];
        now rewrite (collecting_next_request_same _ _ Hcore).
    + exact Hcache.
  - split.
    + destruct (machine_round_issue_occurrence ci); cbn;
        [destruct (machine_round_issue_hit ci)|]; reflexivity.
    + apply Forall2_app.
      * destruct (machine_round_issue_occurrence ci); repeat constructor.
      * destruct Hr; cbn; [constructor|]. constructor; [now apply collecting_retired_event_contains|constructor].
Qed.

Theorem collecting_prepare_valid_contains model abstract concrete outputs actual :
  collecting_core_gamma abstract concrete ->
  collecting_prepare_valid model abstract = RoundCoreSuccess outputs ->
  machine_round_prepare_valid model concrete = RoundCoreSuccess actual ->
  exists output, In output outputs /\ collecting_prepared_gamma output actual.
Proof.
  intros Hcore.
  pose proof (collecting_core_slots_contain _ _ Hcore) as Hslots.
  pose proof (collecting_reuse_index_contains _ _ Hslots) as Hreuse.
  pose proof (collecting_decode_index_contains _ _ Hslots) as Hdecode.
  unfold collecting_prepare_valid,machine_round_prepare_valid.
  rewrite <- Hreuse, <- Hdecode.
  remember (collecting_reuse_index (collecting_core_slots abstract)) as chosen.
  remember (collecting_decode_index (collecting_core_slots abstract)) as decode.
  destruct (match chosen with Some _ => collecting_prepare_issue model abstract
    | None => RoundCoreSuccess [collecting_idle_issue abstract] end)
    as [issues|reason] eqn:Hissues; [|discriminate].
  destruct (collecting_advance_slot model abstract decode 0 (collecting_slot0 (collecting_core_slots abstract)))
    as [a0|reason] eqn:Ha0; [|discriminate].
  destruct (collecting_advance_slot model abstract decode 1 (collecting_slot1 (collecting_core_slots abstract)))
    as [a1|reason] eqn:Ha1; [|discriminate].
  destruct (collecting_advance_slot model abstract decode 2 (collecting_slot2 (collecting_core_slots abstract)))
    as [a2|reason] eqn:Ha2; [|discriminate].
  intros Ha Hc.
  destruct (match chosen with Some _ => machine_round_prepare_issue model concrete
    | None => RoundCoreSuccess (MachineRoundIssue (RoundReusable RoundReady) None true
        (round_core_cache concrete) (round_core_fetch_pc concrete)) end)
    as [ci|reason] eqn:Hci; [|discriminate].
  assert (Hissue : exists ai, In ai issues /\ collecting_issue_gamma ai ci).
  { destruct chosen; cbn in Hissues,Hci.
    - eapply collecting_prepare_issue_contains; eauto.
    - inversion Hissues; inversion Hci; subst.
      eexists; split; [now left|now apply collecting_idle_issue_contains]. }
  destruct Hissue as [ai [Hin Hissue]].
  destruct (collecting_advance_slot_contains _ _ _ _ _ _ _ _ Hcore
    (collecting_slot0_contains _ _ Hslots) Ha0) as [c0 [Hc0 Hg0]].
  destruct (collecting_advance_slot_contains _ _ _ _ _ _ _ _ Hcore
    (collecting_slot1_contains _ _ Hslots) Ha1) as [c1 [Hc1 Hg1]].
  destruct (collecting_advance_slot_contains _ _ _ _ _ _ _ _ Hcore
    (collecting_slot2_contains _ _ Hslots) Ha2) as [c2 [Hc2 Hg2]].
  rewrite Hc0,Hc1,Hc2 in Hc.
  pose proof (collecting_retirements_contains _ _ _ _ _ _ Hg0 Hg1 Hg2) as Hret.
  remember (collecting_retirements a0 a1 a2) as ars eqn:Hars in Ha,Hret.
  remember (machine_round_retirements c0 c1 c2) as crs eqn:Hcrs in Hc,Hret.
  clear Hars Hcrs.
  destruct ars as [|ar [|ar' ars]]; [| |discriminate].
  - inversion Hret; subst crs.
    inversion Ha; inversion Hc; subst outputs actual; clear Ha Hc.
    eexists; split; [apply in_map; exact Hin|].
    eapply collecting_publish_preparation_contains; eauto; constructor.
  - inversion Hret as [|ar0 cr0 arest crest Hhead Htail]; subst.
    inversion Htail; subst.
    inversion Ha; inversion Hc; subst outputs actual; clear Ha Hc.
    eexists; split; [apply in_map; exact Hin|].
    eapply collecting_publish_preparation_contains; eauto; constructor; assumption.
Qed.

Print Assumptions collecting_prepare_valid_contains.
