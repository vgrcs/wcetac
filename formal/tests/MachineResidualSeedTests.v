(* SPDX-License-Identifier: BSD-3-Clause
   A lawful nonempty entry is not an empty-start schedule. This does not
   exhibit a timing anomaly: it witnesses a missing entry parameter in the
   existing empty-start canonical-word theorem. *)
From Stdlib Require Import List Bool Arith ZArith QArith Lia.
From WcetProof Require Import RegisterIdentity MachineInstructions MachineRetirement
  LRSemantics CacheRepresentation MachineRoundCore MachineRoundOrdering
  MachineRoundPrefix MachineRoundOwnership MachineRoundOwnershipTransitions
  MachineRoundExactCache MachineStructuralInvariant MachineRoundReservations
  MachineOperandInvariant MachineNumericInvariant PipelineSchedule PipelinePrefix
  MachineResidualSeed.
Import ListNotations.
Local Open Scope Z_scope.

Definition residual_test_instruction := MachineMove R0 (MachineConstant 1).
Definition residual_test_image address :=
  if (Z.eqb address 0 || Z.eqb address 4 || Z.eqb address 8)%bool
  then Some (RetirementNumeric residual_test_instruction) else None.
Definition residual_test_model := MachineRoundModel residual_test_image 2 0 1 1.
Definition residual_test_registers : register_file Z := fun _ => 0.
Definition residual_test_mem := MachineRoundTask (InstructionOccurrence 0 0) 4 RoundMEM
  residual_test_registers [(R0,1)] (fun _ => None).
Definition residual_test_core := MachineRoundCore residual_test_registers 4
  (MachineRoundSlots (RoundActive residual_test_mem) (RoundReusable RoundReady)
    (RoundReusable RoundReady)) 1 0 (fun _ => None) (lr_service_initial 0).
Definition residual_test_prepared core := match machine_prepare_round residual_test_model core with
  | RoundCoreSuccess prepared => prepared
  | RoundCoreUnknown _ => MachineRoundPrepared core core None [] end.
Definition residual_test_first := residual_test_prepared residual_test_core.
Definition residual_test_second := residual_test_prepared (machine_round_prepared_after residual_test_first).

Lemma residual_test_entry_structural : machine_structural_wf residual_test_model residual_test_core.
Proof.
  constructor.
  - vm_compute; reflexivity.
  - apply machine_round_orderedb_spec. vm_compute; reflexivity.
  - split; [apply cache_exact_empty|].
    constructor; [apply cache_exact_empty|]. repeat constructor.
Qed.
Lemma residual_test_entry_owned : machine_round_live_interval residual_test_core 0%nat.
Proof.
  split; [simpl; lia|]. intro serial; split.
  - intros [task [Hin Hserial]].
    cbn [residual_test_core machine_round_slot_list round_core_slots round_core_slot0
      round_core_slot1 round_core_slot2] in Hin.
    destruct Hin as [Heq|[Heq|[Heq|Heq]]]; try discriminate; try contradiction.
    inversion Heq; subst task. cbn [machine_round_task_serial residual_test_mem
      round_core_task_occurrence occurrence_number] in Hserial. subst serial. simpl; lia.
  - cbn [residual_test_core round_core_next_issue]. intro Hrange.
    assert (serial=0)%nat by lia. subst serial. exists residual_test_mem. split; [now left|reflexivity].
Qed.
Theorem residual_test_entry_numeric_wf : machine_numeric_wf residual_test_model residual_test_core.
Proof.
  constructor.
  - constructor; [exact residual_test_entry_structural|]. exists 0%nat; exact residual_test_entry_owned.
  - intros executing pending execution memory Hinex Hinmem Hex Hmem Hi Hm key Hkey.
    cbn [residual_test_core round_core_slots machine_round_slot_list round_core_slot0
      round_core_slot1 round_core_slot2] in Hinex.
    destruct Hinex as [He|[He|[He|He]]]; try discriminate; try contradiction.
    inversion He; subst executing; discriminate.
  - intros task instruction Hin Hphase Hi name Hname.
    cbn [residual_test_core round_core_slots machine_round_slot_list round_core_slot0
      round_core_slot1 round_core_slot2] in Hin.
    destruct Hin as [He|[He|[He|He]]]; try discriminate; try contradiction.
    inversion He; subst task; reflexivity.
Qed.
Example residual_test_first_actual_preparation :
  machine_prepare_round residual_test_model residual_test_core = RoundCoreSuccess residual_test_first /\
  machine_round_prepared_events residual_test_first =
    [RoundFetchObservation (InstructionOccurrence 1 4) false;
     RoundRetireObservation (InstructionOccurrence 0 0) 4 (fun _ => None)].
Proof. vm_compute; split; reflexivity. Qed.
Example residual_test_second_actual_preparation :
  machine_prepare_round residual_test_model (machine_round_prepared_after residual_test_first) =
    RoundCoreSuccess residual_test_second /\
  machine_round_prepared_events residual_test_second =
    [RoundFetchObservation (InstructionOccurrence 2 8) false].
Proof. vm_compute; split; reflexivity. Qed.
Example residual_test_two_younger_not_issued_before_entry_retirement :
  machine_round_observed_retires residual_test_first = [InstructionOccurrence 0 0] /\
  round_core_next_issue (machine_round_prepared_after residual_test_first) = 2%nat /\
  round_core_next_issue (machine_round_prepared_after residual_test_second) = 3%nat.
Proof. vm_compute; repeat split; reflexivity. Qed.

(* The real first two residual observations force W0=0 and I2=1. The old
   empty-start trace requires I2<=W0. No choice of unseen timestamps repairs
   that contradiction. Neither task completion nor domination is assumed. *)
Theorem residual_test_no_empty_start_schedule p t count :
  (3 <= count)%nat -> pipeline_retire t 0 = 0%nat -> pipeline_issue t 2 = 1%nat ->
  ~ pipeline_round_trace p t count.
Proof.
  intros Hcount Hretire Hissue Htrace.
  pose proof (proj2 (pipeline_issued_at_retirement p t count Htrace 0 2 ltac:(lia) ltac:(lia))
    ltac:(lia)) as Hbound.
  rewrite Hretire,Hissue in Hbound; lia.
Qed.
Example residual_test_seed_has_no_past_timestamps :
  machine_residual_seed residual_test_core = [(0%nat,RoundMEM)] /\
  machine_residual_retirement_round RoundMEM = Some 0%nat /\
  machine_residual_retirement_round RoundEX = Some 1%nat /\
  machine_residual_decode_ready RoundDI = Some 0%nat /\
  machine_residual_decode_ready RoundMissFI = Some 1%nat.
Proof. repeat split; reflexivity. Qed.
Example residual_test_unique_seed : NoDup (map fst (machine_residual_seed residual_test_core)).
Proof. eapply machine_residual_seed_unique. exact (machine_structural_admitted _ _ residual_test_entry_structural). Qed.
Example residual_test_seed_interval :
  machine_residual_seed_interval (machine_residual_seed residual_test_core) 0 1.
Proof. exact (machine_residual_seed_owns_interval _ _ residual_test_entry_owned). Qed.

Print Assumptions residual_test_entry_numeric_wf.
Print Assumptions residual_test_no_empty_start_schedule.
