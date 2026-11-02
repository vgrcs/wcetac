(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE. *)
From Stdlib Require Import List ZArith QArith Qminmax Lia Lqa.
From WcetProof Require Import RegisterIdentity Word32 CacheLRU MachineInstructions
  MachineRetirement MachineRoundCore CollectingSlots CollectingRound
  LocalRoundTiming CollectingTimedRound.
Import ListNotations.
Local Open Scope Z_scope.

Definition timed_test_registers : register_file signed_interval :=
  fun _ => SignedInterval (-10) 10.
Definition timed_test_concrete_registers : register_file Z := fun _ => 0.
Definition timed_test_instruction := MachineMove R0 (MachineConstant 1).
Definition timed_test_image address :=
  if Z.eqb address 0 then Some (RetirementNumeric timed_test_instruction) else None.
Definition timed_test_model := MachineRoundModel timed_test_image 2 0 1 1.
Definition timed_test_initial := CollectingCore timed_test_registers 0
  (CollectingSlots (CollectingReusable RoundReady) (CollectingReusable RoundReady)
    (CollectingReusable RoundReady)) 0 0 cache_empty.
Definition timed_test_cold := machine_round_initial timed_test_model timed_test_concrete_registers 0.
Definition timed_test_warm := MachineRoundCore timed_test_concrete_registers 0
  (round_core_slots timed_test_cold) 0 0
  (cache_concrete_access Z.eq_dec 2 (fun address : Z => address) cache_empty 0)
  (round_core_service timed_test_cold).

Lemma timed_test_initial_covers_cold : collecting_core_gamma timed_test_initial timed_test_cold.
Proof.
  constructor; try reflexivity.
  - intro key. change (interval_gamma (SignedInterval (-10) 10) 0).
    unfold interval_gamma, word_minimum, word_maximum; simpl; lia.
  - constructor; constructor.
  - apply cache_empty_contains.
Qed.

Lemma timed_test_initial_covers_warm : collecting_core_gamma timed_test_initial timed_test_warm.
Proof.
  constructor; try reflexivity.
  - intro key. change (interval_gamma (SignedInterval (-10) 10) 0).
    unfold interval_gamma, word_minimum, word_maximum; simpl; lia.
  - constructor; constructor.
  - apply cache_empty_contains.
Qed.

Definition timed_test_outputs :=
  match collecting_timed_prepare timed_test_model (3#2) (timed_test_initial, 0%Q) with
  | RoundCoreSuccess outputs => outputs
  | RoundCoreUnknown _ => []
  end.
Definition timed_test_output_summary output :=
  (collecting_timed_output_label output,
   snd (collecting_timed_after output),
   match collecting_slot0 (collecting_core_slots (fst (collecting_timed_after output))) with
   | CollectingReusable _ => None
   | CollectingActive task => Some (collecting_task_phase task)
   end).

Example timed_unknown_cache_retains_hit_and_miss_clocks :
  map timed_test_output_summary timed_test_outputs =
    [(LocalCacheHit, 1%Q, Some RoundDI); (LocalCacheMiss, (3#2)%Q, Some RoundMissFI)].
Proof. vm_compute. reflexivity. Qed.

Example timed_unknown_cache_retains_both_complete_states :
  length timed_test_outputs = 2%nat /\
  map (fun output => collecting_next_request (fst (collecting_timed_after output)))
    timed_test_outputs = [0%nat; 1%nat].
Proof. split; vm_compute; reflexivity. Qed.

Definition timed_test_concrete_prepared core :=
  match machine_round_prepare_valid timed_test_model core with
  | RoundCoreSuccess output => output
  | RoundCoreUnknown _ => MachineRoundPrepared core core None []
  end.

Lemma timed_test_warm_step :
  machine_local_timed_step timed_test_model (3#2)
    (timed_test_warm, 0%Q) LocalCacheHit
    (machine_round_prepared_after (timed_test_concrete_prepared timed_test_warm), 1%Q).
Proof.
  change (machine_local_timed_step timed_test_model (3#2)
    (timed_test_warm, 0%Q)
    (machine_local_prepared_label (timed_test_concrete_prepared timed_test_warm))
    (machine_round_prepared_after (timed_test_concrete_prepared timed_test_warm), (0 + 1)%Q)).
  constructor; [vm_compute; reflexivity|].
  change (local_round_step (3#2) 0 LocalCacheHit (0 + 1)). constructor.
Qed.

Lemma timed_test_cold_step :
  machine_local_timed_step timed_test_model (3#2)
    (timed_test_cold, 0%Q) LocalCacheMiss
    (machine_round_prepared_after (timed_test_concrete_prepared timed_test_cold), (3#2)%Q).
Proof.
  change (machine_local_timed_step timed_test_model (3#2)
    (timed_test_cold, 0%Q)
    (machine_local_prepared_label (timed_test_concrete_prepared timed_test_cold))
    (machine_round_prepared_after (timed_test_concrete_prepared timed_test_cold),
      Qmax (0 + 1) (3#2))).
  constructor; [vm_compute; reflexivity|].
  change (local_round_step (3#2) 0 LocalCacheMiss (Qmax (0 + 1) (3#2))).
  constructor; vm_compute; discriminate.
Qed.

Example timed_warm_hit_is_contained_without_miss_replacement :
  exists output, In output timed_test_outputs /\
    collecting_timed_output_label output = LocalCacheHit /\
    collecting_timed_gamma (collecting_timed_after output)
      (machine_round_prepared_after (timed_test_concrete_prepared timed_test_warm), 1%Q).
Proof.
  eapply (@collecting_timed_prepare_contains timed_test_model (3#2)
    (timed_test_initial, 0%Q) (timed_test_warm, 0%Q)
    timed_test_outputs LocalCacheHit _).
  - split; [exact timed_test_initial_covers_warm|apply Qle_refl].
  - reflexivity.
  - exact timed_test_warm_step.
Qed.

Example timed_cold_miss_is_contained_by_same_miss_case :
  exists output, In output timed_test_outputs /\
    collecting_timed_output_label output = LocalCacheMiss /\
    collecting_timed_gamma (collecting_timed_after output)
      (machine_round_prepared_after (timed_test_concrete_prepared timed_test_cold), (3#2)%Q).
Proof.
  eapply (@collecting_timed_prepare_contains timed_test_model (3#2)
    (timed_test_initial, 0%Q) (timed_test_cold, 0%Q)
    timed_test_outputs LocalCacheMiss _).
  - split; [exact timed_test_initial_covers_cold|apply Qle_refl].
  - reflexivity.
  - exact timed_test_cold_step.
Qed.

Example timed_completed_miss_uses_maximum_not_sum :
  (snd (machine_round_prepared_after (timed_test_concrete_prepared timed_test_cold), (3#2)%Q) - 0
    <= local_round_charge (3#2) LocalCacheMiss)%Q.
Proof. exact (machine_local_timed_step_charge timed_test_cold_step). Qed.

Example timed_first_round_charge_is_not_an_opcode_constant :
  local_round_charge (3#2) LocalCacheHit <> local_round_charge (3#2) LocalCacheMiss.
Proof. vm_compute. discriminate. Qed.

Example timed_pending_service_derives_completed_round :
  exists afterClock,
    machine_local_timed_step timed_test_model (3#2)
      (timed_test_cold, 0%Q) LocalCacheMiss
      (machine_round_prepared_after (timed_test_concrete_prepared timed_test_cold), afterClock).
Proof.
  change (exists afterClock,
    machine_local_timed_step timed_test_model (3#2)
      (timed_test_cold, 0%Q)
      (machine_local_prepared_label (timed_test_concrete_prepared timed_test_cold))
      (machine_round_prepared_after (timed_test_concrete_prepared timed_test_cold), afterClock)).
  eapply machine_local_pending_completion with
    (pending := fun (_ : nat) (_ : Q) => True)
    (departure := fun (_ : nat) (arrival finish : Q) => (finish == arrival + (3#2))%Q).
  - split; [lra|]. split.
    + intros request arrival finish Hpending Hdeparture. split; lra.
    + intros request arrival Hpending. exists (arrival + (3#2))%Q. reflexivity.
  - vm_compute. reflexivity.
  - intro Hmiss. exact I.
Qed.

Print Assumptions timed_warm_hit_is_contained_without_miss_replacement.
Print Assumptions timed_cold_miss_is_contained_by_same_miss_case.
Print Assumptions timed_pending_service_derives_completed_round.
