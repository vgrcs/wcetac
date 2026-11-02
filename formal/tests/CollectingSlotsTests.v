(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   These witnesses intentionally include nonleast and unreachable annotations.
   Slot containment does not depend on reconstructing a producer history. *)
From Stdlib Require Import List ZArith QArith Lia.
From WcetProof Require Import RegisterIdentity Word32 CacheLRU MachineInstructions
  MachineRetirement LRService LRSemantics MachineRoundCore CollectingSlots.
Import ListNotations.
Local Open Scope Z_scope.

Definition collecting_test_bounds : register_file signed_interval :=
  fun _ => SignedInterval 0 10.
Definition collecting_test_actual : register_file Z := fun _ => 7.
Definition collecting_test_top : register_file signed_interval := fun _ => SignedInterval word_minimum word_maximum.
Definition collecting_test_current : register_file Z := fun _ => 100.
Definition collecting_test_occurrence := InstructionOccurrence 8 0.
Definition collecting_test_cache : machine_round_cache := fun _ => None.
Definition collecting_test_instruction := MachineBinary MachineAdd R0 R0 (MachineConstant 1).
Definition collecting_test_image address :=
  if Z.eqb address 0 then Some (RetirementNumeric collecting_test_instruction) else None.
Definition collecting_test_model := MachineRoundModel collecting_test_image 2 0 1 1.
Definition collecting_test_task := CollectingTask collecting_test_occurrence 4 RoundEX
  collecting_test_bounds [] collecting_test_cache.
Definition collecting_test_concrete_task := MachineRoundTask collecting_test_occurrence 4 RoundEX
  collecting_test_actual [] collecting_test_cache.
Definition collecting_test_core := CollectingCore collecting_test_top 4
  (CollectingSlots (CollectingActive collecting_test_task)
    (CollectingReusable RoundReady) (CollectingReusable RoundOldDone)) 9 3 collecting_test_cache.
Definition collecting_test_concrete_core := MachineRoundCore collecting_test_current 4
  (MachineRoundSlots (RoundActive collecting_test_concrete_task)
    (RoundReusable RoundReady) (RoundReusable RoundOldDone)) 9 3 collecting_test_cache
  (lr_service_initial 0).

Lemma collecting_test_bounds_cover : machine_registers_gamma collecting_test_bounds collecting_test_actual.
Proof. intro key; unfold collecting_test_bounds, collecting_test_actual, interval_gamma;
  simpl; unfold word_minimum, word_maximum; lia. Qed.
Lemma collecting_test_top_cover : machine_registers_gamma collecting_test_top collecting_test_current.
Proof. intro key; unfold collecting_test_top, collecting_test_current, interval_gamma;
  simpl; unfold word_minimum, word_maximum; lia. Qed.
Lemma collecting_test_task_cover : collecting_task_gamma collecting_test_task collecting_test_concrete_task.
Proof. constructor; try reflexivity; [apply collecting_test_bounds_cover|constructor|apply cache_empty_contains]. Qed.
Lemma collecting_test_core_cover : collecting_core_gamma collecting_test_core collecting_test_concrete_core.
Proof.
  constructor; try reflexivity.
  - apply collecting_test_top_cover.
  - constructor; constructor; apply collecting_test_task_cover.
  - apply cache_empty_contains.
Qed.

Definition collecting_test_results output := match output with
| RoundCoreSuccess result => match collecting_output_slot result with
    | CollectingActive task => Some (collecting_task_results task)
    | _ => None end
| _ => None end.
Example collecting_interval_execution_retains_nonleast_results :
  collecting_test_results (collecting_advance_slot collecting_test_model collecting_test_core None 0
    (CollectingActive collecting_test_task)) = Some [(R0,SignedInterval 1 11)].
Proof. vm_compute; reflexivity. Qed.
Example collecting_interval_execution_covers_actual_seven :
  exists abstract actual,
    collecting_advance_slot collecting_test_model collecting_test_core None 0
      (CollectingActive collecting_test_task) = RoundCoreSuccess abstract /\
    machine_round_advance_slot collecting_test_model collecting_test_concrete_core None 0
      (RoundActive collecting_test_concrete_task) = RoundCoreSuccess actual /\
    collecting_output_gamma abstract actual.
Proof.
  assert (Hstep : exists result,
    collecting_advance_slot collecting_test_model collecting_test_core None 0
      (CollectingActive collecting_test_task) = RoundCoreSuccess result).
  { vm_compute; eauto. }
  destruct Hstep as [result Hresult].
  destruct (collecting_advance_slot_contains _ _ _ _ _ _ _ _ collecting_test_core_cover
    (CollectingActiveContains _ _ collecting_test_task_cover) Hresult) as [actual [Hactual Hgamma]].
  exists result, actual; auto.
Qed.
Example collecting_old_done_has_priority_over_ready :
  collecting_reuse_index (collecting_core_slots collecting_test_core) = Some 2%nat.
Proof. reflexivity. Qed.
Example collecting_capture_preserves_own_pc :
  register_read (collecting_capture collecting_test_core collecting_test_occurrence) PC =
    SignedInterval 4 4.
Proof. vm_compute; reflexivity. Qed.
Example collecting_instruction_uses_interval_operands_not_current_file :
  collecting_test_results (collecting_advance_slot collecting_test_model collecting_test_core None 0
    (CollectingActive collecting_test_task)) <> Some [(R0,SignedInterval 101 101)].
Proof. vm_compute; discriminate. Qed.

Definition collecting_test_invalid_task := CollectingTask collecting_test_occurrence 4 RoundEX
  (fun _ => SignedInterval 10 0) [] collecting_test_cache.
Example collecting_invalid_interval_returns_unknown :
  collecting_advance_slot collecting_test_model collecting_test_core None 0
    (CollectingActive collecting_test_invalid_task) = RoundCoreUnknown RoundInvalidResults.
Proof. vm_compute; reflexivity. Qed.
Example collecting_missing_retirement_write_is_not_covered :
  ~ collecting_task_gamma
    (CollectingTask collecting_test_occurrence 4 RoundMEM collecting_test_bounds [] collecting_test_cache)
    (MachineRoundTask collecting_test_occurrence 4 RoundMEM collecting_test_actual [(R0,8)] collecting_test_cache).
Proof. intro H; pose proof (collecting_task_results_contain _ _ H) as Hresults; inversion Hresults. Qed.

Definition collecting_test_warm_cache : machine_round_cache :=
  fun address => if Z.eqb address 0 then Some (0%nat,0) else None.
Example collecting_no_initial_must_facts_cover_a_warm_cache :
  collecting_core_gamma (collecting_initial collecting_test_top 0 collecting_test_cache)
    (MachineRoundCore collecting_test_current 0
      (MachineRoundSlots (RoundReusable RoundReady) (RoundReusable RoundReady)
        (RoundReusable RoundReady)) 0 0 collecting_test_warm_cache (lr_service_initial 0)).
Proof. apply collecting_initial_unknown_cache_contains, collecting_test_top_cover. Qed.
Example collecting_absent_must_fact_is_not_a_concrete_miss :
  cache_hit collecting_test_cache 0 = false /\ cache_hit collecting_test_warm_cache 0 = true.
Proof. split; reflexivity. Qed.

Print Assumptions collecting_interval_execution_covers_actual_seven.
