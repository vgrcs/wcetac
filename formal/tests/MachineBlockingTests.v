(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Executable phase/publication witnesses. These tests concern the declared
   ordinary numeric fragment. Accepting a causal departure operationally does
   not assert that its stream satisfies the separate LR service guarantee. *)
From Stdlib Require Import List ZArith QArith Qminmax.
From WcetProof Require Import RegisterIdentity Word32 CacheLRU MachineInstructions
  MachineRetirement LRService LRSemantics LRPendingEvents LRRoundHistory
  MachineRoundCore MachineBlocking.
Import ListNotations.
Local Open Scope Z_scope.

Definition mb_image address :=
  if Z.eqb address 0 then Some (RetirementNumeric (MachineMove R0 (MachineConstant 7)))
  else if Z.eqb address 4 then Some (RetirementNumeric (MachineMove R1 (MachineRegister R0)))
  else if Z.eqb address 8 then Some (RetirementNumeric (MachineMove R2 (MachineConstant 9)))
  else None.
Definition mb_model := MachineRoundModel mb_image 4 1%Q 1%Q 1%Q.
Definition mb_registers : register_file Z := fun _ => 0.
Definition mb_initial := machine_round_initial mb_model mb_registers 0.
Definition mb_departure := LRDepartureEvent 0 4%Q.
Definition mb_fast_departure := LRDepartureEvent 0 0%Q.
Definition mb_resumed := match machine_resume_round mb_model mb_initial mb_departure with
  | Some core => core | None => mb_initial end.
Definition mb_fast_resumed := match machine_resume_round mb_model mb_initial mb_fast_departure with
  | Some core => core | None => mb_initial end.

Example mb_cold_fetch_suspends_incoming_core :
  machine_begin_round mb_model mb_initial = RoundCoreSuccess (MachineAwait mb_initial).
Proof. vm_compute; reflexivity. Qed.

Example mb_pending_is_not_a_clock_spending_self_loop :
  machine_transition mb_model None (MachineAwait mb_initial) = RoundCoreSuccess None.
Proof. reflexivity. Qed.

Example mb_departure_at_boundary_has_no_transition :
  machine_transition mb_model (Some mb_departure) (MachineBoundary mb_initial) = RoundCoreSuccess None.
Proof. reflexivity. Qed.

Example mb_pending_request_uses_actual_clock_and_fresh_id :
  match machine_prepare_round mb_model mb_initial with
  | RoundCoreSuccess prepared => machine_round_prepared_request prepared
  | RoundCoreUnknown _ => None end = Some (LRPendingRequest 0 0 0%Q 1%Q).
Proof. vm_compute; reflexivity. Qed.

Example mb_wrong_departure_id_has_no_transition :
  machine_transition mb_model (Some (LRDepartureEvent 1 4%Q)) (MachineAwait mb_initial) =
    RoundCoreSuccess None.
Proof. vm_compute; reflexivity. Qed.

Example mb_departure_before_arrival_has_no_transition :
  machine_transition mb_model (Some (LRDepartureEvent 0 (-1)%Q)) (MachineAwait mb_initial) =
    RoundCoreSuccess None.
Proof. vm_compute; reflexivity. Qed.

(* The executable interface checks event identity/causality. It does not
   smuggle the calculated bound into the operational service definition. *)
Example mb_late_departure_can_resume_operationally :
  machine_resume_round mb_model mb_initial mb_departure = Some mb_resumed.
Proof. vm_compute; reflexivity. Qed.

Example mb_resume_publishes_one_boundary :
  machine_transition mb_model (Some mb_departure) (MachineAwait mb_initial) =
    RoundCoreSuccess (Some (MachineBoundary mb_resumed)).
Proof. vm_compute; reflexivity. Qed.

Example mb_resumed_clock_is_actual_departure :
  (lr_service_clock (round_core_service mb_resumed) == 4)%Q.
Proof. vm_compute; reflexivity. Qed.

Example mb_observed_finish_does_not_replace_virtual_history :
  (lr_service_envelope 1 1 (round_core_service mb_resumed) == 2)%Q.
Proof. vm_compute; reflexivity. Qed.

Example mb_resume_publishes_exactly_one_issue_and_request :
  round_core_next_issue mb_resumed = 1%nat /\ round_core_next_request mb_resumed = 1%nat /\
  round_core_fetch_pc mb_resumed = 4.
Proof. vm_compute; repeat split; reflexivity. Qed.

Example mb_resume_preserves_one_miss_phase :
  map (machine_round_is_phase RoundMissFI)
    (machine_round_slot_list (round_core_slots mb_resumed)) = [true;false;false].
Proof. vm_compute; reflexivity. Qed.

Example mb_recomputation_publishes_one_cache_access :
  round_core_cache mb_resumed 0 = Some (0%nat,0) /\
  round_core_cache mb_resumed 4 = None.
Proof. vm_compute; split; reflexivity. Qed.

Example mb_departure_cannot_be_consumed_again_at_boundary :
  machine_transition mb_model (Some mb_departure) (MachineBoundary mb_resumed) =
    RoundCoreSuccess None.
Proof. reflexivity. Qed.

Example mb_immediate_departure_still_spends_one_round :
  machine_resume_round mb_model mb_initial mb_fast_departure = Some mb_fast_resumed /\
  (lr_service_clock (round_core_service mb_fast_resumed) == 1)%Q.
Proof. vm_compute; split; reflexivity. Qed.

Example mb_actual_clock_may_precede_virtual_envelope :
  (lr_service_clock (round_core_service mb_fast_resumed) <
    lr_service_envelope 1 1 (round_core_service mb_fast_resumed))%Q.
Proof. vm_compute; reflexivity. Qed.

Example mb_next_actual_request_does_not_require_previous_envelope_elapsed :
  machine_begin_round mb_model mb_fast_resumed = RoundCoreSuccess (MachineAwait mb_fast_resumed) /\
  match machine_prepare_round mb_model mb_fast_resumed with
  | RoundCoreSuccess prepared => machine_round_prepared_request prepared
  | RoundCoreUnknown _ => None end = Some (LRPendingRequest 1 0 1%Q 1%Q).
Proof. vm_compute; split; reflexivity. Qed.

Definition mb_warm_cache : machine_round_cache :=
  fun address => if Z.eqb address 0 then Some (0%nat,0) else None.
Definition mb_warm := MachineRoundCore mb_registers 0 (round_core_slots mb_initial)
  0%nat 0%nat mb_warm_cache (round_core_service mb_initial).

Example mb_hit_completes_without_awaiting_a_departure :
  match machine_begin_round mb_model mb_warm with
  | RoundCoreSuccess (MachineBoundary after) =>
      (lr_service_clock (round_core_service after) == 1)%Q /\
      round_core_next_issue after = 1%nat /\ round_core_next_request after = 0%nat /\
      machine_round_is_phase RoundDI (round_core_slot0 (round_core_slots after)) = true
  | _ => False end.
Proof. vm_compute; repeat split; reflexivity. Qed.

Example mb_forged_await_for_a_hit_cannot_supply_a_successor :
  machine_transition mb_model (Some mb_departure) (MachineAwait mb_warm) = RoundCoreSuccess None.
Proof. vm_compute; reflexivity. Qed.

Definition mb_drained := machine_round_initial mb_model mb_registers 12.
Example mb_absent_instruction_image_spends_an_idle_round :
  match machine_begin_round mb_model mb_drained with
  | RoundCoreSuccess (MachineBoundary after) =>
      (lr_service_clock (round_core_service after) == 1)%Q /\
      round_core_next_issue after = 0%nat /\ round_core_next_request after = 0%nat
  | _ => False end.
Proof. vm_compute; repeat split; reflexivity. Qed.

Definition mb_pc_model := MachineRoundModel
  (fun _ => Some (RetirementNumeric (MachineMove PC (MachineConstant 4)))) 4 1%Q 1%Q 1%Q.
Example mb_unsupported_pc_destination_is_explicit_unknown :
  machine_begin_round mb_pc_model (machine_round_initial mb_pc_model mb_registers 0) =
    RoundCoreUnknown RoundUnsupportedInstruction.
Proof. vm_compute; reflexivity. Qed.

Example mb_forged_await_rechecks_instruction_admission :
  machine_transition mb_pc_model (Some mb_departure)
    (MachineAwait (machine_round_initial mb_pc_model mb_registers 0)) = RoundCoreSuccess None.
Proof. vm_compute; reflexivity. Qed.

(* An older MEM operation and one fresh miss advance in the same logical
   round. Their architectural publication waits for that round's departure. *)
Definition mb_retiring_task := MachineRoundTask (InstructionOccurrence 0 0) 4 RoundMEM
  mb_registers [(R0,7)] mb_warm_cache.
Definition mb_retiring := MachineRoundCore mb_registers 4
  (MachineRoundSlots (RoundActive mb_retiring_task) (RoundReusable RoundReady) (RoundReusable RoundReady))
  1%nat 1%nat mb_warm_cache
  {| lr_service_clock := 3%Q;
     lr_service_block := {| lr_busy_base := 0%Q; lr_busy_work := 1%Q |} |}.
Definition mb_retirement_departure := LRDepartureEvent 1 8%Q.

Example mb_miss_and_older_retirement_remain_unpublished_while_pending :
  machine_begin_round mb_model mb_retiring = RoundCoreSuccess (MachineAwait mb_retiring) /\
  register_read (round_core_registers mb_retiring) R0 = 0 /\
  round_core_next_issue mb_retiring = 1%nat.
Proof. vm_compute; repeat split; reflexivity. Qed.

Example mb_round_observations_publish_fetch_before_retirement :
  match machine_prepare_round mb_model mb_retiring with
  | RoundCoreSuccess prepared => machine_round_prepared_events prepared
  | RoundCoreUnknown _ => [] end =
  [RoundFetchObservation (InstructionOccurrence 1 4) false;
   RoundRetireObservation (InstructionOccurrence 0 0) 4 mb_warm_cache].
Proof. vm_compute; reflexivity. Qed.

Example mb_resume_publishes_older_mem_and_new_fetch_once :
  match machine_resume_round mb_model mb_retiring mb_retirement_departure with
  | Some after =>
      register_read (round_core_registers after) R0 = 7 /\
      register_read (round_core_registers after) R1 = 0 /\
      register_read (round_core_registers after) PC = 4 /\
      round_core_next_issue after = 2%nat /\ round_core_next_request after = 2%nat /\
      (lr_service_clock (round_core_service after) == 8)%Q /\
      round_core_slot0 (round_core_slots after) = RoundReusable RoundOldDone /\
      machine_round_is_phase RoundMissFI (round_core_slot1 (round_core_slots after)) = true
  | None => False end.
Proof. vm_compute; repeat split; reflexivity. Qed.
