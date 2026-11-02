(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   An executable clock-coordinate view, leaving the source cursor and all
   architectural/pipeline fields unchanged. This is not an occurrence rename,
   nor yet a bisimulation of complete machine rounds. LRNormalization and
   LRHistoryNormalization supply the service/history interpretation. *)
From Stdlib Require Import List Arith QArith Qminmax Bool Lqa.
From WcetProof Require Import LRArithmetic LRService LRSemantics LRNormalization
  LRPendingEvents LRHistoryNormalization LRRoundHistory
  MachineOwnership MachineRoundCore MachineBlocking MachineProgram.
Local Open Scope Q_scope.

Definition machine_clock_normalize origin core :=
  machine_round_set_service core (lr_state_shift (-origin) (round_core_service core)).

Theorem machine_clock_normalize_clock origin core :
  lr_service_clock (round_core_service (machine_clock_normalize origin core)) ==
  lr_service_clock (round_core_service core)-origin.
Proof. reflexivity. Qed.
Theorem machine_clock_normalize_envelope theta rho origin core :
  lr_service_envelope theta rho (round_core_service (machine_clock_normalize origin core)) ==
  lr_service_envelope theta rho (round_core_service core)-origin.
Proof. apply lr_state_shift_envelope. Qed.
Theorem machine_clock_normalize_zero core :
  lr_service_clock (round_core_service
    (machine_clock_normalize (lr_service_clock (round_core_service core)) core)) == 0.
Proof. simpl; ring. Qed.
Theorem machine_clock_normalize_source program origin core :
  machine_program_cursor program (machine_clock_normalize origin core) <->
  machine_program_cursor program core.
Proof. reflexivity. Qed.
Theorem machine_clock_normalize_terminal program origin core :
  machine_program_terminal program (machine_clock_normalize origin core) =
  machine_program_terminal program core.
Proof. reflexivity. Qed.
Theorem machine_clock_normalize_slots origin core :
  round_core_slots (machine_clock_normalize origin core) = round_core_slots core.
Proof. reflexivity. Qed.
Theorem machine_clock_normalize_registers origin core :
  round_core_registers (machine_clock_normalize origin core) = round_core_registers core.
Proof. reflexivity. Qed.
Theorem machine_clock_normalize_cache origin core :
  round_core_cache (machine_clock_normalize origin core) = round_core_cache core.
Proof. reflexivity. Qed.
Theorem machine_clock_normalize_reservations model origin core :
  machine_round_reservations model (machine_clock_normalize origin core) =
  machine_round_reservations model core.
Proof. reflexivity. Qed.
Theorem machine_clock_normalize_ids origin core :
  round_core_next_issue (machine_clock_normalize origin core) = round_core_next_issue core /\
  round_core_next_request (machine_clock_normalize origin core) = round_core_next_request core.
Proof. split; reflexivity. Qed.
Theorem machine_clock_normalize_admitted model origin core :
  machine_round_core_admitted model core = true ->
  origin <= lr_service_clock (round_core_service core) ->
  machine_round_core_admitted model (machine_clock_normalize origin core) = true.
Proof.
  intros Hadmit Horigin. unfold machine_round_core_admitted in *.
  change (machine_round_file_admitted (round_core_registers core) &&
    Qle_bool 0 (lr_service_clock (round_core_service core) + -origin) &&
    Qle_bool 0 (lr_busy_work (lr_service_block (round_core_service core))) &&
    List.forallb (machine_round_slot_admitted model core) (machine_round_slot_list (round_core_slots core)) &&
    frame_nodupb (List.flat_map machine_round_slot_id (machine_round_slot_list (round_core_slots core))) &&
    (List.length (List.filter (machine_round_is_phase RoundMissFI) (machine_round_slot_list (round_core_slots core))) <=? 1)%nat &&
    (List.length (List.filter (machine_round_is_phase RoundEX) (machine_round_slot_list (round_core_slots core))) <=? 1)%nat &&
    (List.length (List.filter (machine_round_is_phase RoundMEM) (machine_round_slot_list (round_core_slots core))) <=? 1)%nat &&
    (List.length (List.filter machine_round_is_old_done (machine_round_slot_list (round_core_slots core))) <=? 1)%nat = true).
  assert (Hclock : Qle_bool 0 (lr_service_clock (round_core_service core)+ -origin) = true)
    by (apply Qle_bool_iff; lra).
  rewrite Hclock. rewrite !andb_true_iff in *. tauto.
Qed.
Theorem machine_clock_normalize_at_boundary_admitted model core :
  machine_round_core_admitted model core = true ->
  machine_round_core_admitted model
    (machine_clock_normalize (lr_service_clock (round_core_service core)) core) = true.
Proof. intro H. apply machine_clock_normalize_admitted; [exact H|apply Qle_refl]. Qed.

Theorem machine_clock_normalize_elapsed origin before after :
  lr_service_clock (round_core_service (machine_clock_normalize origin after)) -
  lr_service_clock (round_core_service (machine_clock_normalize origin before)) ==
  lr_service_clock (round_core_service after)-lr_service_clock (round_core_service before).
Proof. apply lr_state_shift_elapsed. Qed.

Theorem machine_clock_normalize_request origin nextId size core :
  lr_round_request nextId size (round_core_service (machine_clock_normalize origin core)) =
  lr_request_shift (-origin) (lr_round_request nextId size (round_core_service core)).
Proof. reflexivity. Qed.
Theorem machine_clock_normalize_tick origin service :
  lr_state_equiv (machine_round_tick (lr_state_shift (-origin) service))
    (lr_state_shift (-origin) (machine_round_tick service)).
Proof.
  unfold lr_state_equiv,lr_block_equiv,machine_round_tick,lr_state_shift,lr_block_shift;
    simpl; repeat split; ring.
Qed.
Theorem machine_clock_normalize_departure rho origin service request departure :
  lr_state_equiv
    (lr_round_after rho (lr_state_shift (-origin) service)
      (lr_request_shift (-origin) request) (lr_departure_shift (-origin) departure))
    (lr_state_shift (-origin) (lr_round_after rho service request departure)).
Proof.
  split.
  - change (Qmax (lr_service_clock service+ -origin+1) (lr_departure_time departure+ -origin) ==
      Qmax (lr_service_clock service+1) (lr_departure_time departure)+ -origin).
    setoid_replace (lr_service_clock service+ -origin+1)
      with ((lr_service_clock service+1)+ -origin) by ring.
    apply lr_qmax_translation.
  - apply lr_block_shift_extension.
Qed.

Print Assumptions machine_clock_normalize_admitted.
