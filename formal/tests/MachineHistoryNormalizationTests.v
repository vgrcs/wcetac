(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE. *)
From Stdlib Require Import List QArith Lqa.
From WcetProof Require Import LRService LRSemantics LRPendingEvents LRRoundHistory
  LRNormalization LRHistoryNormalization LRRoundNormalization MachineRoundCore
  MachineRequestTrace MachineBlockingSoundness MachineClockNormalization
  MachineHistoryNormalization MachineRoundCoreTests.
Import ListNotations.
Local Open Scope Q_scope.

Definition history_norm_departures : lr_departure_trace := fun _ => [].
Definition history_norm_empty := machine_round_set_service round_test_cold
  {| lr_service_clock := 10; lr_service_block := lr_service_block (lr_service_initial 2) |}.

Example history_norm_waiting_empty :
  machine_history_wf round_test_model history_norm_departures [] history_norm_empty.
Proof.
  constructor.
  - split; [change (0<=10); lra|apply lr_round_block_equiv_refl].
  - constructor.
  - constructor.
  - constructor.
  - constructor.
  - apply machine_request_fifo_nil.
  - intros request H; contradiction.
  - intros request H; contradiction.
Qed.
Example history_norm_explicit_origin_retains_the_whole_invariant :
  machine_history_wf_at round_test_model (0+ -10)
    (lr_trace_shift (-10) history_norm_departures) []
    (machine_clock_normalize 10 history_norm_empty).
Proof.
  change (machine_history_wf_at round_test_model (0+ -10)
    (lr_trace_shift (-10) history_norm_departures) (map (lr_request_shift (-10)) [])
    (machine_clock_normalize 10 history_norm_empty)).
  apply (machine_normalize_legacy_history round_test_model 10 history_norm_departures [] history_norm_empty).
  - intros earlier later Hle. exists []; reflexivity.
  - exact history_norm_waiting_empty.
Qed.
Example history_norm_zero_clock_does_not_reset_empty_origin :
  ~ machine_history_wf round_test_model (lr_trace_shift (-10) history_norm_departures) []
      (machine_clock_normalize 10 history_norm_empty).
Proof.
  intros [Hservice Hpositive Hids Hfresh Hpast Hfifo Hcompleted Hcausal].
  destruct Hservice as [_ [Hbase Hwork]]. vm_compute in Hbase. discriminate.
Qed.
Example history_norm_retains_source_cursor :
  round_core_next_issue (machine_clock_normalize 10 history_norm_empty) =
  round_core_next_issue history_norm_empty /\
  round_core_fetch_pc (machine_clock_normalize 10 history_norm_empty) =
  round_core_fetch_pc history_norm_empty.
Proof. split; reflexivity. Qed.
