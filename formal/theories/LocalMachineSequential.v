(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Architectural agreement for the SAME local completed-round execution used
   by the collecting checker. No LR service premise or alternate run is used. *)
From Stdlib Require Import List ZArith QArith.
From WcetProof Require Import RegisterIdentity MachineRoundCore
  MachineStructuralInvariant MachineNumericInvariant MachineRoundOwnership MachineProgram
  MachineProgramProgress MachineProgramOccurrences MachineProgramSequential MachineRankedRuns
  CollectingTimedRound LocalMachineProgram.

Theorem local_machine_step_preserves_sequential program parameters initial before label after :
  machine_program_admitted program = true ->
  local_machine_state_wf program parameters before ->
  machine_program_sequential_wf program (local_machine_bridge_parameters parameters) initial (fst before) ->
  local_machine_step program parameters before label after ->
  machine_program_sequential_wf program (local_machine_bridge_parameters parameters) initial (fst after).
Proof.
  intros Hp Hwf [Hnumeric Hcursor Haligned Hprefix] [_ Hstep].
  inversion Hstep as [core clock prepared afterClock Hprepare Htime]; subst.
  pose proof (local_machine_preparation_checked _ _ _ _ Hwf Hprepare) as Hchecked.
  constructor; cbn.
  - eapply machine_prepare_preserves_numeric_wf; eauto.
  - eapply machine_program_cursor_preserved; eauto.
  - eapply machine_prepare_round_preserves_occurrences_aligned; eauto.
  - eapply machine_prepare_round_preserves_architectural_prefix; eauto.
    + exact (machine_structural_ordered _ _
        (machine_owned_structure _ _ (machine_numeric_structure _ _ Hnumeric))).
    + exact (machine_numeric_operands _ _ Hnumeric).
Qed.

Theorem local_machine_path_preserves_sequential program parameters initial before labels after :
  machine_program_admitted program = true ->
  local_machine_state_wf program parameters before ->
  machine_program_sequential_wf program (local_machine_bridge_parameters parameters) initial (fst before) ->
  local_machine_path program parameters before labels after ->
  machine_program_sequential_wf program (local_machine_bridge_parameters parameters) initial (fst after).
Proof.
  intros Hp Hwf Hseq Hpath; revert Hwf Hseq.
  induction Hpath; intros Hwf Hseq; [exact Hseq|].
  apply IHHpath.
  - eapply local_machine_step_preserves; eauto.
  - eapply local_machine_step_preserves_sequential; eauto.
Qed.

Theorem local_machine_terminal_sequential_result program parameters registers labels after :
  machine_program_admitted program = true ->
  machine_round_file_admitted registers = true ->
  local_machine_path program parameters (local_machine_initial program parameters registers 0) labels after ->
  local_machine_terminal program after = true ->
  machine_program_sequential_prefix program registers (length (machine_program_code program))
    (round_core_registers (fst after)).
Proof.
  intros Hp Hr Hpath Hterminal.
  pose proof (local_machine_path_preserves_sequential _ _ _ _ _ _ Hp
    (local_machine_initial_wf _ _ _ _ Hr)
    (machine_program_initial_sequential_wf _ _ _ Hr) Hpath) as Hseq.
  destruct (machine_sequential_architecture _ _ _ _ Hseq) as [retired [Hinterval Hprefix]].
  rewrite (machine_program_drained_interval_complete _ _ _ Hterminal Hinterval) in Hprefix.
  exact Hprefix.
Qed.

Print Assumptions local_machine_terminal_sequential_result.
