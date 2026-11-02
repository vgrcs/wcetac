(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   The drained empty program has no transition and exact elapsed time zero.
   It needs no invariant/count/flow obligation and no artificial source/sink
   edge. This explicitly checked empty format is separate from the nonempty
   flow theorem, whose distinct source/sink premise remains unchanged. *)
From Stdlib Require Import List Bool Arith ZArith QArith.
From WcetProof Require Import Word32 MachineProgram MachineRoundCore
  MachineRankedRuns LocalMachineProgram CollectingFinite CollectingInvariant
  Count Flow CollectingCertificate CollectingFiniteCertificate.
Import ListNotations.
Local Open Scope Q_scope.

Definition collecting_empty_certificate := CollectingFiniteCertificate
  0 [] [] [] (CountGraph 0 0 [] []) (CountWitness [] [])
  (FlowGraph 0 0 0 []) (FlowWitness [] [] [] [] [] 0) [].
Definition collecting_empty_certificate_shape certificate :=
  match certificate with
  | CollectingFiniteCertificate O [] [] [] (CountGraph O O [] []) (CountWitness [] [])
      (FlowGraph O O O []) (FlowWitness [] [] [] [] [] bound) [] => Qeq_bool bound 0
  | _ => false
  end.
Definition collecting_check_empty program parameters registers certificate :=
  if machine_program_admitted program && local_machine_parameters_admitted parameters &&
     collecting_finite_registers_admitb registers then
    match machine_program_code program with
    | [] => if collecting_empty_certificate_shape certificate
            then CollectingAccepted 0 else CollectingInvalidEvidence
    | _ => CollectingUnknown
    end
  else CollectingUnknown.

Lemma collecting_empty_certificate_shape_canonical :
  collecting_empty_certificate_shape collecting_empty_certificate = true.
Proof. reflexivity. Qed.

Theorem collecting_empty_accepted_components program parameters registers certificate bound :
  collecting_check_empty program parameters registers certificate = CollectingAccepted bound ->
  machine_program_admitted program = true /\
  local_machine_parameters_admitted parameters = true /\
  collecting_finite_registers_admitb registers = true /\
  machine_program_code program = [] /\
  collecting_empty_certificate_shape certificate = true /\ bound = 0.
Proof.
  unfold collecting_check_empty.
  destruct (machine_program_admitted program && local_machine_parameters_admitted parameters &&
    collecting_finite_registers_admitb registers) eqn:Hadmit; [|discriminate].
  destruct (machine_program_code program) as [|instruction rest] eqn:Hcode; [|discriminate].
  destruct (collecting_empty_certificate_shape certificate) eqn:Hshape; [|discriminate].
  intros H; inversion H; subst bound.
  rewrite !andb_true_iff in Hadmit; tauto.
Qed.

Lemma collecting_empty_initial_terminal program parameters registers clock :
  machine_program_code program = [] ->
  local_machine_terminal program (local_machine_initial program parameters registers clock) = true.
Proof.
  intro Hempty.
  unfold local_machine_terminal,local_machine_initial,machine_program_terminal,
    machine_program_empty,machine_program_exit,machine_program_address.
  cbn [fst machine_round_initial round_core_next_issue round_core_fetch_pc round_core_slots
    machine_round_slot_list round_core_slot0 round_core_slot1 round_core_slot2 forallb].
  rewrite Hempty; cbn [List.length Nat.eqb Z.of_nat].
  rewrite Z.mul_0_r,Z.add_0_r,Z.eqb_refl; reflexivity.
Qed.

Theorem collecting_empty_initial_state program parameters registers state :
  machine_program_code program = [] ->
  collecting_initial_states program parameters registers state ->
  local_machine_terminal program state = true /\ snd state = 0.
Proof.
  intros Hempty [concrete [_ ->]]. split.
  - now apply collecting_empty_initial_terminal.
  - reflexivity.
Qed.

Theorem collecting_empty_initial_no_step program parameters registers before label after :
  machine_program_code program = [] ->
  collecting_initial_states program parameters registers before ->
  ~ local_machine_step program parameters before label after.
Proof.
  intros Hempty Hinitial [Hnonterminal _].
  pose proof (collecting_empty_initial_state _ _ _ _ Hempty Hinitial) as [Hterminal _].
  congruence.
Qed.

Theorem collecting_empty_initial_path program parameters registers before labels after :
  machine_program_code program = [] ->
  collecting_initial_states program parameters registers before ->
  local_machine_path program parameters before labels after ->
  labels = [] /\ after = before.
Proof.
  intros Hempty Hinitial Hpath. inversion Hpath; subst.
  - auto.
  - exfalso; eapply collecting_empty_initial_no_step; eauto.
Qed.

Theorem collecting_empty_accepted_sound program parameters registers certificate bound :
  collecting_check_empty program parameters registers certificate = CollectingAccepted bound ->
  (forall before labels after, collecting_initial_states program parameters registers before ->
    local_machine_path program parameters before labels after ->
    local_machine_maximal program parameters after ->
    local_machine_terminal program after = true /\ snd after <= bound) /\
  (forall states labels, collecting_initial_states program parameters registers (states 0%nat) ->
    ~ (forall index, local_machine_step program parameters (states index) (labels index) (states (S index)))) /\
  (forall before, collecting_initial_states program parameters registers before ->
    exists labels after, local_machine_path program parameters before labels after /\
      local_machine_terminal program after = true /\ snd after <= bound).
Proof.
  intros Hcheck; apply collecting_empty_accepted_components in Hcheck
    as [_ [_ [_ [Hempty [_ Hbound]]]]]; subst bound.
  split.
  - intros before labels after Hinitial Hpath _.
    destruct (collecting_empty_initial_path _ _ _ _ _ _ Hempty Hinitial Hpath) as [_ ->].
    destruct (collecting_empty_initial_state _ _ _ _ Hempty Hinitial) as [Hterminal Hclock].
    split; [exact Hterminal|rewrite Hclock; apply Qle_refl].
  - split.
    + intros states labels Hinitial Hsteps.
      exact (collecting_empty_initial_no_step _ _ _ _ _ _ Hempty Hinitial (Hsteps 0%nat)).
    + intros before Hinitial. exists [],before. split; [constructor|].
      destruct (collecting_empty_initial_state _ _ _ _ Hempty Hinitial) as [Hterminal Hclock].
      split; [exact Hterminal|rewrite Hclock; apply Qle_refl].
Qed.

Print Assumptions collecting_empty_initial_path.
Print Assumptions collecting_empty_accepted_sound.
