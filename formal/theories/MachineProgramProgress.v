(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Source-cursor preservation and progress for the finite ordinary profile.
   The rank counts pending logical stages and remaining source instructions;
   it is not a timing charge, a WCET, or a traversal bound for loops. *)
From Stdlib Require Import List Bool Arith ZArith Lia.
From WcetProof Require Import RegisterIdentity MachineInstructions MachineRetirement
  MachineRoundCore MachineRoundFacts MachineRoundTotality MachineRoundProgress
  MachineRoundPreservation MachineProgram.
Import ListNotations.
Local Open Scope Z_scope.

Theorem machine_program_prepare_total program parameters core :
  machine_program_admitted program = true ->
  machine_round_model_admitted (machine_program_model program parameters) = true ->
  machine_round_core_admitted (machine_program_model program parameters) core = true ->
  machine_program_cursor program core ->
  exists prepared, machine_prepare_round (machine_program_model program parameters) core = RoundCoreSuccess prepared.
Proof.
  intros Hp Hm Hc [Hbound Hpc]. apply machine_prepare_round_total; try assumption.
  - rewrite Hpc. eexists; apply machine_program_address_supported; assumption.
  - destruct (Nat.eq_dec (round_core_next_issue core) (length (machine_program_code program))) as [Heq|Hneq].
    + left. cbn [machine_program_model round_core_model_image].
      rewrite Hpc,Heq; apply machine_program_exit_absent.
    + right. rewrite Hpc.
      destruct (machine_program_instruction_at program parameters (round_core_next_issue core)
        (round_core_next_issue core) Hp ltac:(lia)) as [instruction [_ Hi]]. eauto.
Qed.

Lemma machine_program_issue_step program parameters core issue :
  machine_program_admitted program = true -> machine_program_cursor program core ->
  machine_round_prepare_issue (machine_program_model program parameters) core = RoundCoreSuccess issue ->
  (machine_round_issue_occurrence issue = None /\
    machine_round_issue_next_pc issue = round_core_fetch_pc core /\
    round_core_next_issue core = length (machine_program_code program)) \/
  (exists occurrence, machine_round_issue_occurrence issue = Some occurrence /\
    machine_round_issue_next_pc issue = machine_program_address program (S (round_core_next_issue core)) /\
    (round_core_next_issue core < length (machine_program_code program))%nat).
Proof.
  intros Hp [Hbound Hcursor].
  pose proof (machine_program_address_supported program (round_core_next_issue core)
    (round_core_next_issue core) Hp Hbound) as Hpc.
  rewrite <- Hcursor in Hpc.
  unfold machine_round_prepare_issue. rewrite Hpc.
  cbn [machine_program_model round_core_model_image].
  destruct (machine_program_image program (round_core_fetch_pc core)) as [found|] eqn:Himage.
  - destruct (machine_round_instruction (machine_program_model program parameters)
      (InstructionOccurrence (round_core_next_issue core) (round_core_fetch_pc core))) as [instruction|]; [|discriminate].
    intros H; inversion H; subst issue. right. eexists; split; [reflexivity|]. split.
    + cbn [machine_round_issue_next_pc]. unfold machine_program_address in Hcursor |- *; lia.
    + assert (round_core_next_issue core <> length (machine_program_code program)).
      { intros Heq. rewrite Hcursor,Heq in Himage.
        rewrite machine_program_exit_absent in Himage; discriminate. }
      lia.
  - intros H; inversion H; subst issue. left. split; [reflexivity|]. split; [reflexivity|].
    destruct (Nat.eq_dec (round_core_next_issue core) (length (machine_program_code program))); [assumption|].
    destruct (machine_program_instruction_at program parameters (round_core_next_issue core)
      (round_core_next_issue core) Hp ltac:(lia)) as [instruction [_ Hi]].
    apply machine_round_instruction_from_image in Hi as [Hfound _].
    cbn [machine_program_model round_core_model_image occurrence_address] in Hfound.
    rewrite <- Hcursor,Himage in Hfound; discriminate.
Qed.

Theorem machine_program_cursor_preserved program parameters core prepared :
  machine_program_admitted program = true -> machine_program_cursor program core ->
  machine_prepare_round (machine_program_model program parameters) core = RoundCoreSuccess prepared ->
  machine_program_cursor program (machine_round_prepared_after prepared).
Proof.
  intros Hp Hcursor Hprepare.
  destruct (machine_prepare_round_execution _ _ _ Hprepare)
    as [chosen [issue [first [second [third [retirement
      [Hchosen [Hissue [Hfirst [Hsecond [Hthird [Hretirement Hpub]]]]]]]]]]]].
  destruct chosen as [index|].
  - destruct (machine_program_issue_step _ _ _ _ Hp Hcursor Hissue)
      as [[Hnone [Hpc Hexit]]|[occurrence [Hsome [Hpc Hbound]]]];
      rewrite Hpub; unfold machine_program_cursor;
      cbn [machine_round_publish_preparation machine_round_prepared_after round_core_next_issue round_core_fetch_pc];
      rewrite ?Hnone,?Hsome,Hpc.
    + exact Hcursor.
    + split; [lia|reflexivity].
  - inversion Hissue; subst issue. rewrite Hpub; exact Hcursor.
Qed.

Theorem machine_program_no_issue_empty_terminal program parameters core prepared :
  machine_program_admitted program = true -> machine_program_cursor program core ->
  machine_prepare_round (machine_program_model program parameters) core = RoundCoreSuccess prepared ->
  machine_round_work core = 0%nat ->
  round_core_next_issue (machine_round_prepared_after prepared) = round_core_next_issue core ->
  machine_program_terminal program core = true.
Proof.
  intros Hp Hcursor Hprepare Hzero Hunchanged.
  destruct (machine_round_work_zero_reuse _ Hzero) as [index Hreuse].
  destruct (machine_prepare_round_execution _ _ _ Hprepare)
    as [chosen [issue [first [second [third [retirement
      [Hchosen [Hissue [Hfirst [Hsecond [Hthird [Hretirement Hpub]]]]]]]]]]]].
  rewrite Hreuse in Hchosen. subst chosen.
  destruct (machine_program_issue_step _ _ _ _ Hp Hcursor Hissue)
    as [[Hnone [Hpc Hexit]]|[occurrence [Hsome [Hpc Hbound]]]].
  - apply machine_program_terminal_spec; split; [exact Hexit|]. split.
    + destruct Hcursor as [_ ->]. now rewrite Hexit.
    + apply machine_round_work_zero; exact Hzero.
  - rewrite Hpub in Hunchanged.
    cbn [machine_round_publish_preparation machine_round_prepared_after round_core_next_issue] in Hunchanged.
    rewrite Hsome in Hunchanged; lia.
Qed.

Definition machine_program_rank program core : nat :=
  5 * (length (machine_program_code program) - round_core_next_issue core) + machine_round_work core.

Theorem machine_program_rank_decreases program parameters core prepared :
  machine_program_admitted program = true -> machine_program_cursor program core ->
  machine_prepare_round (machine_program_model program parameters) core = RoundCoreSuccess prepared ->
  machine_program_terminal program core = false ->
  (machine_program_rank program (machine_round_prepared_after prepared) < machine_program_rank program core)%nat.
Proof.
  intros Hp Hcursor Hprepare Hnonterminal.
  pose proof (machine_program_cursor_preserved _ _ _ _ Hp Hcursor Hprepare) as Hafter.
  destruct Hcursor as [Hbound Hpc]; destruct Hafter as [Hafterbound Hafterpc].
  pose proof (machine_prepare_round_work_bound _ _ _ Hprepare) as Hwork.
  destruct (machine_prepare_round_issue_counter _ _ _ Hprepare) as [Hsame|Hfresh].
  - assert (Hpositive : (0 < machine_round_work core)%nat).
    { destruct (Nat.eq_dec (machine_round_work core) 0); [|lia].
      pose proof (machine_program_no_issue_empty_terminal _ _ _ _ Hp (conj Hbound Hpc)
        Hprepare e Hsame) as Hterminal. congruence. }
    assert (Hzero : Nat.eqb (machine_round_work core) 0 = false) by (apply Nat.eqb_neq; lia).
    rewrite Hsame,Hzero in Hwork. unfold machine_program_rank; rewrite Hsame; lia.
  - unfold machine_program_rank. rewrite Hfresh in *.
    destruct (machine_round_work core =? 0)%nat; lia.
Qed.

Theorem machine_program_rank_set_service program core service :
  machine_program_rank program (machine_round_set_service core service) = machine_program_rank program core.
Proof. reflexivity. Qed.

Theorem machine_program_initial_rank program parameters registers :
  machine_program_rank program (machine_round_initial (machine_program_model program parameters)
    registers (machine_program_entry program)) = (5 * length (machine_program_code program))%nat.
Proof. unfold machine_program_rank,machine_round_work; simpl; lia. Qed.

Print Assumptions machine_program_prepare_total.
Print Assumptions machine_program_cursor_preserved.
Print Assumptions machine_program_rank_decreases.
