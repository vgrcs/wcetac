(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Architectural source-prefix correspondence for the finite ordinary numeric
   profile. The prefix index counts retired source instructions, not rounds or
   elapsed time. It is a proof-only witness. No producer schedule is supplied.
   Initialization and preservation establish the local state premises; their
   definitions still apply to arbitrary well-formed annotations. This is not
   full ISA, parser/CFG, timing-charge or certificate acceptance soundness. *)
From Stdlib Require Import List Bool Arith ZArith Lia.
From WcetProof Require Import RegisterIdentity Word32 MachineInstructions MachineRetirement
  MachineRoundCore MachineRoundFacts MachineRoundOrdering MachineRoundPrefix MachineRoundOwnership
  MachineRoundOwnershipTransitions MachineOperandProvenance MachineOperandInvariant MachineStructuralInvariant MachineNumericInvariant
  MachineProgram MachineProgramOccurrences MachineProgramRetirement
  MachineBlocking MachineBlockingSoundness MachineBlockingPreservation.
Import ListNotations.
Local Open Scope nat_scope.

Inductive machine_program_sequential_prefix program (initial : register_file Z) :
    nat -> register_file Z -> Prop :=
| MachineSequentialInitial : machine_program_sequential_prefix program initial 0 initial
| MachineSequentialRetire retired before instruction results :
    machine_program_sequential_prefix program initial retired before ->
    nth_error (machine_program_code program) retired=Some instruction ->
    machine_eval_concrete (Some(InstructionOccurrence retired (machine_program_address program retired)))
      before instruction=Some results ->
    machine_program_sequential_prefix program initial (S retired)
      (register_write(machine_commit before results)R15
        (word_wrap(machine_program_address program retired+4))).

Theorem machine_program_sequential_prefix_deterministic program initial retired first second :
  machine_program_sequential_prefix program initial retired first ->
  machine_program_sequential_prefix program initial retired second -> first=second.
Proof.
  intros Hfirst; revert second.
  induction Hfirst as [|retired before instruction results Hprefix IH Hnth Heval];
    intros second Hsecond.
  - inversion Hsecond; reflexivity.
  - inversion Hsecond as [|n other other_instruction other_results Hprefix' Hnth' Heval']; subst.
    pose proof(IH _ Hprefix') as Efile; subst other.
    rewrite Hnth in Hnth'; inversion Hnth'; subst other_instruction.
    rewrite Heval in Heval'; inversion Heval'; reflexivity.
Qed.

Definition machine_program_architectural_prefix program initial core := exists retired,
  machine_round_live_interval core retired /\
  machine_program_sequential_prefix program initial retired (round_core_registers core).

Lemma machine_prepare_round_no_retirement_frame model core prepared :
  machine_prepare_round model core=RoundCoreSuccess prepared ->
  machine_round_observed_retires prepared=[] ->
  round_core_registers(machine_round_prepared_after prepared)=round_core_registers core.
Proof.
  intros Hp Hempty.
  assert(Houtputs : forall index slot output,
    In slot(machine_round_slot_list(round_core_slots core)) ->
    machine_round_advance_slot model core (machine_round_decode_index(round_core_slots core)) index slot=
      RoundCoreSuccess output -> machine_round_output_retirement output=None).
  { intros index slot output Hin Hadvance.
    destruct(machine_round_output_retirement output) as [retirement|] eqn:Hretire; [|reflexivity].
    destruct(machine_round_retirement_source _ _ _ _ _ _ _ Hadvance Hretire)
      as [task [instruction [Hslot [Hmem Hrest]]]]. subst slot.
    assert(Hobserved : In(round_core_task_occurrence task)(machine_round_observed_retires prepared)).
    { apply(machine_round_observed_retire_source _ _ _ _ Hp); exists task; auto. }
    rewrite Hempty in Hobserved; contradiction. }
  destruct(machine_prepare_round_execution _ _ _ Hp)
    as [chosen [issue [first [second [third [retirement
      [Hchosen [Hissue [Hfirst [Hsecond [Hthird [Hretired Hpub]]]]]]]]]]]].
  assert(Efirst : machine_round_output_retirement first=None).
  { eapply Houtputs; [unfold machine_round_slot_list; now left|exact Hfirst]. }
  assert(Esecond : machine_round_output_retirement second=None).
  { eapply Houtputs; [unfold machine_round_slot_list; right; now left|exact Hsecond]. }
  assert(Ethird : machine_round_output_retirement third=None).
  { eapply Houtputs; [unfold machine_round_slot_list; right; right; now left|exact Hthird]. }
  unfold machine_round_retirements in Hretired. rewrite Efirst,Esecond,Ethird in Hretired.
  destruct retirement; [discriminate|]. rewrite Hpub; reflexivity.
Qed.

Theorem machine_prepare_round_preserves_architectural_prefix program parameters initial core prepared :
  machine_prepare_round(machine_program_model program parameters)core=RoundCoreSuccess prepared ->
  machine_round_ordered core -> machine_program_occurrences_aligned program core ->
  machine_round_operands_current(machine_program_model program parameters)core ->
  machine_program_architectural_prefix program initial core ->
  machine_program_architectural_prefix program initial (machine_round_prepared_after prepared).
Proof.
  intros Hp Ho Haligned Hcurrent [retired [Hinterval Hprefix]].
  exists(retired+length(machine_round_observed_retires prepared)). split.
  - eapply machine_prepare_round_preserves_live_interval; eauto.
  - destruct(machine_round_retire_interval_word _ _ _ _ Hp Ho Hinterval)
      as [Hnone|[occurrence [Hone [Hnumber Hbound]]]].
    + rewrite Hnone,Nat.add_0_r,(machine_prepare_round_no_retirement_frame _ _ _ Hp Hnone).
      exact Hprefix.
    + destruct(machine_program_observed_retirement_effect _ _ _ _ _ _ Hp Ho Hinterval Haligned Hcurrent
        ltac:(rewrite Hone; now left))
        as [instruction [results [Hidentity [Hnth [Heval Hfile]]]]].
      rewrite Hone; simpl; rewrite Nat.add_1_r,Hfile.
      eapply MachineSequentialRetire; [exact Hprefix|exact Hnth|now rewrite <- Hidentity].
Qed.

Record machine_program_sequential_wf program parameters initial core : Prop := {
  machine_sequential_numeric : machine_numeric_wf(machine_program_model program parameters)core;
  machine_sequential_cursor : machine_program_cursor program core;
  machine_sequential_occurrences : machine_program_occurrences_aligned program core;
  machine_sequential_architecture : machine_program_architectural_prefix program initial core
}.

Theorem machine_program_initial_sequential_wf program parameters registers :
  machine_round_file_admitted registers=true ->
  machine_program_sequential_wf program parameters registers
    (machine_round_initial(machine_program_model program parameters)registers(machine_program_entry program)).
Proof.
  intros Hfile; constructor.
  - apply machine_initial_numeric_wf; exact Hfile.
  - apply machine_program_initial_cursor.
  - apply machine_program_initial_occurrences_aligned.
  - exists 0; split; [apply machine_round_initial_live_interval|constructor].
Qed.

Theorem machine_program_round_preserves_sequential_wf
    program parameters initial departures history core event final_history after :
  machine_program_admitted program=true ->
  machine_program_sequential_wf program parameters initial core ->
  machine_admitted_round(machine_program_model program parameters)departures
    history core event final_history after ->
  machine_program_sequential_wf program parameters initial after.
Proof.
  intros Hprogram [Hnumeric Hcursor Haligned Hprefix] Hround.
  destruct(machine_program_round_preserves_occurrences_aligned _ _ _ _ _ _ _ _
    Hprogram Hcursor Haligned Hround) as [Hcursor' Haligned'].
  constructor.
  - eapply machine_admitted_round_preserves_numeric_wf; eauto.
  - exact Hcursor'.
  - exact Haligned'.
  - assert(Hordered : machine_round_ordered core).
    { exact(machine_structural_ordered _ _ (machine_owned_structure _ _ (machine_numeric_structure _ _ Hnumeric))). }
    pose proof(machine_numeric_operands _ _ Hnumeric) as Hcurrent.
    destruct(machine_admitted_round_executable _ _ _ _ _ _ _ Hround)
      as [Hbegin|[_ [departure [_ Hresume]]]].
    + destruct(machine_round_begin_completed_preparation _ _ _ Hbegin) as [prepared [service [Hp ->]]].
      change(machine_program_architectural_prefix program initial(machine_round_prepared_after prepared)).
      eapply machine_prepare_round_preserves_architectural_prefix; eauto.
    + destruct(machine_round_resume_completed_preparation _ _ _ _ Hresume) as [prepared [service [Hp ->]]].
      change(machine_program_architectural_prefix program initial(machine_round_prepared_after prepared)).
      eapply machine_prepare_round_preserves_architectural_prefix; eauto.
Qed.

Theorem machine_program_run_preserves_sequential_wf
    program parameters initial departures history core events final_history after :
  machine_program_admitted program=true ->
  machine_program_sequential_wf program parameters initial core ->
  machine_admitted_run(machine_program_model program parameters)departures
    history core events final_history after ->
  machine_program_sequential_wf program parameters initial after.
Proof.
  intros Hprogram Hwf Hrun; revert Hwf. induction Hrun; intro Hwf; [exact Hwf|].
  apply IHHrun; eapply machine_program_round_preserves_sequential_wf; eauto.
Qed.

Theorem machine_program_drained_interval_complete program core retired :
  machine_program_terminal program core=true -> machine_round_live_interval core retired ->
  retired=length(machine_program_code program).
Proof.
  intros Hterminal [Hbound Hinterval].
  apply machine_program_terminal_spec in Hterminal as [Hissued [Hpc Hempty]].
  assert(Hnotlive : forall serial, ~ machine_round_live core serial).
  { intros serial [task [Hin Hserial]]. unfold machine_program_empty in Hempty.
    rewrite forallb_forall in Hempty. specialize(Hempty (RoundActive task) Hin); discriminate. }
  destruct(Nat.eq_dec retired (round_core_next_issue core)); [lia|].
  exfalso; apply(Hnotlive retired); apply Hinterval; lia.
Qed.

Theorem machine_program_terminal_sequential_result program parameters registers departures events history after :
  machine_program_admitted program=true -> machine_round_file_admitted registers=true ->
  machine_admitted_run(machine_program_model program parameters)departures []
    (machine_round_initial(machine_program_model program parameters)registers(machine_program_entry program))
    events history after -> machine_program_terminal program after=true ->
  machine_program_sequential_prefix program registers (length(machine_program_code program))
    (round_core_registers after).
Proof.
  intros Hprogram Hfile Hrun Hterminal.
  pose proof(machine_program_run_preserves_sequential_wf _ _ _ _ _ _ _ _ _ Hprogram
    (machine_program_initial_sequential_wf _ _ _ Hfile) Hrun) as Hwf.
  destruct(machine_sequential_architecture _ _ _ _ Hwf) as [retired [Hinterval Hprefix]].
  rewrite(machine_program_drained_interval_complete _ _ _ Hterminal Hinterval) in Hprefix.
  exact Hprefix.
Qed.

Print Assumptions machine_prepare_round_preserves_architectural_prefix.
Print Assumptions machine_program_run_preserves_sequential_wf.
Print Assumptions machine_program_terminal_sequential_result.
