(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Independent dense ordinary programs and an explicit drained exit.
   The image is computed from the program, never supplied by an annotation.
   This intermediate profile contains no control transfer or data memory.
   Its boundary restriction is executable; absent arbitrary image entries
   are not source exits. The previous unrestricted round interface remains
   available as the semantic reference. *)
From Stdlib Require Import List Bool Arith ZArith Lia.
From WcetProof Require Import RegisterIdentity MachineInstructions MachineRetirement
  MachineRoundCore MachineBlocking.
Import ListNotations.
Local Open Scope Z_scope.

Record machine_program := MachineProgram {
  machine_program_entry : Z;
  machine_program_code : list machine_numeric_instruction
}.
Definition machine_program_address program index :=
  machine_program_entry program + 4 * Z.of_nat index.
Definition machine_program_exit program :=
  machine_program_address program (length (machine_program_code program)).
Fixpoint machine_program_image_from base code address : option retirement_instruction :=
  match code with
  | [] => None
  | instruction :: rest => if Z.eqb address base then Some (RetirementNumeric instruction)
      else machine_program_image_from (base+4) rest address
  end.
Definition machine_program_image program :=
  machine_program_image_from (machine_program_entry program) (machine_program_code program).
Definition machine_program_instruction_admitted instruction :=
  machine_numeric_admitted instruction && negb (retirement_writes_pc (RetirementNumeric instruction)).
Definition machine_program_admitted program :=
  (0 <=? machine_program_entry program) &&
  (machine_program_exit program <=? 4294967291) &&
  Z.eqb (machine_program_entry program mod 4) 0 &&
  forallb machine_program_instruction_admitted (machine_program_code program).

(* Only independent service/cache parameters are retained. The source program
   determines the entire immutable image of this profile. *)
Definition machine_program_model program parameters :=
  MachineRoundModel (machine_program_image program)
    (round_core_model_capacity parameters) (round_core_model_theta parameters)
    (round_core_model_rho parameters) (round_core_model_request_size parameters).
Definition machine_program_cursor program core :=
  (round_core_next_issue core <= length (machine_program_code program))%nat /\
  round_core_fetch_pc core = machine_program_address program (round_core_next_issue core).
Definition machine_program_cursorb program core :=
  (round_core_next_issue core <=? length (machine_program_code program))%nat &&
  Z.eqb (round_core_fetch_pc core) (machine_program_address program (round_core_next_issue core)).
Definition machine_program_empty core :=
  forallb (fun slot => match slot with RoundReusable _ => true | RoundActive _ => false end)
    (machine_round_slot_list (round_core_slots core)).
Definition machine_program_terminal program core :=
  Nat.eqb (round_core_next_issue core) (length (machine_program_code program)) &&
  Z.eqb (round_core_fetch_pc core) (machine_program_exit program) && machine_program_empty core.

Definition machine_program_transition program parameters input state :=
  let model := machine_program_model program parameters in
  let core := match state with MachineBoundary core | MachineAwait core => core end in
  if machine_program_admitted program && machine_round_model_admitted model then
    if machine_round_core_admitted model core && machine_program_cursorb program core then
      match state with
      | MachineBoundary core => if machine_program_terminal program core then RoundCoreSuccess None
          else machine_transition model input state
      | MachineAwait _ => machine_transition model input state
      end
    else RoundCoreUnknown RoundInvalidTask
  else RoundCoreUnknown RoundInvalidModel.

Lemma machine_program_cursorb_spec program core :
  machine_program_cursorb program core = true <-> machine_program_cursor program core.
Proof. unfold machine_program_cursorb,machine_program_cursor.
  rewrite andb_true_iff,Nat.leb_le,Z.eqb_eq; tauto. Qed.

Lemma machine_program_admitted_spec program :
  machine_program_admitted program = true <->
  0 <= machine_program_entry program /\ machine_program_exit program <= 4294967291 /\
  machine_program_entry program mod 4 = 0 /\
  Forall (fun instruction => machine_numeric_admitted instruction = true /\
    retirement_writes_pc (RetirementNumeric instruction) = false) (machine_program_code program).
Proof.
  unfold machine_program_admitted. rewrite !andb_true_iff,!Z.leb_le,Z.eqb_eq.
  assert (Hinstructions : forallb machine_program_instruction_admitted (machine_program_code program) = true <->
    Forall (fun instruction => machine_numeric_admitted instruction = true /\
      retirement_writes_pc (RetirementNumeric instruction) = false) (machine_program_code program)).
  { rewrite forallb_forall,Forall_forall. unfold machine_program_instruction_admitted.
    setoid_rewrite andb_true_iff. setoid_rewrite negb_true_iff. tauto. }
  rewrite Hinstructions; tauto.
Qed.

Lemma machine_program_image_nth base code index :
  machine_program_image_from base code (base + 4 * Z.of_nat index) =
    option_map RetirementNumeric (nth_error code index).
Proof.
  revert base index. induction code as [|instruction rest IH]; intros base index.
  - destruct index; reflexivity.
  - destruct index as [|index].
    + change ((if Z.eqb (base+0) base then Some (RetirementNumeric instruction)
        else machine_program_image_from (base+4) rest (base+0)) = Some (RetirementNumeric instruction)).
      rewrite Z.add_0_r,Z.eqb_refl; reflexivity.
    + change ((if Z.eqb (base+4*Z.of_nat (S index)) base then Some (RetirementNumeric instruction)
        else machine_program_image_from (base+4) rest (base+4*Z.of_nat (S index))) =
        option_map RetirementNumeric (nth_error rest index)).
      assert (Hneq : Z.eqb (base + 4 * Z.of_nat (S index)) base = false).
    { apply Z.eqb_neq; lia. }
    rewrite Hneq. replace (base + 4 * Z.of_nat (S index)) with ((base+4)+4*Z.of_nat index) by lia.
    apply IH.
Qed.

Theorem machine_program_exit_absent program :
  machine_program_image program (machine_program_exit program) = None.
Proof.
  unfold machine_program_image,machine_program_exit,machine_program_address.
  rewrite machine_program_image_nth.
  assert (Hnone : nth_error (machine_program_code program) (length (machine_program_code program)) = None)
    by (apply nth_error_None; lia).
  now rewrite Hnone.
Qed.

Theorem machine_program_address_supported program index number :
  machine_program_admitted program = true ->
  (index <= length (machine_program_code program))%nat ->
  occurrence_pc (Some (InstructionOccurrence number (machine_program_address program index))) =
    PcOperand (machine_program_address program index + 4).
Proof.
  intros Hprogram Hindex. apply machine_program_admitted_spec in Hprogram as [Hlo [Hhi [Halign _]]].
  apply occurrence_pc_supported; cbn [occurrence_address].
  - unfold machine_program_address,machine_program_exit in *.
    unfold machine_program_address in Hhi; lia.
  - unfold machine_program_address. rewrite Z.mul_comm,Z.mod_add by lia; exact Halign.
Qed.

Theorem machine_program_instruction_at program parameters index number :
  machine_program_admitted program = true ->
  (index < length (machine_program_code program))%nat ->
  exists instruction,
    nth_error (machine_program_code program) index = Some instruction /\
    machine_round_instruction (machine_program_model program parameters)
      (InstructionOccurrence number (machine_program_address program index)) = Some instruction.
Proof.
  intros Hprogram Hindex.
  destruct (nth_error (machine_program_code program) index) as [instruction|] eqn:Hnth.
  2: { apply nth_error_None in Hnth; lia. }
  exists instruction; split; [reflexivity|].
  pose proof (machine_program_address_supported program index number Hprogram ltac:(lia)) as Hpc.
  apply machine_program_admitted_spec in Hprogram as [_ [_ [_ Hall]]].
  rewrite Forall_forall in Hall. specialize (Hall instruction (nth_error_In _ _ Hnth)).
  destruct Hall as [Hnumeric Hpcwrite].
  unfold machine_round_instruction,retirement_lookup. rewrite Hpc.
  cbn [machine_program_model round_core_model_image occurrence_address].
  unfold machine_program_image,machine_program_address.
  rewrite machine_program_image_nth,Hnth. cbn [option_map retirement_instruction_admitted].
  rewrite Hnumeric,Hpcwrite; reflexivity.
Qed.

Theorem machine_program_initial_cursor program parameters registers :
  machine_program_cursor program (machine_round_initial (machine_program_model program parameters)
    registers (machine_program_entry program)).
Proof. split; [apply Nat.le_0_l|]. unfold machine_program_address; simpl; lia. Qed.

Lemma machine_program_cursor_set_service program core service :
  machine_program_cursor program (machine_round_set_service core service) <-> machine_program_cursor program core.
Proof. reflexivity. Qed.
Lemma machine_program_terminal_set_service program core service :
  machine_program_terminal program (machine_round_set_service core service) = machine_program_terminal program core.
Proof. reflexivity. Qed.

Theorem machine_program_terminal_spec program core :
  machine_program_terminal program core = true <->
  round_core_next_issue core = length (machine_program_code program) /\
  round_core_fetch_pc core = machine_program_exit program /\ machine_program_empty core = true.
Proof. unfold machine_program_terminal; rewrite !andb_true_iff,Nat.eqb_eq,Z.eqb_eq; tauto. Qed.

Theorem machine_program_terminal_stops program parameters input core :
  machine_program_admitted program = true ->
  machine_round_model_admitted (machine_program_model program parameters) = true ->
  machine_round_core_admitted (machine_program_model program parameters) core = true ->
  machine_program_cursor program core -> machine_program_terminal program core = true ->
  machine_program_transition program parameters input (MachineBoundary core) = RoundCoreSuccess None.
Proof.
  intros Hp Hm Hc Hcursor Hterminal. apply machine_program_cursorb_spec in Hcursor.
  unfold machine_program_transition. now rewrite Hp,Hm,Hc,Hcursor,Hterminal.
Qed.

Print Assumptions machine_program_instruction_at.
Print Assumptions machine_program_terminal_stops.
