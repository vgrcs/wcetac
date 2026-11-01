(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Value and task-admission preservation for the existing executable numeric
   round. This preserves its boolean admission, not a richer source machine
   invariant or frontend/CFG correspondence. *)
From Stdlib Require Import List Bool Arith ZArith Lia.
From WcetProof Require Import RegisterIdentity Word32 WordBits WordShifts CacheLRU
  MachineInstructions MachineRetirement MachineRoundCore MachineRoundFacts.
Import ListNotations.
Local Open Scope Z_scope.

Lemma machine_round_file_spec file : machine_round_file_admitted file = true <->
  forall key, (key < 16)%nat -> word_minimum <= file key <= word_maximum.
Proof.
  unfold machine_round_file_admitted; rewrite forallb_forall.
  split; intros H key Hkey.
  - specialize (H key ltac:(apply in_seq; lia)).
    rewrite andb_true_iff,!Z.leb_le in H; exact H.
  - apply in_seq in Hkey. rewrite andb_true_iff,!Z.leb_le; apply H; lia.
Qed.

Lemma machine_round_write_admitted file name word :
  machine_round_file_admitted file = true -> word_minimum <= word <= word_maximum ->
  machine_round_file_admitted (register_write file name word) = true.
Proof.
  rewrite !machine_round_file_spec. intros Hfile Hword key Hkey.
  unfold register_write; destruct (Nat.eqb key (register_key name)); auto.
Qed.

Theorem machine_round_capture_admitted core occurrence :
  machine_round_file_admitted (round_core_registers core) = true ->
  machine_round_file_admitted (machine_round_capture core occurrence) = true.
Proof.
  intros Hfile; unfold machine_round_capture; destruct (occurrence_pc (Some occurrence)); auto.
  apply machine_round_write_admitted; auto using word_wrap_range.
Qed.

Lemma machine_round_read_range occurrence file name word :
  machine_round_file_admitted file = true ->
  machine_read_concrete occurrence file name = Some word ->
  word_minimum <= word <= word_maximum.
Proof.
  intros Hfile; unfold machine_read_concrete.
  destruct (register_eqb name CPSR) eqn:Hnot; [discriminate|].
  destruct (register_eqb name R15).
  - destruct (occurrence_pc occurrence); [|discriminate].
    intros H; inversion H; apply word_wrap_range.
  - intros H; inversion H; subst. apply (proj1 (machine_round_file_spec file) Hfile).
    destruct name; cbn in *; lia || discriminate.
Qed.

Lemma machine_round_operand_range occurrence file operand word :
  machine_round_file_admitted file = true ->
  machine_operand_concrete occurrence file operand = Some word ->
  word_minimum <= word <= word_maximum.
Proof.
  destruct operand; cbn; [apply machine_round_read_range|].
  intros _ H; inversion H; apply word_wrap_range.
Qed.

Definition machine_round_word_top := SignedInterval word_minimum word_maximum.
Lemma machine_round_word_top_wf : interval_well_formed machine_round_word_top.
Proof. unfold machine_round_word_top,interval_well_formed; cbn; unfold word_minimum,word_maximum; lia. Qed.
Lemma machine_round_word_top_contains word : word_minimum <= word <= word_maximum ->
  interval_gamma machine_round_word_top word.
Proof. intros H; split; exact H. Qed.

Lemma machine_round_binary_range operation x y :
  word_minimum <= x <= word_maximum -> word_minimum <= y <= word_maximum ->
  word_minimum <= machine_binary_concrete operation x y <= word_maximum.
Proof.
  intros Hx Hy. pose proof (machine_round_word_top_contains _ Hx) as Hgx.
  pose proof (machine_round_word_top_contains _ Hy) as Hgy.
  destruct operation; cbn [machine_binary_concrete]; try apply word_wrap_range.
  - exact (proj1 (interval_bitwise_contains BitsAnd machine_round_word_top machine_round_word_top
      x y machine_round_word_top_wf machine_round_word_top_wf Hgx Hgy)).
  - exact (proj1 (interval_bitwise_contains BitsOr machine_round_word_top machine_round_word_top
      x y machine_round_word_top_wf machine_round_word_top_wf Hgx Hgy)).
  - exact (proj1 (interval_bitwise_contains BitsXor machine_round_word_top machine_round_word_top
      x y machine_round_word_top_wf machine_round_word_top_wf Hgx Hgy)).
  - exact (proj1 (interval_bic_contains machine_round_word_top machine_round_word_top
      x y machine_round_word_top_wf machine_round_word_top_wf Hgx Hgy)).
Qed.

Lemma machine_round_shift_range operation x amount :
  word_minimum <= x <= word_maximum -> 0 <= amount ->
  word_minimum <= concrete_shift operation x amount <= word_maximum.
Proof.
  intros Hx Ha; destruct operation; cbn [concrete_shift].
  - unfold concrete_lsl; destruct (32 <=? amount); [unfold word_minimum,word_maximum; lia|apply word_wrap_range].
  - unfold concrete_lsr; destruct (amount =? 0) eqn:Hz; [exact Hx|].
    destruct (32 <=? amount); [unfold word_minimum,word_maximum; lia|].
    apply logical_shift_range; [apply word_unsigned_range|apply Z.eqb_neq in Hz; lia].
  - unfold concrete_asr. apply signed_shiftr_range; [exact Hx|lia].
Qed.

Definition machine_round_results_bounded results :=
  Forall (fun result : register_name * Z => word_minimum <= snd result <= word_maximum) results.

Theorem machine_round_evaluation_bounded occurrence file instruction results :
  machine_round_file_admitted file = true ->
  machine_eval_concrete occurrence file instruction = Some results ->
  machine_round_results_bounded results.
Proof.
  intros Hfile. unfold machine_eval_concrete.
  destruct (machine_numeric_admitted instruction) eqn:Hadmitted; [|discriminate].
  destruct instruction; cbn;
    repeat match goal with
    | |- context [machine_read_concrete ?o ?f ?n] =>
        destruct (machine_read_concrete o f n) as [|] eqn:?
    | |- context [machine_operand_concrete ?o ?f ?n] =>
        destruct (machine_operand_concrete o f n) as [|] eqn:?
    end; cbn; try discriminate;
    intros H; inversion H; subst results; unfold machine_round_results_bounded;
    repeat match goal with
    | Hread : machine_read_concrete _ _ _ = Some _ |- _ =>
        apply (machine_round_read_range _ _ _ _ Hfile) in Hread
    | Hop : machine_operand_concrete _ _ _ = Some _ |- _ =>
        apply (machine_round_operand_range _ _ _ _ Hfile) in Hop
    end.
  - constructor; [cbn; apply machine_round_binary_range; assumption|constructor].
  - constructor; [assumption|constructor].
  - constructor; [|constructor]. cbn.
    exact (proj1 (interval_complement_bitwise_contains machine_round_word_top z
      (machine_round_word_top_contains _ Heqo))).
  - constructor; [|constructor]. cbn. apply machine_round_shift_range; [assumption|].
    cbn [machine_numeric_admitted] in Hadmitted.
    apply andb_true_iff in Hadmitted as [_ Hshift].
    pose proof (immediate_shift_is_supported _ _ Hshift); lia.
  - constructor; [|constructor]. cbn. apply machine_round_shift_range; [assumption|].
    pose proof (Z.mod_pos_bound z0 256 ltac:(lia)); lia.
  - constructor; [cbn; apply word_wrap_range|]. constructor; [|constructor]. cbn.
    exact (proj1 (machine_high_product_contains
      (machine_round_word_top_contains _ Heqo) (machine_round_word_top_contains _ Heqo0))).
Qed.

Theorem machine_round_commit_admitted file results :
  machine_round_file_admitted file = true -> machine_round_results_bounded results ->
  machine_round_file_admitted (machine_commit file results) = true.
Proof.
  intros Hfile Hresults; revert file Hfile.
  induction Hresults as [|[name word] rest Hword Hrest IH]; intros file Hfile; cbn; auto.
  apply IH,machine_round_write_admitted; assumption.
Qed.

Theorem machine_round_retirement_admitted file results target :
  machine_round_file_admitted file = true -> machine_round_results_bounded results ->
  machine_round_file_admitted (retirement_registers
    (retirement_finish_concrete (machine_commit file results) target)) = true.
Proof.
  intros Hfile Hresults. apply machine_round_write_admitted; [|apply word_wrap_range].
  now apply machine_round_commit_admitted.
Qed.

Theorem machine_round_task_counter_monotone model before after task :
  (round_core_next_issue before <= round_core_next_issue after)%nat ->
  machine_round_task_admitted model before task = true ->
  machine_round_task_admitted model after task = true.
Proof.
  intros Hcounter; unfold machine_round_task_admitted; rewrite !andb_true_iff.
  intros [Hserial Htask]; split; [apply Nat.ltb_lt in Hserial; apply Nat.ltb_lt; lia|exact Htask].
Qed.

Theorem machine_round_advance_admitted model core after chosen index slot output :
  machine_round_file_admitted (round_core_registers core) = true ->
  machine_round_slot_admitted model core slot = true ->
  (round_core_next_issue core <= round_core_next_issue after)%nat ->
  machine_round_advance_slot model core chosen index slot = RoundCoreSuccess output ->
  machine_round_slot_admitted model after (machine_round_output_slot output) = true /\
  forall retired, machine_round_output_retirement output = Some retired ->
    machine_round_file_admitted (machine_round_retired_registers retired) = true.
Proof.
  intros Hfile Hslot Hcounter. destruct slot as [reuse|task]; cbn [machine_round_advance_slot].
  - intros H; inversion H; subst output; split; [reflexivity|intros; discriminate].
  - destruct (machine_round_instruction model (round_core_task_occurrence task)) as [instruction|] eqn:Hi;
      [|discriminate].
    cbn [machine_round_slot_admitted] in Hslot.
    pose proof (machine_round_task_counter_monotone _ _ _ _ Hcounter Hslot) as Hafter.
    unfold machine_round_task_admitted in Hslot,Hafter.
    destruct (occurrence_pc (Some (round_core_task_occurrence task))) as [pc|] eqn:Hpc;
      [|rewrite andb_false_r in Hslot; discriminate].
    rewrite Hi in Hslot,Hafter.
    destruct (round_core_task_phase task) eqn:Hphase.
    + intros H; inversion H; subst output; split; [|intros; discriminate].
      change (machine_round_task_admitted model after (machine_round_task_phase_set task RoundDI) = true).
      unfold machine_round_task_admitted. cbn [machine_round_task_phase_set
        round_core_task_occurrence round_core_task_sequential_pc round_core_task_phase].
      now rewrite Hpc,Hi.
    + destruct (machine_round_chosen chosen index && machine_round_dependencies_clear model core instruction).
      * intros H; inversion H; subst output; split; [|intros; discriminate].
        change (machine_round_task_admitted model after (machine_round_task_decoded core task) = true).
        unfold machine_round_task_admitted. cbn [machine_round_task_decoded
          round_core_task_occurrence round_core_task_sequential_pc round_core_task_phase round_core_task_operands].
        rewrite Hpc,Hi,(machine_round_capture_admitted _ _ Hfile); exact Hafter.
      * intros H; inversion H; subst output; split; [|intros; discriminate].
        change (machine_round_task_admitted model after task = true).
        unfold machine_round_task_admitted. now rewrite Hpc,Hi,Hphase.
    + destruct (machine_eval_concrete (Some (round_core_task_occurrence task))
        (round_core_task_operands task) instruction) as [results|] eqn:Heval; [|discriminate].
      intros H; inversion H; subst output; split; [|intros; discriminate].
      change (machine_round_task_admitted model after (machine_round_task_executed task results) = true).
      unfold machine_round_task_admitted. cbn [machine_round_task_executed
        round_core_task_occurrence round_core_task_sequential_pc round_core_task_phase round_core_task_operands
        round_core_task_results]. rewrite Hpc,Hi,Heval.
      destruct (list_eq_dec machine_round_result_eq_dec results results); [now rewrite andb_true_r|contradiction].
    + intros H; inversion H; subst output; split; [reflexivity|].
      intros retired Hret; inversion Hret; subst retired; cbn.
      rewrite !andb_true_iff in Hslot. destruct Hslot as [_ [_ [Hoperands Hresults]]].
      destruct (machine_eval_concrete (Some (round_core_task_occurrence task))
        (round_core_task_operands task) instruction) as [results|] eqn:Heval; [|discriminate].
      destruct (list_eq_dec machine_round_result_eq_dec (round_core_task_results task) results);
        [|discriminate]. subst results.
      apply machine_round_retirement_admitted; [exact Hfile|].
      eapply machine_round_evaluation_bounded; eauto.
Qed.

Theorem machine_round_issue_admitted model core after issue :
  machine_round_prepare_issue model core = RoundCoreSuccess issue ->
  round_core_next_issue after =
    match machine_round_issue_occurrence issue with Some _ => S (round_core_next_issue core)
    | None => round_core_next_issue core end ->
  machine_round_slot_admitted model after (machine_round_issue_slot issue) = true.
Proof.
  unfold machine_round_prepare_issue.
  destruct (occurrence_pc (Some (InstructionOccurrence (round_core_next_issue core) (round_core_fetch_pc core))))
    as [pc|] eqn:Hpc; [|discriminate].
  destruct (round_core_model_image model (round_core_fetch_pc core));
    [|intros H; inversion H; reflexivity].
  destruct (machine_round_instruction model
    (InstructionOccurrence (round_core_next_issue core) (round_core_fetch_pc core))) as [instruction|] eqn:Hi;
    [|discriminate].
  intros H; inversion H; subst issue. cbn. intros Hcounter.
  unfold machine_round_task_admitted; cbn [round_core_task_occurrence round_core_task_sequential_pc
    round_core_task_phase occurrence_number]. rewrite Hcounter,Hpc,Hi,Z.eqb_refl.
  destruct (cache_hit (round_core_cache core) (round_core_fetch_pc core)); cbn;
    rewrite Nat.leb_refl; reflexivity.
Qed.

Print Assumptions machine_round_evaluation_bounded.
Print Assumptions machine_round_advance_admitted.
Print Assumptions machine_round_issue_admitted.

Theorem machine_prepare_round_values model core prepared :
  machine_prepare_round model core = RoundCoreSuccess prepared ->
  machine_round_file_admitted (round_core_registers (machine_round_prepared_after prepared)) = true /\
  forallb (machine_round_slot_admitted model (machine_round_prepared_after prepared))
    (machine_round_slot_list (round_core_slots (machine_round_prepared_after prepared))) = true.
Proof.
  intros Hprepare.
  destruct (machine_prepare_round_inputs _ _ _ Hprepare) as [_ [Hcore _]].
  pose proof (machine_round_admitted_registers _ _ Hcore) as Hfile.
  pose proof (machine_round_admitted_slots _ _ Hcore) as Hslots.
  assert (Hcounter : (round_core_next_issue core <=
    round_core_next_issue (machine_round_prepared_after prepared))%nat).
  { destruct (machine_prepare_round_issue_counter _ _ _ Hprepare) as [Heq|Heq]; rewrite Heq; lia. }
  destruct (machine_prepare_round_execution _ _ _ Hprepare)
    as [chosen [issue [first [second [third [retirement
      [Hchosen [Hissue [Hfirst [Hsecond [Hthird [Hretired Hpub]]]]]]]]]]]].
  change (machine_round_slot_admitted model core (round_core_slot0 (round_core_slots core)) &&
    (machine_round_slot_admitted model core (round_core_slot1 (round_core_slots core)) &&
    (machine_round_slot_admitted model core (round_core_slot2 (round_core_slots core)) && true)) = true) in Hslots.
  rewrite !andb_true_iff in Hslots. destruct Hslots as [Hs0 [Hs1 [Hs2 _]]].
  destruct (machine_round_advance_admitted _ _ _ _ _ _ _ Hfile Hs0 Hcounter Hfirst) as [H0 Hr0].
  destruct (machine_round_advance_admitted _ _ _ _ _ _ _ Hfile Hs1 Hcounter Hsecond) as [H1 Hr1].
  destruct (machine_round_advance_admitted _ _ _ _ _ _ _ Hfile Hs2 Hcounter Hthird) as [H2 Hr2].
  assert (Hissued : machine_round_slot_admitted model (machine_round_prepared_after prepared)
    (machine_round_issue_slot issue) = true).
  { destruct chosen.
    - eapply machine_round_issue_admitted; [exact Hissue|]. rewrite Hpub; reflexivity.
    - inversion Hissue; subst issue; reflexivity. }
  assert (Hretirement : match retirement with
    | None => True
    | Some retired => machine_round_file_admitted (machine_round_retired_registers retired) = true end).
  { assert (Hall : Forall (fun retired => machine_round_file_admitted
        (machine_round_retired_registers retired) = true) (machine_round_retirements first second third)).
    { unfold machine_round_retirements; rewrite !Forall_app; repeat split.
      - destruct (machine_round_output_retirement first) as [r|] eqn:Hr; constructor; auto.
      - destruct (machine_round_output_retirement second) as [r|] eqn:Hr; constructor; auto.
      - destruct (machine_round_output_retirement third) as [r|] eqn:Hr; constructor; auto. }
    rewrite Hretired in Hall. destruct retirement; [inversion Hall; assumption|exact I]. }
  split.
  - rewrite Hpub. change (machine_round_file_admitted
      (match retirement with Some retired => machine_round_retired_registers retired
        | None => round_core_registers core end) = true).
    destruct retirement; assumption.
  - apply forallb_forall. intros slot Hin.
    rewrite Hpub in Hin.
    change (In slot
      [if machine_round_chosen chosen 0 then machine_round_issue_slot issue else machine_round_output_slot first;
       if machine_round_chosen chosen 1 then machine_round_issue_slot issue else machine_round_output_slot second;
       if machine_round_chosen chosen 2 then machine_round_issue_slot issue else machine_round_output_slot third]) in Hin.
    destruct Hin as [<-|[<-|[<-|[]]]]; destruct (machine_round_chosen chosen _); assumption.
Qed.

Print Assumptions machine_prepare_round_values.
