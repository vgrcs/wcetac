(* SPDX-License-Identifier: BSD-3-Clause *)
(* Executable numeric instruction projection of Arm.Instruction.  This is
   NOT a new instruction admission profile or a complete machine checker.

   Inventory frozen against aluOperands/executeInstr_: ADD/SUB/RSB/MUL,
   AND/ORR/EOR/BIC, MOV/MVN, immediate MOV shifts, register LSL/ASR and
   distinct-destination SMULL have the numeric semantics below.  The current
   source route also supports six conditional MOV forms, CMP without PC,
   supported branches/BL, word LDR/STR and STMFD/STMIA/LDMFD.  Their control,
   tagged-memory and CFG interpretations remain separate obligations.
   MOVCS/MOVCC, SWI, partial-width memory, conditional LDR and LDMIA are
   explicit Unknown in the existing frontend; diagnostic duration pseudo-
   instructions are not source instructions.  No frontend policy changes here.

   Sources are read from one immutable operand environment.  The explicit-
   write commit below installs only computed writes in the current register
   environment. This is an intermediate numeric part of retirement: Haskell
   memoryInstr_ also installs taskNextPc in R15 and updates control metadata.
   That mandatory successor-PC/control step is outside this projection and
   must be composed by the full machine adapter; the frame theorem below is
   not a final architectural retirement frame for an unwritten R15.
   Register aliases and source PC use RegisterIdentity's canonical keys and
   occurrence address+4 rule.  Numeric PC destinations do not justify a CFG
   edge; this projection proves the numeric result, not control admission.
   Value tags, load provenance and saved comparison projections are not
   erased by a theorem about this numeric projection: their adapters remain.
*)
From Stdlib Require Import List ZArith Bool Lia.
From WcetProof Require Import RegisterIdentity Word32 WordBits WordShifts.
Import ListNotations.
Open Scope Z_scope.
Set Implicit Arguments.

Inductive machine_word_operand :=
| MachineRegister (name : register_name)
| MachineConstant (word : Z).

Inductive machine_binary :=
| MachineAdd | MachineSub | MachineRsb | MachineMul
| MachineAnd | MachineOr | MachineXor | MachineBic.

Inductive machine_numeric_instruction :=
| MachineBinary (operation : machine_binary) (destination lhs : register_name)
    (rhs : machine_word_operand)
| MachineMove (destination : register_name) (source : machine_word_operand)
| MachineComplement (destination : register_name) (source : machine_word_operand)
| MachineImmediateShift (operation : shift_operation)
    (destination source : register_name) (amount : Z)
| MachineRegisterShift (operation : shift_operation)
    (destination source amount : register_name)
| MachineMultiplyLong (low high lhs rhs : register_name).

Definition machine_numeric_register name := negb (register_eqb name CPSR).
Definition machine_operand_admitted operand := match operand with
| MachineRegister name => machine_numeric_register name
| MachineConstant _ => true end.
Definition machine_numeric_admitted instruction := match instruction with
| MachineBinary operation destination lhs rhs =>
    machine_numeric_register destination && machine_numeric_register lhs &&
    machine_operand_admitted rhs &&
    match operation, rhs with MachineMul, MachineConstant _ => false | _, _ => true end
| MachineMove destination source | MachineComplement destination source =>
    machine_numeric_register destination && machine_operand_admitted source
| MachineImmediateShift operation destination source amount =>
    machine_numeric_register destination && machine_numeric_register source &&
    immediate_shift_admitted operation amount
| MachineRegisterShift operation destination source amount =>
    machine_numeric_register destination && machine_numeric_register source &&
    machine_numeric_register amount &&
    match operation with ShiftLSR => false | _ => true end
| MachineMultiplyLong low high lhs rhs =>
    machine_numeric_register low && machine_numeric_register high &&
    machine_numeric_register lhs && machine_numeric_register rhs &&
    negb (register_eqb low high)
end.

Definition machine_operand_names operand := match operand with
| MachineRegister name => [name] | MachineConstant _ => [] end.
Definition machine_source_names instruction := match instruction with
| MachineBinary _ _ lhs rhs => lhs :: machine_operand_names rhs
| MachineMove _ source | MachineComplement _ source => machine_operand_names source
| MachineImmediateShift _ _ source _ => [source]
| MachineRegisterShift _ _ source amount => [source; amount]
| MachineMultiplyLong _ _ lhs rhs => [lhs; rhs] end.
Definition machine_write_names instruction := match instruction with
| MachineBinary _ destination _ _ | MachineMove destination _
| MachineComplement destination _ | MachineImmediateShift _ destination _ _
| MachineRegisterShift _ destination _ _ => [destination]
| MachineMultiplyLong low high _ _ => [low; high] end.
Definition machine_register_keys names := nodup Nat.eq_dec (map register_key names).
Definition machine_read_keys instruction := machine_register_keys (machine_source_names instruction).
Definition machine_write_keys instruction := machine_register_keys (machine_write_names instruction).
Definition machine_dependency_keys instruction :=
  machine_register_keys (machine_write_names instruction ++ machine_source_names instruction).

Theorem machine_write_is_dependency instruction key :
  In key (machine_write_keys instruction) -> In key (machine_dependency_keys instruction).
Proof.
  unfold machine_write_keys, machine_dependency_keys, machine_register_keys.
  rewrite !nodup_In, map_app, in_app_iff; auto.
Qed.
Theorem machine_read_is_dependency instruction key :
  In key (machine_read_keys instruction) -> In key (machine_dependency_keys instruction).
Proof.
  unfold machine_read_keys, machine_dependency_keys, machine_register_keys.
  rewrite !nodup_In, map_app, in_app_iff; auto.
Qed.
Theorem machine_write_keys_unique instruction : NoDup (machine_write_keys instruction).
Proof. apply NoDup_nodup. Qed.
Theorem machine_dependencies_unique instruction : NoDup (machine_dependency_keys instruction).
Proof. apply NoDup_nodup. Qed.

Definition machine_interval_valid a :=
  (word_minimum <=? interval_lower a) &&
  (interval_lower a <=? interval_upper a) && (interval_upper a <=? word_maximum).
Lemma machine_interval_valid_spec a : machine_interval_valid a = true <-> interval_well_formed a.
Proof. unfold machine_interval_valid, interval_well_formed; rewrite !andb_true_iff, !Z.leb_le; tauto. Qed.
Definition machine_singleton x := SignedInterval (word_wrap x) (word_wrap x).
Lemma machine_singleton_contains x : interval_gamma (machine_singleton x) (word_wrap x).
Proof. unfold machine_singleton, interval_gamma; simpl; split; [apply word_wrap_range|lia]. Qed.
Lemma machine_singleton_well_formed x : interval_well_formed (machine_singleton x).
Proof. unfold machine_singleton, interval_well_formed; simpl; pose proof (word_wrap_range x); lia. Qed.

Definition machine_registers_gamma (abstract : register_file signed_interval)
    (concrete : register_file Z) := forall key, interval_gamma (abstract key) (concrete key).

Definition machine_read_concrete occurrence (file : register_file Z) name : option Z :=
  if register_eqb name CPSR then None else
  if register_eqb name R15 then
    match occurrence_pc occurrence with PcOperand word => Some (word_wrap word) | _ => None end
  else Some (register_read file name).
Definition machine_read_abstract occurrence (file : register_file signed_interval) name :=
  if register_eqb name CPSR then None else
  if register_eqb name R15 then
    match occurrence_pc occurrence with PcOperand word => Some (machine_singleton word) | _ => None end
  else let result := register_read file name in
    if machine_interval_valid result then Some result else None.

Lemma machine_read_contains occurrence abstract concrete name result :
  machine_registers_gamma abstract concrete ->
  machine_read_abstract occurrence abstract name = Some result ->
  exists word, machine_read_concrete occurrence concrete name = Some word /\
    interval_well_formed result /\ interval_gamma result word.
Proof.
  intros Hgamma; unfold machine_read_abstract, machine_read_concrete.
  destruct (register_eqb name CPSR); [discriminate|].
  destruct (register_eqb name R15).
  - destruct (occurrence_pc occurrence) as [word|]; [|discriminate].
    intro H; inversion H; subst. exists (word_wrap word).
    auto using machine_singleton_well_formed, machine_singleton_contains.
  - destruct (machine_interval_valid (register_read abstract name)) eqn:Hvalid; [|discriminate].
    intro H; inversion H; subst. exists (register_read concrete name).
    split; [reflexivity|]. split; [now apply machine_interval_valid_spec|apply Hgamma].
Qed.

Definition machine_operand_concrete occurrence file operand := match operand with
| MachineRegister name => machine_read_concrete occurrence file name
| MachineConstant word => Some (word_wrap word) end.
Definition machine_operand_abstract occurrence file operand := match operand with
| MachineRegister name => machine_read_abstract occurrence file name
| MachineConstant word => Some (machine_singleton word) end.
Lemma machine_operand_contains occurrence abstract concrete operand result :
  machine_registers_gamma abstract concrete ->
  machine_operand_abstract occurrence abstract operand = Some result ->
  exists word, machine_operand_concrete occurrence concrete operand = Some word /\
    interval_well_formed result /\ interval_gamma result word.
Proof.
  destruct operand; simpl; [apply machine_read_contains|].
  intros _ H; inversion H; subst. exists (word_wrap word).
  auto using machine_singleton_well_formed, machine_singleton_contains.
Qed.

Definition machine_binary_concrete operation x y := match operation with
| MachineAdd => word_wrap (x+y) | MachineSub => word_wrap (x-y)
| MachineRsb => word_wrap (y-x) | MachineMul => word_wrap (x*y)
| MachineAnd => word_to_signed (concrete_bits BitsAnd (word_unsigned x) (word_unsigned y))
| MachineOr => word_to_signed (concrete_bits BitsOr (word_unsigned x) (word_unsigned y))
| MachineXor => word_to_signed (concrete_bits BitsXor (word_unsigned x) (word_unsigned y))
| MachineBic => concrete_bic x y end.
Definition machine_binary_abstract operation a b := match operation with
| MachineAdd => interval_add a b | MachineSub => interval_sub a b
| MachineRsb => interval_sub b a | MachineMul => interval_mul a b
| MachineAnd => Some (interval_bitwise BitsAnd a b)
| MachineOr => Some (interval_bitwise BitsOr a b)
| MachineXor => Some (interval_bitwise BitsXor a b)
| MachineBic => Some (interval_bic a b) end.

Lemma machine_binary_contains operation a b result x y :
  interval_well_formed a -> interval_well_formed b ->
  machine_binary_abstract operation a b = Some result ->
  interval_gamma a x -> interval_gamma b y ->
  interval_gamma result (machine_binary_concrete operation x y).
Proof.
  destruct operation; cbn [machine_binary_abstract machine_binary_concrete];
    intros Ha Hb Hresult Hx Hy.
  - exact (@interval_add_contains a b result x y Hresult Hx Hy).
  - exact (@interval_sub_contains a b result x y Hresult Hx Hy).
  - exact (@interval_sub_contains b a result y x Hresult Hy Hx).
  - exact (@interval_mul_contains a b result x y Hresult Hx Hy).
  - inversion Hresult; subst; exact (@interval_bitwise_contains BitsAnd a b x y Ha Hb Hx Hy).
  - inversion Hresult; subst; exact (@interval_bitwise_contains BitsOr a b x y Ha Hb Hx Hy).
  - inversion Hresult; subst; exact (@interval_bitwise_contains BitsXor a b x y Ha Hb Hx Hy).
  - inversion Hresult; subst; exact (@interval_bic_contains a b x y Ha Hb Hx Hy).
Qed.

Definition machine_high_product a b := SignedInterval
  (interval_product_lower a b / word_modulus) (interval_product_upper a b / word_modulus).
Lemma machine_high_product_contains a b x y : interval_gamma a x -> interval_gamma b y ->
  interval_gamma (machine_high_product a b) (x*y / word_modulus).
Proof.
  intros [[Hxlo Hxhi] Hx] [[Hylo Hyhi] Hy].
  pose proof (interval_product_contains a b x y Hx Hy) as [Hlo Hhi].
  assert (Hproduct : -4611686018427387904 <= x*y <= 4611686018427387904).
  { unfold word_minimum, word_maximum in *.
    destruct (Z_le_gt_dec 0 x); destruct (Z_le_gt_dec 0 y); nia. }
  assert (Hpositive : 0 < word_modulus) by (unfold word_modulus; lia).
  pose proof (Z.div_le_mono _ _ word_modulus Hpositive (proj1 Hproduct)) as Hlower.
  pose proof (Z.div_le_mono _ _ word_modulus Hpositive (proj2 Hproduct)) as Hupper.
  unfold interval_gamma, machine_high_product; cbn [interval_lower interval_upper].
  split.
  - change (-1073741824 <= x*y / word_modulus) in Hlower.
    change (x*y / word_modulus <= 1073741824) in Hupper.
    unfold word_minimum, word_maximum; lia.
  - split; apply Z.div_le_mono; assumption.
Qed.

(* Results retain destination identity; every expression is evaluated before
   any architectural write. This is essential when SMULL destinations alias
   its source registers. *)
Definition machine_results (A : Type) := list (register_name * A).
Definition machine_results_gamma (abstract : machine_results signed_interval)
    (concrete : machine_results Z) :=
  Forall2 (fun a c => fst a = fst c /\ interval_gamma (snd a) (snd c)) abstract concrete.

Definition machine_eval_concrete occurrence file instruction : option (machine_results Z) :=
  if machine_numeric_admitted instruction then match instruction with
  | MachineBinary operation destination lhs rhs =>
      match machine_read_concrete occurrence file lhs, machine_operand_concrete occurrence file rhs with
      | Some x, Some y => Some [(destination, machine_binary_concrete operation x y)] | _, _ => None end
  | MachineMove destination source =>
      option_map (fun x => [(destination,x)]) (machine_operand_concrete occurrence file source)
  | MachineComplement destination source =>
      option_map (fun x => [(destination,Z.lnot x)]) (machine_operand_concrete occurrence file source)
  | MachineImmediateShift operation destination source amount =>
      option_map (fun x => [(destination,concrete_shift operation x amount)])
        (machine_read_concrete occurrence file source)
  | MachineRegisterShift operation destination source amount =>
      match machine_read_concrete occurrence file source, machine_read_concrete occurrence file amount with
      | Some x, Some n => Some [(destination,concrete_shift operation x (n mod 256))] | _, _ => None end
  | MachineMultiplyLong low high lhs rhs =>
      match machine_read_concrete occurrence file lhs, machine_read_concrete occurrence file rhs with
      | Some x, Some y => Some [(low,word_wrap (x*y)); (high,x*y / word_modulus)] | _, _ => None end
  end else None.

Definition machine_eval_abstract occurrence file instruction : option (machine_results signed_interval) :=
  if machine_numeric_admitted instruction then match instruction with
  | MachineBinary operation destination lhs rhs =>
      match machine_read_abstract occurrence file lhs, machine_operand_abstract occurrence file rhs with
      | Some a, Some b => option_map (fun c => [(destination,c)]) (machine_binary_abstract operation a b)
      | _, _ => None end
  | MachineMove destination source =>
      option_map (fun a => [(destination,a)]) (machine_operand_abstract occurrence file source)
  | MachineComplement destination source =>
      option_map (fun a => [(destination,interval_complement a)]) (machine_operand_abstract occurrence file source)
  | MachineImmediateShift operation destination source amount =>
      match machine_read_abstract occurrence file source with
      | Some a => option_map (fun c => [(destination,c)]) (interval_immediate_shift operation a amount)
      | None => None end
  | MachineRegisterShift operation destination source amount =>
      match machine_read_abstract occurrence file source, machine_read_abstract occurrence file amount with
      | Some a, Some b => option_map (fun c => [(destination,c)]) (interval_register_shift operation a b)
      | _, _ => None end
  | MachineMultiplyLong low high lhs rhs =>
      match machine_read_abstract occurrence file lhs, machine_read_abstract occurrence file rhs with
      | Some a, Some b => option_map (fun c => [(low,c);(high,machine_high_product a b)]) (interval_mul a b)
      | _, _ => None end
  end else None.

Theorem machine_numeric_evaluation_contains occurrence abstract concrete instruction result :
  machine_registers_gamma abstract concrete ->
  machine_eval_abstract occurrence abstract instruction = Some result ->
  exists actual, machine_eval_concrete occurrence concrete instruction = Some actual /\
    machine_results_gamma result actual.
Proof.
  intros Hgamma; unfold machine_eval_abstract, machine_eval_concrete.
  destruct (machine_numeric_admitted instruction); [|discriminate].
  destruct instruction; cbn [option_map].
  - destruct (machine_read_abstract occurrence abstract lhs) as [a|] eqn:Ha; [|discriminate].
    destruct (machine_operand_abstract occurrence abstract rhs) as [b|] eqn:Hb; [|discriminate].
    destruct (machine_binary_abstract operation a b) as [c|] eqn:Hc; [|discriminate].
    intros H; inversion H; subst result.
    destruct (@machine_read_contains _ _ _ _ _ Hgamma Ha) as [x [Hx [Hwa Hga]]].
    destruct (@machine_operand_contains _ _ _ _ _ Hgamma Hb) as [y [Hy [Hwb Hgb]]].
    rewrite Hx, Hy. eexists; split; [reflexivity|]. constructor; [split; [reflexivity|]|constructor].
    exact (@machine_binary_contains operation a b c x y Hwa Hwb Hc Hga Hgb).
  - destruct (machine_operand_abstract occurrence abstract source) as [a|] eqn:Ha; [|discriminate].
    intros H; inversion H; subst result.
    destruct (@machine_operand_contains _ _ _ _ _ Hgamma Ha) as [x [Hx [Hwa Hga]]].
    rewrite Hx. eexists; split; [reflexivity|]. constructor; [auto|constructor].
  - destruct (machine_operand_abstract occurrence abstract source) as [a|] eqn:Ha; [|discriminate].
    intros H; inversion H; subst result.
    destruct (@machine_operand_contains _ _ _ _ _ Hgamma Ha) as [x [Hx [Hwa Hga]]].
    rewrite Hx. eexists; split; [reflexivity|]. constructor; [split; [reflexivity|]|constructor].
    now apply interval_complement_bitwise_contains.
  - destruct (machine_read_abstract occurrence abstract source) as [a|] eqn:Ha; [|discriminate].
    destruct (interval_immediate_shift operation a amount) as [c|] eqn:Hc; [|discriminate].
    intros H; inversion H; subst result.
    destruct (@machine_read_contains _ _ _ _ _ Hgamma Ha) as [x [Hx [Hwa Hga]]].
    rewrite Hx. eexists; split; [reflexivity|]. constructor; [split; [reflexivity|]|constructor].
    exact (@interval_immediate_shift_contains operation a amount c x Hwa Hc Hga).
  - destruct (machine_read_abstract occurrence abstract source) as [a|] eqn:Ha; [|discriminate].
    destruct (machine_read_abstract occurrence abstract amount) as [b|] eqn:Hb; [|discriminate].
    destruct (interval_register_shift operation a b) as [c|] eqn:Hc; [|discriminate].
    intros H; inversion H; subst result.
    destruct (@machine_read_contains _ _ _ _ _ Hgamma Ha) as [x [Hx [Hwa Hga]]].
    destruct (@machine_read_contains _ _ _ _ _ Hgamma Hb) as [n [Hn [Hwb Hgb]]].
    rewrite Hx, Hn. eexists; split; [reflexivity|]. constructor; [split; [reflexivity|]|constructor].
    exact (@interval_register_shift_contains operation a b c x n Hwa Hc Hga Hgb).
  - destruct (machine_read_abstract occurrence abstract lhs) as [a|] eqn:Ha; [|discriminate].
    destruct (machine_read_abstract occurrence abstract rhs) as [b|] eqn:Hb; [|discriminate].
    destruct (interval_mul a b) as [c|] eqn:Hc; [|discriminate].
    intros H; inversion H; subst result.
    destruct (@machine_read_contains _ _ _ _ _ Hgamma Ha) as [x [Hx [Hwa Hga]]].
    destruct (@machine_read_contains _ _ _ _ _ Hgamma Hb) as [y [Hy [Hwb Hgb]]].
    rewrite Hx, Hy. eexists; split; [reflexivity|].
    constructor; [split; [reflexivity|exact (@interval_mul_contains a b c x y Hc Hga Hgb)]|].
    constructor; [split; [reflexivity|now apply machine_high_product_contains]|constructor].
Qed.

Fixpoint machine_commit {A} (file : register_file A) (results : machine_results A) : register_file A :=
  match results with [] => file | (name,value) :: rest =>
    machine_commit (register_write file name value) rest end.

Lemma machine_register_write_contains abstract concrete name a x :
  machine_registers_gamma abstract concrete -> interval_gamma a x ->
  machine_registers_gamma (register_write abstract name a) (register_write concrete name x).
Proof. intros Hfile Hvalue key; unfold register_write; destruct (Nat.eqb key (register_key name)); auto. Qed.

Theorem machine_commit_contains abstract concrete aresults cresults :
  machine_registers_gamma abstract concrete -> machine_results_gamma aresults cresults ->
  machine_registers_gamma (machine_commit abstract aresults) (machine_commit concrete cresults).
Proof.
  intros Hfile Hresults; revert abstract concrete Hfile.
  induction Hresults as [|[an av] [cn cv] aa cc Hhead Htail IH]; intros abstract concrete Hfile; simpl; auto.
  destruct Hhead as [Heq Hvalue]; simpl in Heq, Hvalue; subst cn.
  apply IH; now apply machine_register_write_contains.
Qed.

Definition machine_execute_abstract occurrence operands current instruction :=
  option_map (machine_commit current) (machine_eval_abstract occurrence operands instruction).
Definition machine_execute_concrete occurrence operands current instruction :=
  option_map (machine_commit current) (machine_eval_concrete occurrence operands instruction).

(* The operand environment can differ from the current retirement file.
   Source values buffered earlier are not accidentally written back. These
   execute functions stop before memoryInstr_'s successor-PC/control update. *)
Theorem machine_numeric_instruction_contains occurrence aoperands coperands acurrent ccurrent instruction result :
  machine_registers_gamma aoperands coperands -> machine_registers_gamma acurrent ccurrent ->
  machine_execute_abstract occurrence aoperands acurrent instruction = Some result ->
  exists actual, machine_execute_concrete occurrence coperands ccurrent instruction = Some actual /\
    machine_registers_gamma result actual.
Proof.
  intros Hoperands Hcurrent; unfold machine_execute_abstract, machine_execute_concrete.
  destruct (machine_eval_abstract occurrence aoperands instruction) as [updates|] eqn:Hupdates; [|discriminate].
  intro H; inversion H; subst result.
  destruct (@machine_numeric_evaluation_contains _ _ _ _ _ Hoperands Hupdates) as [actual [Hactual Hgamma]].
  rewrite Hactual. eexists; split; [reflexivity|]. now apply machine_commit_contains.
Qed.

Lemma machine_eval_abstract_writes occurrence file instruction results :
  machine_eval_abstract occurrence file instruction = Some results ->
  map fst results = machine_write_names instruction.
Proof.
  unfold machine_eval_abstract; destruct (machine_numeric_admitted instruction); [|discriminate].
  destruct instruction; cbn [machine_write_names];
    repeat match goal with
    | |- context [match ?x with Some _ => _ | None => _ end] => destruct x eqn:?; cbn [option_map]
    | |- context [option_map _ ?x] => destruct x eqn:?; cbn [option_map]
    end; cbn [map fst]; try discriminate;
    intros H; inversion H; reflexivity.
Qed.

Lemma machine_commit_frame A (file : register_file A) results key :
  ~ In key (map (fun result => register_key (fst result)) results) ->
  machine_commit file results key = file key.
Proof.
  revert file; induction results as [|[name value] rest IH]; intros file Houtside; simpl in *; [reflexivity|].
  rewrite IH by tauto. unfold register_write.
  destruct (Nat.eqb key (register_key name)) eqn:Heq; [|reflexivity].
  apply Nat.eqb_eq in Heq. exfalso; apply Houtside; auto.
Qed.

(* Frame for the explicit-write projection.  In the complete retirement
   transformer R15 has the additional mandatory successor-PC write. *)
Theorem machine_numeric_instruction_frame occurrence operands current instruction result key :
  machine_execute_abstract occurrence operands current instruction = Some result ->
  ~ In key (machine_write_keys instruction) -> result key = current key.
Proof.
  unfold machine_execute_abstract.
  destruct (machine_eval_abstract occurrence operands instruction) as [updates|] eqn:Hupdates; [|discriminate].
  intros H Houtside; inversion H; subst result. apply machine_commit_frame.
  replace (map (fun result => register_key (fst result)) updates) with
    (map register_key (map fst updates)) by (rewrite map_map; reflexivity).
  rewrite (@machine_eval_abstract_writes _ _ _ _ Hupdates).
  unfold machine_write_keys, machine_register_keys in Houtside; rewrite nodup_In in Houtside; exact Houtside.
Qed.

Print Assumptions machine_numeric_evaluation_contains.
Print Assumptions machine_numeric_instruction_contains.
Print Assumptions machine_numeric_instruction_frame.
