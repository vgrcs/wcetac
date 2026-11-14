(* SPDX-License-Identifier: BSD-3-Clause
   Architectural bridge for the common ADD/SUB-immediate profile. Counts
   measure retired instruction visits, never pipeline rounds or cache requests. *)
From Stdlib Require Import List ZArith Bool Lia.
From WcetProof Require Import RegisterIdentity Word32 MachineInstructions MachineRetirement
 MachineProgram MachineProgramSequential AssemblyValueSemantics AssemblyValues
 AssemblyOrderSemantics AssemblyOrderValues AssemblyOrderInvariant AssemblyOrderPotential AssemblyPotentialBase PotentialCount.
Import ListNotations.
Open Scope Z_scope.
Definition timing_order_instruction instruction :=
 match instruction with
 | MachineBinary MachineAdd rd rn (MachineConstant k) =>
   if loop_regular rd && loop_regular rn && Z.eqb (word_wrap k) k
   then Some (OrderBase (LoopAdd rd rn k)) else None
 | MachineBinary MachineSub rd rn (MachineConstant k) =>
   if loop_regular rd && loop_regular rn && Z.eqb (word_wrap k) k
   then Some (OrderBase (LoopSub rd rn k)) else None
 | _ => None end.
Definition timing_order_supported program := forallb (fun ins =>
 match timing_order_instruction ins with Some _ => true | None => false end) (machine_program_code program).
Definition timing_order_image program pc := match machine_program_image program pc with
 | Some (RetirementNumeric ins) => timing_order_instruction ins | _ => None end.
Definition timing_registers_match (machine architectural : register_file Z) :=
 forall key, (key<15)%nat -> machine key=architectural key.
Definition timing_state_match program retired file state :=
 order_pc state=machine_program_address program retired /\
 timing_registers_match file (loop_registers (order_core state)).
Definition timing_initial program file :=
 OrderState (LoopState (machine_program_entry program) file false) false false.
Lemma timing_regular_properties r : loop_regular r=true ->
 register_eqb r CPSR=false /\ register_eqb r R15=false.
Proof. destruct r; cbn; intuition discriminate. Qed.
Lemma timing_instruction_step occurrence file instruction results ins s :
 timing_order_instruction instruction=Some ins ->
 timing_registers_match file (loop_registers (order_core s)) ->
 machine_eval_concrete occurrence file instruction=Some results ->
 exists t, order_step (fun _=>Some ins) s t /\ order_pc t=order_pc s+4 /\
 timing_registers_match (machine_commit file results) (loop_registers (order_core t)).
Proof.
 destruct instruction as [op rd rn rhs| | | | |]; try discriminate.
 destruct op; try discriminate; destruct rhs as [r|k]; try discriminate;
 unfold timing_order_instruction; destruct (loop_regular rd && loop_regular rn && (word_wrap k =? k)) eqn:H;
 try discriminate; intros E Hmatch Heval; inversion E; subst ins;
 apply andb_true_iff in H as [Hr Hk]; apply andb_true_iff in Hr as [Hd Hn];
 apply Z.eqb_eq in Hk;
 destruct (timing_regular_properties _ Hd) as [Hdc Hdp];
 destruct (timing_regular_properties _ Hn) as [Hnc Hnp];
 unfold machine_eval_concrete,machine_numeric_admitted,machine_numeric_register,
 machine_operand_admitted,machine_operand_concrete,machine_read_concrete in Heval;
 rewrite Hdc,Hnc,Hnp,Hk in Heval; cbn in Heval; inversion Heval; subst results;
 unfold machine_binary_concrete in *;
 eexists; split.
 - unfold order_step,order_next,loop_next; cbn -[loop_regular]; rewrite Hd,Hn; reflexivity.
 - split; [reflexivity|].
   unfold timing_registers_match; intros key Hkey; cbn [machine_commit order_after order_comparison order_core loop_registers].
   unfold register_write; destruct (key =? register_key rd)%nat; [|apply Hmatch,Hkey].
   unfold register_read; rewrite Hmatch; [reflexivity|unfold loop_regular in Hn; now apply Nat.ltb_lt in Hn].
 - unfold order_step,order_next,loop_next; cbn -[loop_regular]; rewrite Hd,Hn; reflexivity.
 - split; [reflexivity|].
   unfold timing_registers_match; intros key Hkey; cbn [machine_commit order_after order_comparison order_core loop_registers].
   unfold register_write; destruct (key =? register_key rd)%nat; [|apply Hmatch,Hkey].
   unfold register_read; rewrite Hmatch; [reflexivity|unfold loop_regular in Hn; now apply Nat.ltb_lt in Hn].
Qed.
Lemma timing_pc_write_match file architectural pc :
 timing_registers_match file architectural -> timing_registers_match (register_write file R15 pc) architectural.
Proof. intros H key Hk; unfold register_write; cbn [register_key canonical_register register_tag].
 assert ((key =? 15)%nat=false) by (apply Nat.eqb_neq; lia). rewrite H0; apply H,Hk. Qed.
Fixpoint timing_retired_count program sites retired : Z := match retired with
 | O => 0 | S n => timing_retired_count program sites n + potential_charge sites (machine_program_address program n) end.
Theorem timing_sequential_counted_path program initial retired final sites :
 timing_order_supported program=true ->
 machine_program_sequential_prefix program initial retired final ->
 exists state,
 counted_path (order_step (timing_order_image program)) (order_increment sites)
   (timing_initial program initial) state (timing_retired_count program sites retired) retired /\
 timing_state_match program retired final state.
Proof.
 intros Hsupported Hprefix; induction Hprefix as [|n before instruction results Hp IH Hnth Heval].
 - exists (timing_initial program initial); split; [constructor|].
   split; [unfold timing_initial,order_pc,machine_program_address; cbn; lia|intros k Hk; reflexivity].
 - destruct IH as [s [Hpath [Hpc Hregs]]].
   assert (Hin : In instruction (machine_program_code program)) by (eapply nth_error_In; exact Hnth).
   unfold timing_order_supported in Hsupported; apply forallb_forall with (x:=instruction) in Hsupported; [|exact Hin].
   destruct (timing_order_instruction instruction) as [ins|] eqn:Hi; [|discriminate].
   destruct (timing_instruction_step _ _ _ _ _ _ Hi Hregs Heval) as [t [Hstep [Hnext Hafter]]].
   assert (Himage : timing_order_image program (order_pc s)=Some ins).
   { rewrite Hpc; unfold timing_order_image,machine_program_image,machine_program_address.
     rewrite machine_program_image_nth,Hnth; exact Hi. }
   assert (Hreal : order_step (timing_order_image program) s t).
   { unfold order_step,order_next in *; rewrite Himage; exact Hstep. }
   exists t; split.
   + cbn [timing_retired_count]. rewrite <- Hpc.
     exact (CountedNext Hpath Hreal).
   + split; [rewrite Hnext,Hpc; unfold machine_program_address; rewrite Nat2Z.inj_succ; lia|].
     now apply timing_pc_write_match.
Qed.
Theorem timing_sequential_values program initial retired final entry rows exit :
 timing_order_supported program=true ->
 order_check (timing_order_image program) exit entry rows=true ->
 order_gamma entry (timing_initial program initial) ->
 machine_program_sequential_prefix program initial retired final ->
 exists a, In a rows /\ forall k, (k<15)%nat ->
 interval_gamma (value_registers (order_value_core a) k) (final k).
Proof.
 intros Hs Hc Hi Hp.
 destruct (timing_sequential_counted_path _ _ _ _ [] Hs Hp) as [t [Hpath [_ Hmatch]]].
 assert (Hr : order_reachable (timing_order_image program) (timing_initial program initial) t).
 { clear Hp Hmatch Hi; induction Hpath; [constructor|eapply OrderReachStep; eauto]. }
 destruct (order_check_reachable _ _ _ _ _ _ Hc Hi Hr) as [a [Ha [[Hpc [Hz Hg]] Hflags]]].
 exists a; split; [exact Ha|]. intros k Hk; rewrite Hmatch by exact Hk; apply Hg,Hk.
Qed.
