(* SPDX-License-Identifier: BSD-3-Clause
   Conditional continuation at an already drained boundary. No branch latency,
   flush implementation or zero-time machine step is asserted by this adapter. *)
From Stdlib Require Import List Bool ZArith.
From WcetProof Require Import RegisterIdentity AssemblyValueSemantics AssemblyValues
 AssemblyOrderSemantics AssemblyOrderValues MachineRoundCore MachineProgram
 CollectingSlots CollectingProgram MachineOccurrenceNames CollectingNormalized.
Import ListNotations.
Open Scope Z_scope.
Set Implicit Arguments.
Definition branch_machine_state := (order_state * machine_round_core)%type.
Definition branch_abstract_state := (order_value * collecting_core)%type.
Definition branch_gamma (a : branch_abstract_state) (s : branch_machine_state) :=
 order_gamma (fst a) (fst s) /\ collecting_core_gamma (snd a) (snd s).
Definition branch_redirect pc core := MachineRoundCore
 (round_core_registers core) pc (round_core_slots core) (round_core_next_issue core)
 (round_core_next_request core) (round_core_cache core) (round_core_service core).
Definition branch_abstract_redirect pc core := CollectingCore
 (collecting_registers core) pc (collecting_core_slots core) (collecting_next_issue core)
 (collecting_next_request core) (collecting_cache core).
Definition branch_value_pc a := value_pc (order_value_core a).
Definition branch_supported (program : order_program) pc := match program pc with
 | Some (OrderBranch _ _) => true | _ => false end.
Definition branch_continuations program (a : branch_abstract_state) :=
 if collecting_program_empty (snd a) &&
 Z.eqb (collecting_fetch_pc (snd a)) (branch_value_pc (fst a)) &&
 branch_supported program (branch_value_pc (fst a)) then
 match order_successors program (fst a) with
 | None => None
 | Some outputs => Some (map (fun b => (b,branch_abstract_redirect (branch_value_pc b) (snd a))) outputs)
 end else None.
Inductive branch_continuation program : branch_machine_state -> branch_machine_state -> Prop :=
| BranchContinuation state core next :
 machine_program_empty core = true ->
 round_core_fetch_pc core = order_pc state ->
 branch_supported program (order_pc state) = true ->
 order_step program state next ->
 branch_continuation program (state,core) (next,branch_redirect (order_pc next) core).
Lemma branch_pc_same a s : order_gamma a s -> branch_value_pc a = order_pc s.
Proof. intros [[Hpc _] _]. unfold branch_value_pc, order_pc. symmetry; exact Hpc. Qed.
Lemma branch_redirect_contains a c pc : collecting_core_gamma a c ->
 collecting_core_gamma (branch_abstract_redirect pc a) (branch_redirect pc c).
Proof. intro H; destruct H; constructor; simpl; auto. Qed.
Theorem branch_continuations_sound program abstract concrete next outputs :
 branch_gamma abstract concrete -> branch_continuations program abstract = Some outputs ->
 branch_continuation program concrete next ->
 exists output, In output outputs /\ branch_gamma output next.
Proof.
 intros [Hv Hcore] Houtputs Hstep.
 inversion Hstep as [state core target Hempty Hpc Hsupported Hnext]; subst.
 unfold branch_continuations in Houtputs.
 destruct (collecting_program_empty (snd abstract) &&
 Z.eqb (collecting_fetch_pc (snd abstract)) (branch_value_pc (fst abstract)) &&
 branch_supported program (branch_value_pc (fst abstract))); [|discriminate].
 destruct (order_successors program (fst abstract)) as [values|] eqn:Hvalues; [|discriminate].
 inversion Houtputs; subst outputs.
 destruct (order_successors_sound _ _ _ _ _ Hv Hvalues Hnext) as [value [Hin Hvalue]].
 exists (value,branch_abstract_redirect (branch_value_pc value) (snd abstract)); split.
 - apply in_map_iff; exists value; split; [reflexivity|exact Hin].
 - split; [exact Hvalue|]. simpl. rewrite (branch_pc_same Hvalue). now apply branch_redirect_contains.
Qed.
Theorem branch_continuation_registers program state core next after :
 branch_continuation program (state,core) (next,after) ->
 loop_registers (order_core next) = loop_registers (order_core state) /\
 round_core_registers after = round_core_registers core /\
 round_core_cache after = round_core_cache core /\
 round_core_slots after = round_core_slots core /\
 round_core_service after = round_core_service core.
Proof.
 intro H; inversion H as [s c t He Hpc Hsupported Hstep]; subst; simpl. split; [|auto].
 unfold branch_supported in Hsupported.
 unfold order_step, order_next in Hstep.
 destruct (program (order_pc state)) as [[ins|condition target]|]; try discriminate.
 inversion Hstep; reflexivity.
Qed.
Lemma branch_redirect_rename f pc core :
 branch_redirect pc (round_rename_core f core) = round_rename_core f (branch_redirect pc core).
Proof. reflexivity. Qed.
Print Assumptions branch_continuations_sound.
Print Assumptions branch_continuation_registers.

Theorem branch_continuations_progress program abstract concrete outputs :
 branch_gamma abstract concrete -> branch_continuations program abstract = Some outputs ->
 exists next, branch_continuation program concrete next.
Proof.
 destruct abstract as [a ac], concrete as [s c]; intros [Hv Hc] Hout.
 cbn [fst snd] in Hv,Hc.
 unfold branch_continuations in Hout; cbn [fst snd] in Hout.
 destruct (collecting_program_empty ac && Z.eqb (collecting_fetch_pc ac) (branch_value_pc a) &&
 branch_supported program (branch_value_pc a)) eqn:Hchecks; [|discriminate].
 apply andb_true_iff in Hchecks as [Hchecks Hsupported].
 apply andb_true_iff in Hchecks as [Hempty Hpc]; apply Z.eqb_eq in Hpc.
 destruct (order_successors program a) as [values|] eqn:Hvalues; [|discriminate].
 destruct (order_successors_progress _ _ _ _ Hv Hvalues) as [t Ht].
 exists (t,branch_redirect (order_pc t) c); constructor.
 - rewrite <- (collecting_program_empty_same _ _ Hc); exact Hempty.
 - rewrite <- (collecting_fetch_pc_same _ _ Hc), Hpc; now apply branch_pc_same.
 - rewrite <- (branch_pc_same Hv); exact Hsupported.
 - exact Ht.
Qed.
Print Assumptions branch_continuations_progress.
