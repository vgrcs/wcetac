(* SPDX-License-Identifier: BSD-3-Clause
   Whole-program instruction coverage pays for completed pipeline rounds.
   Five is a structural progress coefficient, never an instruction latency. *)
From Stdlib Require Import List ZArith QArith Bool Lia.
From WcetProof Require Import RegisterIdentity Word32 MachineInstructions MachineProgram
 MachineRoundCore MachineProgramSequential LocalMachineProgram LocalMachineSequential
 AssemblyTimingBridge AssemblyTimingCertificate AssemblyPotentialBase
 CollectingFinite CollectingInputWire CollectingInvariant CollectingCertificate.
Import ListNotations.
Open Scope Z_scope.
Definition timing_sites_complete program sites := forallb
 (fun n=>existsb (Z.eqb (machine_program_address program n)) sites)
 (seq 0 (length (machine_program_code program))).
Lemma timing_sites_charge program sites n : timing_sites_complete program sites=true ->
 (n<length (machine_program_code program))%nat -> potential_charge sites (machine_program_address program n)=1.
Proof.
 unfold timing_sites_complete,potential_charge; intros H Hn.
 apply forallb_forall with (x:=n) in H; [now rewrite H|apply in_seq; lia].
Qed.
Lemma timing_complete_retired_count program sites : timing_sites_complete program sites=true ->
 forall n, (n<=length (machine_program_code program))%nat -> timing_retired_count program sites n=Z.of_nat n.
Proof.
 intros H n; induction n; intro Hn; [reflexivity|].
 cbn [timing_retired_count]; rewrite IHn by lia.
 rewrite timing_sites_charge by (assumption || lia). rewrite Nat2Z.inj_succ; lia.
Qed.
Theorem timing_assembly_round_capacity input counts registers labels after :
 collecting_input_admitted input=true -> timing_order_supported (collecting_input_program input)=true ->
 timing_count_check input counts=true ->
 timing_sites_complete (collecting_input_program input) (timing_count_sites counts)=true ->
 machine_registers_gamma (collecting_finite_registers_meaning (collecting_input_registers input)) registers ->
 local_machine_path (collecting_input_program input) (collecting_input_parameters input)
 (local_machine_initial (collecting_input_program input) (collecting_input_parameters input) registers 0%Q) labels after ->
 local_machine_terminal (collecting_input_program input) after=true ->
 Z.of_nat (length labels)<=5*timing_count_upper counts.
Proof.
 intros Hadmit Hsupport Hcounts Hsites Hregs Hpath Hterminal.
 assert (Hfile : machine_round_file_admitted registers=true).
 { unfold machine_round_file_admitted; apply forallb_forall; intros key _.
   specialize (Hregs key); unfold interval_gamma in Hregs.
   rewrite andb_true_iff,!Z.leb_le; tauto. }
 unfold collecting_input_admitted in Hadmit; rewrite !andb_true_iff in Hadmit.
 destruct Hadmit as [[Hp Hparameters] Hr].
 pose proof (local_machine_terminal_sequential_result _ _ _ _ _ Hp Hfile Hpath Hterminal) as Hseq.
 destruct (timing_count_covers_retirement _ _ _ _ _ Hsupport Hcounts Hregs Hseq) as [Hbound _].
 rewrite timing_complete_retired_count in Hbound by (assumption || lia).
 pose proof (local_machine_path_rank_bound _ _ Hp _ _ _
   (local_machine_initial_wf _ _ _ _ Hfile) Hpath) as Hrounds.
 rewrite local_machine_initial_rank in Hrounds; lia.
Qed.
