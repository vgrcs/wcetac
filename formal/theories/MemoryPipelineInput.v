(* SPDX-License-Identifier: BSD-3-Clause
   Independent typed code, register region and architectural memory determine
   the initial annotation. Certificates cannot choose live initial tasks. *)
From Stdlib Require Import List Bool ZArith.
From WcetProof Require Import IntegerLookup RegisterIdentity Word32 WordMemoryFinite MachineInstructions MachineRoundCore
 AssemblyValues AssemblyValueSemantics AssemblyOrderValues AssemblyOrderSemantics
 CollectingSlots CollectingFinite CollectingNormalized CfgInputAdmission CfgFreshness
 AssemblyMemoryCFG MemoryPipelineRound MemoryPipelineClosure MemoryPipelineInvariant MemoryPipelineFetch.
Import ListNotations.
Definition memory_code_image (code:list (Z*memory_cfg_instruction)) :=
 let table:=integer_table code in fun address=>integer_lookup table address.
Lemma memory_code_image_reference code address :
 memory_code_image code address=integer_list_lookup code address.
Proof. apply integer_table_lookup. Qed.
Arguments memory_code_image code address : simpl never.
Definition memory_input_value registers entry zero signed unsigned cells : memory_cfg_annotation :=
 (cfg_input_value registers entry zero signed unsigned,cells).
Definition memory_input_annotation registers entry zero signed unsigned cells : memory_annotation :=
 (memory_input_value registers entry zero signed unsigned cells,
 snd (cfg_input_annotation registers entry zero signed unsigned)).
Definition memory_input_program code exit registers entry zero signed unsigned cells addressBudget :=
 MemoryCfgProblem (memory_code_image code) exit (length cells) addressBudget
 (memory_input_value registers entry zero signed unsigned cells).
Definition memory_input_problem code model exit registers entry zero signed unsigned cells addressBudget :=
 MemoryLocalProblem (memory_input_program code exit registers entry zero signed unsigned cells addressBudget)
 model (map fst code) exit (memory_input_annotation registers entry zero signed unsigned cells).
Theorem memory_input_value_contains registers entry zero signed unsigned cells file actualSigned actualUnsigned memory :
 machine_registers_gamma (collecting_finite_registers_meaning registers) file ->
 order_flag_gamma signed actualSigned -> order_flag_gamma unsigned actualUnsigned ->
 finite_memory_gamma cells memory ->
 memory_cfg_gamma (memory_input_value registers entry zero signed unsigned cells)
 (OrderState (LoopState entry file zero) actualSigned actualUnsigned,memory).
Proof.
 intros Hr Hs Hu Hm; split; [apply cfg_input_value_contains; assumption|exact Hm].
Qed.
Theorem memory_input_pipeline_contains model registers entry zero signed unsigned cells file actualSigned actualUnsigned memory :
 machine_registers_gamma (collecting_finite_registers_meaning registers) file ->
 order_flag_gamma signed actualSigned -> order_flag_gamma unsigned actualUnsigned ->
 finite_memory_gamma cells memory ->
 memory_normalized_gamma (memory_input_annotation registers entry zero signed unsigned cells)
 ((OrderState (LoopState entry file zero) actualSigned actualUnsigned,memory),machine_round_initial model file entry).
Proof.
 intros Hr Hs Hu Hm. split.
 - split; [apply memory_input_value_contains; assumption|]. split.
   + change (collecting_core_gamma
     (collecting_initial (collecting_finite_registers_meaning registers) entry (fun _=>None))
     (machine_round_initial model file entry)).
     apply collecting_initial_cold_contains; exact Hr.
   + intros key Hkey; reflexivity.
 - apply cfg_initial_freshness.
Qed.
Definition memory_code_supported code := forallb (fun item=>
 memory_pipeline_supported (snd item) &&
 match occurrence_pc (Some (InstructionOccurrence 0 (fst item))) with
 | PcOperand _=>true | _=>false end) code.
Lemma memory_code_lookup_member code address instruction :
 memory_code_image code address=Some instruction -> In (address,instruction) code.
Proof.
 rewrite memory_code_image_reference.
 induction code as [|[location current] rest IH]; simpl; [discriminate|].
 destruct (Z.eqb address location) eqn:Hsame.
 - apply Z.eqb_eq in Hsame; subst location; intro H; inversion H; now left.
 - intro H; right; apply IH; exact H.
Qed.
Theorem memory_code_supported_sound code exit registers entry zero signed unsigned cells addressBudget :
 memory_code_supported code=true ->
 memory_supported_source_image (memory_input_program code exit registers entry zero signed unsigned cells addressBudget).
Proof.
 intros Hcheck address instruction Hlookup.
 unfold memory_code_supported in Hcheck.
 apply forallb_forall with (x:=(address,instruction)) in Hcheck;
 [|eapply memory_code_lookup_member; exact Hlookup].
 cbn [fst snd] in Hcheck; apply andb_true_iff in Hcheck as [Hsupported Hpc].
 split; [exact Hsupported|].
 destruct (occurrence_pc (Some (InstructionOccurrence 0 address))) eqn:Hresult; try discriminate.
 eexists; reflexivity.
Qed.

From Stdlib Require Import QArith.
From WcetProof Require Import Flow MemoryPipelineBound MemoryPipelineService MemoryPipelineTiming MemoryPipelineMaximal LocalRoundTiming.
Local Open Scope Q_scope.
Definition memory_input_bound_check code model exit registers entry zero signed unsigned cells addressBudget
 evidence delay g witness project dimensions valueEvidence sites terms offsets upper ranks cap :=
 memory_code_supported code && collecting_finite_registers_admitb registers &&
 memory_bound_components_check
 (memory_input_problem code model exit registers entry zero signed unsigned cells addressBudget)
 evidence delay g witness project dimensions valueEvidence sites terms offsets upper ranks cap.
Theorem memory_input_checked_maximal_bound code model exit registers entry zero signed unsigned cells addressBudget
 evidence delay g witness project dimensions valueEvidence sites terms offsets upper ranks cap
 file actualSigned actualUnsigned memory start departure labels events after finish :
 let program := memory_input_program code exit registers entry zero signed unsigned cells addressBudget in
 let beginning := ((OrderState (LoopState entry file zero) actualSigned actualUnsigned,memory),machine_round_initial model file entry) in
 memory_input_bound_check code model exit registers entry zero signed unsigned cells addressBudget
 evidence delay g witness project dimensions valueEvidence sites terms offsets upper ranks cap=true ->
 machine_registers_gamma (collecting_finite_registers_meaning registers) file ->
 order_flag_gamma signed actualSigned -> order_flag_gamma unsigned actualUnsigned ->
 finite_memory_gamma cells memory ->
 local_pending_service (memory_emitted_pending program model delay beginning start) departure delay ->
 memory_running_trace program model delay beginning start labels events after finish ->
 memory_finite_maximal program model delay after finish ->
 memory_finished_at program after /\ finish-start<=flow_claimed witness.
Proof.
 cbn zeta; unfold memory_input_bound_check; rewrite !andb_true_iff.
 intros [[Hsupport Hregisters] Hcomponents] Hr Hs Hu Hm Hservice Htrace Hmaximal.
 eapply (memory_checked_finite_maximal_bound
 (memory_input_problem code model exit registers entry zero signed unsigned cells addressBudget)
 evidence delay g witness project dimensions file entry zero actualSigned actualUnsigned memory start departure
 valueEvidence sites terms offsets upper ranks cap labels events after finish).
 - exact Hcomponents.
 - apply memory_code_supported_sound; exact Hsupport.
 - exact Hservice.
 - apply memory_input_value_contains; assumption.
 - apply memory_input_pipeline_contains; assumption.
 - exact Htrace.
 - exact Hmaximal.
Qed.
Theorem memory_input_checked_no_infinite code model exit registers entry zero signed unsigned cells addressBudget
 evidence delay g witness project dimensions valueEvidence sites terms offsets upper ranks cap
 file actualSigned actualUnsigned memory states clocks labels events :
 let program := memory_input_program code exit registers entry zero signed unsigned cells addressBudget in
 memory_input_bound_check code model exit registers entry zero signed unsigned cells addressBudget
 evidence delay g witness project dimensions valueEvidence sites terms offsets upper ranks cap=true ->
 states 0%nat=((OrderState (LoopState entry file zero) actualSigned actualUnsigned,memory),machine_round_initial model file entry) ->
 machine_registers_gamma (collecting_finite_registers_meaning registers) file ->
 order_flag_gamma signed actualSigned -> order_flag_gamma unsigned actualUnsigned ->
 finite_memory_gamma cells memory ->
 ~(forall n,memory_running_update program model delay
 (states n) (clocks n) (labels n) (events n) (states (S n)) (clocks (S n))).
Proof.
 cbn zeta; unfold memory_input_bound_check; rewrite !andb_true_iff.
 intros [[_ _] Hcomponents] Hinitial Hr Hs Hu Hm Hrun.
 eapply (memory_checked_no_infinite_execution
 (memory_input_problem code model exit registers entry zero signed unsigned cells addressBudget)
 evidence delay g witness project dimensions file entry zero actualSigned actualUnsigned memory
 states clocks labels events valueEvidence sites terms offsets upper ranks cap).
 - exact Hcomponents.
 - exact Hinitial.
 - rewrite Hinitial; apply memory_input_value_contains; assumption.
 - exact Hrun.
Qed.
