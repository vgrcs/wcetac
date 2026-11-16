(* SPDX-License-Identifier: BSD-3-Clause
   Independent finite program and initial-value inputs determine the initial
   machine annotation. Certificate evidence cannot choose its starting pipeline.
   This profile starts with an empty pipeline and cold cache. *)
From Stdlib Require Import List Bool ZArith.
From WcetProof Require Import RegisterIdentity Word32 MachineInstructions MachineRoundCore
 AssemblyValues AssemblyValueSemantics AssemblyOrderValues AssemblyOrderSemantics
 AssemblyOrderInvariant AssemblyOrderImage ComparisonRound CollectingSlots CollectingFinite
 CollectingNormalized CfgLocalClosure CfgCheckedInvariant CfgFreshness CfgFetchAddresses.
Import ListNotations.

Definition cfg_input_value registers entry zero signed unsigned :=
 OrderValue (ValueState entry (collecting_finite_registers_meaning registers) zero) signed unsigned.
Definition cfg_input_annotation registers entry zero signed unsigned : cfg_annotation :=
 (cfg_input_value registers entry zero signed unsigned,
 CollectingFiniteCore registers entry
 (CollectingFiniteSlots (CollectingFiniteReusable RoundReady)
 (CollectingFiniteReusable RoundReady) (CollectingFiniteReusable RoundReady)) 0 0 []).
Definition cfg_input_problem code model exit registers entry zero signed unsigned :=
 CfgLocalProblem (order_code_image code) model (map fst code) exit
 (cfg_input_annotation registers entry zero signed unsigned).

Theorem cfg_input_value_contains registers entry zero signed unsigned file actualSigned actualUnsigned :
 machine_registers_gamma (collecting_finite_registers_meaning registers) file ->
 order_flag_gamma signed actualSigned -> order_flag_gamma unsigned actualUnsigned ->
 order_gamma (cfg_input_value registers entry zero signed unsigned)
 (OrderState (LoopState entry file zero) actualSigned actualUnsigned).
Proof.
 intros Hr Hs Hu; split; [|split; assumption].
 split; [reflexivity|split; [reflexivity|intros; apply Hr]].
Qed.
Theorem cfg_input_pipeline_contains model registers entry zero signed unsigned file actualSigned actualUnsigned :
 machine_registers_gamma (collecting_finite_registers_meaning registers) file ->
 order_flag_gamma signed actualSigned -> order_flag_gamma unsigned actualUnsigned ->
 cfg_normalized_gamma (cfg_input_annotation registers entry zero signed unsigned)
 (OrderState (LoopState entry file zero) actualSigned actualUnsigned,machine_round_initial model file entry).
Proof.
 intros Hr Hs Hu. split.
 - split; [apply cfg_input_value_contains; assumption|]. split.
   + change (collecting_core_gamma
     (collecting_initial (collecting_finite_registers_meaning registers) entry (fun _=>None))
     (machine_round_initial model file entry)).
     apply collecting_initial_cold_contains; exact Hr.
   + intros key Hkey; reflexivity.
 - apply cfg_initial_freshness.
Qed.
Definition cfg_input_count_initial_ok registers entry zero signed unsigned initial :=
 order_included (cfg_input_value registers entry zero signed unsigned) initial.
Theorem cfg_input_count_initial_contains registers entry zero signed unsigned initial file actualSigned actualUnsigned :
 cfg_input_count_initial_ok registers entry zero signed unsigned initial=true ->
 machine_registers_gamma (collecting_finite_registers_meaning registers) file ->
 order_flag_gamma signed actualSigned -> order_flag_gamma unsigned actualUnsigned ->
 order_gamma initial (OrderState (LoopState entry file zero) actualSigned actualUnsigned).
Proof.
 intros Hi Hr Hs Hu; eapply order_included_sound; [exact Hi|].
 apply cfg_input_value_contains; assumption.
Qed.

Definition cfg_code_supported code := forallb (fun item=>
 comparison_round_fetch_supported (snd item) &&
 match occurrence_pc (Some (InstructionOccurrence 0 (fst item))) with
 | PcOperand _=>true | _=>false end) code.
Lemma cfg_code_lookup_member code address instruction :
 order_code_image code address=Some instruction -> In (address,instruction) code.
Proof.
 rewrite order_code_image_reference.
 induction code as [|[location current] rest IH]; simpl; [discriminate|].
 destruct (Z.eqb address location) eqn:Hsame.
 - apply Z.eqb_eq in Hsame; subst location; intro H; inversion H; now left.
 - intro H; right; apply IH; exact H.
Qed.
Theorem cfg_code_supported_sound code : cfg_code_supported code=true ->
 cfg_supported_source_image (order_code_image code).
Proof.
 intros Hcheck address instruction Hlookup.
 unfold cfg_code_supported in Hcheck.
 apply forallb_forall with (x:=(address,instruction)) in Hcheck;
 [|eapply cfg_code_lookup_member; exact Hlookup].
 cbn [fst snd] in Hcheck; apply andb_true_iff in Hcheck as [Hsupported Hpc].
 split; [exact Hsupported|].
 destruct (occurrence_pc (Some (InstructionOccurrence 0 address))) eqn:Hresult; try discriminate.
 eexists; reflexivity.
Qed.
