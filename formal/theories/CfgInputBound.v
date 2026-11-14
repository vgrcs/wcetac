(* SPDX-License-Identifier: BSD-3-Clause
   Typed independent inputs bind the semantic premises of component validation.
   Byte decoding, array refinements and result classification are separate. *)
From Stdlib Require Import List Bool ZArith QArith.
From WcetProof Require Import RegisterIdentity MachineInstructions MachineRoundCore CollectingFinite
 AssemblyValueSemantics AssemblyOrderSemantics AssemblyOrderValues AssemblyOrderImage
 Flow CfgLocalClosure CfgLocalTiming CfgServiceRealization CfgMaximalExecution
 CfgBoundComposition CfgInputAdmission LocalRoundTiming.
Local Open Scope Q_scope.
Definition cfg_input_bound_check code model exit registers entry zero signed unsigned
 evidence delay g witness project dimensions_at initial rows sites terms offsets upper ranks cap :=
 cfg_code_supported code && collecting_finite_registers_admitb registers &&
 cfg_input_count_initial_ok registers entry zero signed unsigned initial &&
 cfg_bound_components_check (cfg_input_problem code model exit registers entry zero signed unsigned)
 evidence delay g witness project dimensions_at initial rows sites terms offsets upper ranks cap.
Lemma cfg_input_bound_checked code model exit registers entry zero signed unsigned
 evidence delay g witness project dimensions_at initial rows sites terms offsets upper ranks cap :
 cfg_input_bound_check code model exit registers entry zero signed unsigned
 evidence delay g witness project dimensions_at initial rows sites terms offsets upper ranks cap=true ->
 cfg_code_supported code=true /\ cfg_input_count_initial_ok registers entry zero signed unsigned initial=true /\
 cfg_bound_components_check (cfg_input_problem code model exit registers entry zero signed unsigned)
 evidence delay g witness project dimensions_at initial rows sites terms offsets upper ranks cap=true.
Proof. unfold cfg_input_bound_check; rewrite !andb_true_iff; tauto. Qed.

Theorem cfg_input_checked_maximal_bound code model exit registers entry zero signed unsigned
 evidence delay g witness project dimensions_at initial rows sites terms offsets upper ranks cap
 file actualSigned actualUnsigned start departure labels events after finish :
 let beginning := (OrderState (LoopState entry file zero) actualSigned actualUnsigned,
 machine_round_initial model file entry) in
 cfg_input_bound_check code model exit registers entry zero signed unsigned
 evidence delay g witness project dimensions_at initial rows sites terms offsets upper ranks cap=true ->
 machine_registers_gamma (collecting_finite_registers_meaning registers) file ->
 order_flag_gamma signed actualSigned -> order_flag_gamma unsigned actualUnsigned ->
 local_pending_service (cfg_emitted_pending (order_code_image code) model delay beginning start) departure delay ->
 cfg_running_trace (order_code_image code) model delay beginning start labels events after finish ->
 cfg_finite_maximal (order_code_image code) model delay after finish ->
 cfg_finished_at (order_code_image code) exit after /\ finish-start<=flow_claimed witness.
Proof.
 cbn zeta; intros Hcheck Hr Hs Hu Hservice Htrace Hmaximal.
 destruct (cfg_input_bound_checked _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ Hcheck) as [Hsupport [Hinitial Hcomponents]].
 eapply (cfg_checked_finite_maximal_bound (cfg_input_problem code model exit registers entry zero signed unsigned)
 evidence delay g witness project dimensions_at file entry zero actualSigned actualUnsigned start departure
 initial rows sites terms offsets upper ranks cap labels events after finish);
 [exact Hcomponents|apply cfg_code_supported_sound; exact Hsupport|exact Hservice|
 eapply cfg_input_count_initial_contains; eassumption|apply cfg_input_pipeline_contains; assumption|exact Htrace|exact Hmaximal].
Qed.

Theorem cfg_input_checked_no_infinite code model exit registers entry zero signed unsigned
 evidence delay g witness project dimensions_at initial rows sites terms offsets upper ranks cap
 file actualSigned actualUnsigned states clocks labels events departure :
 cfg_input_bound_check code model exit registers entry zero signed unsigned
 evidence delay g witness project dimensions_at initial rows sites terms offsets upper ranks cap=true ->
 states 0%nat=(OrderState (LoopState entry file zero) actualSigned actualUnsigned,machine_round_initial model file entry) ->
 machine_registers_gamma (collecting_finite_registers_meaning registers) file ->
 order_flag_gamma signed actualSigned -> order_flag_gamma unsigned actualUnsigned ->
 local_pending_service (cfg_emitted_pending (order_code_image code) model delay (states 0%nat) (clocks 0%nat)) departure delay ->
 ~(forall n,cfg_running_update (order_code_image code) model delay
 (states n) (clocks n) (labels n) (events n) (states (S n)) (clocks (S n))).
Proof.
 intros Hcheck Hstart Hr Hs Hu Hservice Hrun.
 destruct (cfg_input_bound_checked _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ Hcheck) as [Hsupport [Hinitial Hcomponents]].
 eapply (cfg_checked_no_infinite_execution (cfg_input_problem code model exit registers entry zero signed unsigned)
 evidence delay g witness project dimensions_at file entry zero actualSigned actualUnsigned states clocks labels events departure
 initial rows sites terms offsets upper ranks cap);
 [exact Hcomponents|exact Hstart|apply cfg_code_supported_sound; exact Hsupport|exact Hservice| |exact Hrun].
 rewrite Hstart; eapply cfg_input_count_initial_contains; eassumption.
Qed.
