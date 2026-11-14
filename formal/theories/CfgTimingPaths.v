(* SPDX-License-Identifier: BSD-3-Clause
   Executions project to labelled paths through immutable checked annotations.
   Coverage references choose checked supersets, never machine successors.
   No capacities or count evidence enter the construction. *)
From Stdlib Require Import List Bool Arith QArith.
From WcetProof Require Import Invariant InvariantCoveragePositions
 LocalRoundTiming CfgLocalClosure CfgCheckedInvariant CfgLocalTiming CfgTimingCoverage.
Import ListNotations.
Local Open Scope Q_scope.

Definition cfg_timing_edge p evidence source target label : Prop :=
 exists a outputs refs output upper,
 bounded_annotation evidence source=Some a /\
 cfg_local_timing_successors p a=Some outputs /\
 coverage_at evidence source=Some refs /\
 In (output,Some target) (combine outputs refs) /\
 snd output=label /\ bounded_annotation evidence target=Some upper /\
 cfg_annotation_included (fst output) upper=true.

Theorem cfg_checked_timing_step p evidence source a delay before clock label events after finish :
 cfg_local_check p evidence=true -> bounded_annotation evidence source=Some a ->
 cfg_normalized_gamma a before ->
 cfg_running_update (cfg_local_program p) (cfg_local_model p) delay before clock label events after finish ->
 exists target upper, cfg_timing_edge p evidence source target label /\
 bounded_annotation evidence target=Some upper /\ cfg_normalized_gamma upper after.
Proof.
 intros Hcheck Hsource Hgamma Hupdate.
 pose proof (@check_invariant_row unit cfg_annotation (cfg_local_interface p) tt evidence source
 Hcheck (@bounded_annotation_some cfg_annotation evidence source a Hsource)) as Hrow.
 unfold check_annotation in Hrow; rewrite Hsource in Hrow.
 destruct (coverage_at evidence source) as [refs|] eqn:Hrefs; [|discriminate].
 apply andb_true_iff in Hrow as [_ Hrow].
 change (match cfg_local_successors p a with
 | Some outputs=>check_coverage cfg_annotation_included evidence outputs refs
 | None=>false end=true) in Hrow.
 rewrite <-cfg_timing_successor_projection in Hrow.
 destruct (cfg_local_timing_successors p a) as [outputs|] eqn:Houtputs; [|discriminate].
 simpl in Hrow.
 destruct (cfg_running_update_timing_successors_contains p a outputs delay before clock label events after finish
 Hgamma Houtputs Hupdate) as [output [Hin [Hg [Hl Hcharge]]]].
 destruct (@checked_labelled_coverage_selected cfg_annotation local_round_label cfg_annotation_included
 evidence outputs refs output Hrow Hin) as [target [upper [Hpair [Hupper Hinclude]]]].
 exists target,upper; split.
 - exists a,outputs,refs,output,upper; repeat split; assumption.
 - split; [exact Hupper|]. eapply cfg_normalized_inclusion; [exact Hinclude|exact Hg].
Qed.

Inductive cfg_timing_path p evidence : nat -> list local_round_label -> nat -> Prop :=
| CfgTimingPathNil source : cfg_timing_path p evidence source [] source
| CfgTimingPathCons source middle target label labels :
 cfg_timing_edge p evidence source middle label ->
 cfg_timing_path p evidence middle labels target ->
 cfg_timing_path p evidence source (label::labels) target.

Theorem cfg_checked_trace_timing_path p evidence source a delay before clock labels events after finish :
 cfg_local_check p evidence=true -> bounded_annotation evidence source=Some a ->
 cfg_normalized_gamma a before ->
 cfg_running_trace (cfg_local_program p) (cfg_local_model p) delay before clock labels events after finish ->
 exists target upper, cfg_timing_path p evidence source labels target /\
 bounded_annotation evidence target=Some upper /\ cfg_normalized_gamma upper after.
Proof.
 intros Hcheck Hsource Hgamma Htrace; revert source a Hsource Hgamma.
 induction Htrace; intros source a Hsource Hgamma.
 - exists source,a; split; [constructor|auto].
 - destruct (cfg_checked_timing_step p evidence source a delay before clock label events middle middleClock
 Hcheck Hsource Hgamma H) as [next [b [Hedge [Hb Hg]]]].
 destruct (IHHtrace next b Hb Hg) as [target [upper [Hpath [Hupper Hafter]]]].
 exists target,upper; split; [econstructor; eauto|auto].
Qed.

Theorem cfg_checked_trace_timing_charge p evidence source a delay before clock labels events after finish :
 cfg_local_check p evidence=true -> bounded_annotation evidence source=Some a ->
 cfg_normalized_gamma a before ->
 cfg_running_trace (cfg_local_program p) (cfg_local_model p) delay before clock labels events after finish ->
 exists target, cfg_timing_path p evidence source labels target /\
 finish-clock<=local_round_charge_sum delay labels.
Proof.
 intros Hcheck Hsource Hg Htrace.
 destruct (cfg_checked_trace_timing_path p evidence source a delay before clock labels events after finish
 Hcheck Hsource Hg Htrace) as [target [upper [Hpath Hrest]]].
 exists target; split; [exact Hpath|]. eapply cfg_completed_trace_charge.
 eapply cfg_running_trace_completed; exact Htrace.
Qed.

Theorem cfg_checked_initial_timing_charge p evidence delay before clock labels events after finish :
 cfg_local_check p evidence=true -> cfg_normalized_gamma (cfg_local_entry p) before ->
 cfg_running_trace (cfg_local_program p) (cfg_local_model p) delay before clock labels events after finish ->
 exists target, cfg_timing_path p evidence (entry_reference evidence) labels target /\
 finish-clock<=local_round_charge_sum delay labels.
Proof.
 intros Hcheck Hg Htrace.
 assert (Hinitial:=Hcheck).
 unfold cfg_local_check,check_invariant in Hinitial.
 destruct (bounded_annotation evidence (entry_reference evidence)) as [entry|] eqn:He; [|discriminate].
 apply andb_true_iff in Hinitial as [Hinclude _].
 eapply cfg_checked_trace_timing_charge; [exact Hcheck|exact He| |exact Htrace].
 eapply cfg_normalized_inclusion; [exact Hinclude|exact Hg].
Qed.
