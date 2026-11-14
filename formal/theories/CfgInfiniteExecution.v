(* SPDX-License-Identifier: BSD-3-Clause
   Composition of operational retirement progress and independent checked
   count/progress evidence. No pipeline-round bound is assumed. *)
From Stdlib Require Import List Arith Lia QArith.
From WcetProof Require Import RegisterIdentity AssemblyValueSemantics AssemblyOrderSemantics
 AssemblyOrderValues AssemblyOrderTermination MachineRoundCore LocalRoundTiming
 CfgLocalTiming CfgServiceRealization CfgFetchAddresses CfgEmptyProgress
 CfgObservationAccounting CfgProgressAccounting.
Import ListNotations.

Fixpoint cfg_run_labels (labels:nat -> local_round_label) start rounds :=
 match rounds with O=>[] | S n=>labels start::cfg_run_labels labels (S start) n end.
Fixpoint cfg_run_events (events:nat -> list machine_round_observation) start rounds :=
 match rounds with O=>[] | S n=>events start++cfg_run_events events (S start) n end.
Lemma cfg_run_labels_length labels rounds : forall start,
 length (cfg_run_labels labels start rounds)=rounds.
Proof. induction rounds; intros; simpl; auto. Qed.
Lemma cfg_run_events_append events first : forall start second,
 cfg_run_events events start (first+second)=
 cfg_run_events events start first++cfg_run_events events (start+first) second.
Proof.
 induction first; intros start second; simpl.
 - rewrite Nat.add_0_r; reflexivity.
 - rewrite IHfirst,app_assoc; replace (S start+first)%nat with (start+S first)%nat by lia; reflexivity.
Qed.

Section Run.
Variables (program:order_program) (parameters:machine_round_model) (delay:Q).
Variable states : nat -> (order_state * machine_round_core).
Variable clocks : nat -> Q.
Variable labels : nat -> local_round_label.
Variable events : nat -> list machine_round_observation.
Hypothesis updates : forall n,cfg_completed_update program parameters delay
 (states n) (clocks n) (labels n) (events n) (states (S n)) (clocks (S n)).
Lemma cfg_run_segment rounds : forall start,
 cfg_completed_trace program parameters delay (states start) (clocks start)
 (cfg_run_labels labels start rounds) (cfg_run_events events start rounds)
 (states (start+rounds)%nat) (clocks (start+rounds)%nat).
Proof.
 induction rounds; intro start; simpl.
 - rewrite Nat.add_0_r; constructor.
 - replace (start+S rounds)%nat with (S start+rounds)%nat by lia.
   econstructor; [apply updates|apply IHrounds].
Qed.

Theorem cfg_no_infinite_nonterminal_run model file entry zero signed unsigned
 departure exit initial rows sites terms offsets upper ranks cap :
 states 0=(OrderState (LoopState entry file zero) signed unsigned,machine_round_initial model file entry) ->
 cfg_supported_source_image program ->
 local_pending_service (cfg_emitted_pending program parameters delay (states 0) (clocks 0)) departure delay ->
 order_total_check program exit initial rows sites terms offsets upper ranks cap=true ->
 order_gamma initial (fst (states 0)) ->
 (forall n,program (order_pc (fst (states n)))<>None) -> False.
Proof.
 intros Hinitial Himage Hservice Hcheck Hvalue Hnonterminal.
 assert (Hunbounded:forall count,exists n,(count<=cfg_retirement_count (cfg_run_events events 0 n))%nat).
 { intro count; induction count as [|count [n Hcount]].
   - exists 0%nat; simpl; lia.
   - pose proof (cfg_run_segment n 0) as Hprefix; cbn [Nat.add] in Hprefix.
     destruct (states n) as [state core] eqn:Hstate.
     destruct (program (order_pc state)) as [instruction|] eqn:Hsource.
     2: { specialize (Hnonterminal n); rewrite Hstate in Hnonterminal; simpl in Hnonterminal; contradiction. }
     rewrite Hinitial in Hprefix,Hservice.
     destruct (cfg_nonterminal_every_long_trace_retires _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ Himage Hservice Hprefix Hsource)
     as [rounds Hprogress].
     pose proof (cfg_run_segment rounds n) as Hsuffix; rewrite Hstate in Hsuffix.
     pose proof (Hprogress _ _ _ _ _ Hsuffix ltac:(rewrite cfg_run_labels_length; lia)) as Hpositive.
     exists (n+rounds)%nat.
     rewrite cfg_run_events_append,cfg_retirement_count_app; cbn [Nat.add]; lia. }
 destruct (Hunbounded (S (Z.to_nat ((cap+1)*upper+cap)))) as [n Hlarge].
 pose proof (cfg_run_segment n 0) as Hprefix; cbn [Nat.add] in Hprefix.
 pose proof (cfg_checked_progress_bounds_retirement_observations _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ Hcheck Hvalue Hprefix) as Hbound.
 lia.
Qed.
End Run.
