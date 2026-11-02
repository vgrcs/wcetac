(* SPDX-License-Identifier: BSD-3-Clause
   Seeded first-retirement observations are derived by executing the residual
   scheduler. No prior issue/decode timestamps or common cache classification
   are supplied. This finite-prefix result is not the full recurring timing
   comparison across successive retirement boundaries. *)
From Stdlib Require Import List Bool Arith Lia Sorting.Permutation.
From WcetProof Require Import MachineRoundCore MachineRoundOrdering MachineResidualSeed
  MachineResidualSchedule PipelinePrefix.
Import ListNotations.
Local Open Scope nat_scope.

Fixpoint residual_phase_seed (first : nat) (phases : list machine_round_phase) := match phases with
| [] => [] | phase::rest => (first,phase)::residual_phase_seed (S first) rest end.
Fixpoint residual_phases_ordered phases := match phases with
| [] => true | first::rest =>
    forallb (fun phase => machine_round_phase_rank phase <=? machine_round_phase_rank first) rest &&
    residual_phases_ordered rest end.
Definition residual_phase_count phase phases :=
  length (filter (machine_round_phase_eqb phase) phases).
Definition residual_startup_phases_admitted phases :=
  negb (Nat.eqb (length phases) 0) && (length phases <=? 3) &&
  residual_phases_ordered phases &&
  (residual_phase_count RoundMissFI phases <=? 1) &&
  (residual_phase_count RoundEX phases <=? 1) &&
  (residual_phase_count RoundMEM phases <=? 1).
Definition residual_startup_rounds phases := match phases with
| [] => 0
| RoundMEM::_ => 1 | RoundEX::_ => 2 | RoundDI::_ => 3 | RoundMissFI::_ => 4 end.
Definition residual_startup_fetches phases :=
  Nat.min (3-length phases) (residual_startup_rounds phases).
Definition residual_round_word prepared :=
  (match residual_issue prepared with None => [] | Some serial => [PipelineFetch serial] end) ++
  map PipelineRetire (residual_retires prepared).
Fixpoint residual_source_prefix resources limit extras state := match extras with
| [] => []
| extra::rest =>
    let offered := if residual_next_issue state <? limit then Some extra else None in
    let prepared := machine_residual_step resources offered state in
    prepared :: residual_source_prefix resources limit rest (residual_after prepared) end.
Definition residual_startup_word resources limit extras first phases :=
  flat_map residual_round_word
    (residual_source_prefix resources limit
      (firstn (residual_startup_rounds phases) extras)
      (MachineResidualState (residual_phase_seed first phases) (first+length phases))).

Lemma residual_forallb_true keys : forallb (fun _ : nat => true) keys = true.
Proof. induction keys; simpl; auto. Qed.
Lemma residual_dependencies_empty resources serial :
  residual_dependencies_clear resources [] serial = true.
Proof. unfold residual_dependencies_clear,residual_reservations; simpl. apply residual_forallb_true. Qed.

Lemma residual_dependencies_no_reservations resources live serial :
  residual_reservations resources live = [] ->
  residual_dependencies_clear resources live serial = true.
Proof.
  intro Hempty; unfold residual_dependencies_clear; rewrite Hempty; simpl.
  apply residual_forallb_true.
Qed.
Ltac residual_startup_simpl :=
  repeat first [
    progress cbn [residual_source_prefix machine_residual_step residual_round_word residual_live
      residual_next_issue residual_after residual_issue residual_decode residual_retires
      residual_issuing residual_fresh residual_retiring residual_decoding residual_oldest_di
      residual_advance residual_chosen flat_map map fst snd app length seq] in *
  | progress unfold residual_issuing
  | progress unfold residual_fresh
  | progress unfold residual_decoding
  | progress unfold residual_chosen
  | progress rewrite ?Nat.add_succ_r,?Nat.add_0_r,?Nat.eqb_refl in *
  | match goal with |- context[?x <? ?y] =>
      let H := fresh "Hlt" in assert (H : (x <? y) = true) by (apply Nat.ltb_lt; lia); rewrite H end
  | match goal with |- context[?x <? ?y] =>
      let H := fresh "Hge" in assert (H : (x <? y) = false) by (apply Nat.ltb_ge; lia); rewrite H end
  | match goal with |- context[?x <=? ?y] =>
      let H := fresh "Hle" in assert (H : (x <=? y) = true) by (apply Nat.leb_le; lia); rewrite H end
  | match goal with |- context[?x <=? ?y] =>
      let H := fresh "Hgt" in assert (H : (x <=? y) = false) by (apply Nat.leb_gt; lia); rewrite H end
  | match goal with |- context[?x =? ?y] =>
      let H := fresh "Hne" in assert (H : (x =? y) = false) by (apply Nat.eqb_neq; lia); rewrite H end
  | match goal with |- context[residual_dependencies_clear ?rs ?live ?serial] =>
      let H := fresh "Hclear" in assert (H : residual_dependencies_clear rs live serial = true)
        by (apply residual_dependencies_no_reservations; reflexivity); rewrite H end
  ].
(* The oldest task retires after the number of completed logical rounds fixed
   by its entry phase. Every free slot is filled as early as the issue port
   permits. Only the required available source prefix is assumed. *)
Theorem residual_startup_observations_exact resources limit first phases a b c d :
  residual_startup_phases_admitted phases = true ->
  first + length phases + residual_startup_fetches phases <= limit ->
  residual_startup_word resources limit [a;b;c;d] first phases =
    map PipelineFetch (seq (first+length phases) (residual_startup_fetches phases)) ++
      [PipelineRetire first] /\
  map residual_retires
    (residual_source_prefix resources limit
      (firstn (residual_startup_rounds phases) [a;b;c;d])
      (MachineResidualState (residual_phase_seed first phases) (first+length phases))) =
    repeat [] (residual_startup_rounds phases - 1) ++ [[first]].
Proof.
  intros Hphases Hlimit.
  destruct phases as [|p0 [|p1 [|p2 [|p3 rest]]]];
    try (cbn [residual_startup_phases_admitted length Nat.eqb negb Nat.leb andb] in Hphases; discriminate).
  all: destruct p0; try destruct p1; try destruct p2;
    cbn [residual_startup_phases_admitted residual_phases_ordered residual_phase_count
      machine_round_phase_rank machine_round_phase_eqb filter length Nat.eqb negb Nat.leb andb] in Hphases;
    try discriminate.
  all: cbn [residual_startup_fetches residual_startup_rounds length Nat.sub Nat.min] in Hlimit |- *.
  all: split; unfold residual_startup_word; cbn [residual_startup_rounds firstn residual_phase_seed length repeat Nat.sub].
  all: destruct a,b; residual_startup_simpl.
  all: repeat match goal with |- context[residual_dependencies_clear ?rs ?live ?serial] =>
    destruct (residual_dependencies_clear rs live serial) eqn:?; residual_startup_simpl end.
  all: reflexivity.
Qed.


Corollary residual_startup_word_exact resources limit first phases a b c d :
  residual_startup_phases_admitted phases = true ->
  first + length phases + residual_startup_fetches phases <= limit ->
  residual_startup_word resources limit [a;b;c;d] first phases =
    map PipelineFetch (seq (first+length phases) (residual_startup_fetches phases)) ++
      [PipelineRetire first].
Proof. intros Hadmit Hlimit; exact (proj1 (residual_startup_observations_exact _ _ _ _ _ _ _ _ Hadmit Hlimit)). Qed.

(* Neither cache classification nor younger resource conflicts determine the
   nonidle word before the first retirement. Entry phases are shared here;
   a relation between independently represented entry seeds is not assumed. *)
Corollary residual_startup_word_independent
    first_resources second_resources first_limit second_limit first phases
    a b c d e f g h :
  residual_startup_phases_admitted phases = true ->
  first + length phases + residual_startup_fetches phases <= first_limit ->
  first + length phases + residual_startup_fetches phases <= second_limit ->
  residual_startup_word first_resources first_limit [a;b;c;d] first phases =
  residual_startup_word second_resources second_limit [e;f;g;h] first phases.
Proof.
  intros Hadmit Hfirst Hsecond.
  rewrite (residual_startup_word_exact _ _ _ _ _ _ _ _ Hadmit Hfirst).
  symmetry; now apply residual_startup_word_exact.
Qed.

Print Assumptions residual_startup_observations_exact.
Print Assumptions residual_startup_word_independent.

Theorem residual_source_prefix_realized resources limit extras state :
  exists inputs final,
    machine_residual_run resources state inputs
      (residual_source_prefix resources limit extras state) final /\
    length inputs = length extras.
Proof.
  revert state; induction extras as [|extra rest IH]; intro state.
  - exists [],state; split; [constructor|reflexivity].
  - let offered := constr:(if residual_next_issue state <? limit then Some extra else None) in
    destruct (IH (residual_after (machine_residual_step resources offered state)))
      as [inputs [final [Hrun Hlength]]].
    eexists; exists final; split; [cbn [residual_source_prefix]; constructor; exact Hrun|].
    cbn [length]; now rewrite Hlength.
Qed.
Print Assumptions residual_source_prefix_realized.
