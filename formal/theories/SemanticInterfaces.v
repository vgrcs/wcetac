(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Machine-independent semantic and invariant-checking boundaries. Model
   admission includes explicit environmental assumptions where appropriate;
   it is not evidence of hardware applicability or a certificate field.
   Structural laws and state-local environmental progress are separate.
   Progress excludes stuck nonterminal states, not infinite executions.
   The checker below is exactly Invariant.check_invariant, specialized to an
   independently supplied program/model pair; no fixed point is computed. *)
From Stdlib Require Import List QArith Lqa.
From WcetProof Require Import Invariant.
Import ListNotations.
Local Open Scope Q_scope.
Set Implicit Arguments.

Record semantic_machine (Program Model State Event : Type) := {
  semantic_admitted : Program -> Model -> Prop;
  semantic_wf : Program -> Model -> State -> Prop;
  semantic_initial : Program -> Model -> State -> Prop;
  semantic_step : Program -> Model -> State -> Event -> State -> Prop;
  semantic_terminal : Program -> Model -> State -> Prop;
  semantic_clock : State -> Q
}.

Definition semantic_elapsed {P M S E} (machine : semantic_machine P M S E) before after :=
  semantic_clock machine after - semantic_clock machine before.
Definition semantic_unlabelled_step {P M S E} (machine : semantic_machine P M S E) p m before after :=
  exists event, semantic_step machine p m before event after.

Record semantic_machine_laws {P M S E} (machine : semantic_machine P M S E) : Prop := {
  semantic_initial_wf : forall p m state, semantic_admitted machine p m ->
    semantic_initial machine p m state -> semantic_wf machine p m state;
  semantic_step_wf : forall p m before event after, semantic_admitted machine p m ->
    semantic_wf machine p m before -> semantic_step machine p m before event after ->
    semantic_wf machine p m after;
  semantic_clock_monotone : forall p m before event after, semantic_admitted machine p m ->
    semantic_wf machine p m before -> semantic_step machine p m before event after ->
    semantic_clock machine before <= semantic_clock machine after;
  semantic_terminal_stops : forall p m state, semantic_admitted machine p m ->
    semantic_wf machine p m state -> semantic_terminal machine p m state ->
    forall event after, ~ semantic_step machine p m state event after
}.

(* A fixed external trace need only supply service on the generated prefixes
   where a request is pending. This obligation must not be strengthened into
   a hidden requirement that every unreachable annotation shares that trace. *)
Record semantic_progress_laws {P M S E} (machine : semantic_machine P M S E)
    (progress_scope : P -> M -> S -> Prop) : Prop := {
  semantic_local_progress : forall p m state, semantic_admitted machine p m ->
    semantic_wf machine p m state -> progress_scope p m state ->
    semantic_terminal machine p m state \/
      exists event after, semantic_step machine p m state event after
}.

Theorem semantic_elapsed_compose {P M S E} (machine : semantic_machine P M S E) first middle last :
  semantic_elapsed machine first last ==
  semantic_elapsed machine first middle + semantic_elapsed machine middle last.
Proof. unfold semantic_elapsed; ring. Qed.

Definition semantic_reachable {P M S E} (machine : semantic_machine P M S E) p m state :=
  @reachable unit S (fun _ => semantic_initial machine p m)
    (fun _ => semantic_unlabelled_step machine p m) tt state.

Theorem semantic_reachable_wf {P M S E} (machine : semantic_machine P M S E)
    (laws : semantic_machine_laws machine) p m state :
  semantic_admitted machine p m -> semantic_reachable machine p m state ->
  semantic_wf machine p m state.
Proof.
  intros Hadmitted Hreachable. induction Hreachable.
  - eapply semantic_initial_wf; eauto.
  - destruct H as [event Hstep]. eapply semantic_step_wf; eauto.
Qed.

(* Keeping the fixed independent inputs in this closure permits concretization
   to depend on their meaning, while reusing the existing generic theorem.
   This is an interface adapter, not a replacement checking algorithm. *)
Definition semantic_fixed_operations {P M A} (ops : invariant_interface (P * M) A) p m :=
  {| initial_annotation := fun _ : unit => initial_annotation ops (p,m);
     annotation_admitted := annotation_admitted ops;
     annotation_included := annotation_included ops;
     derived_successors := fun _ : unit => derived_successors ops (p,m) |}.

Record semantic_invariant_contract {P M S E A} (machine : semantic_machine P M S E)
    p m (ops : invariant_interface (P * M) A) (gamma : A -> S -> Prop) : Prop := {
  semantic_initial_containment : semantic_admitted machine p m -> forall state,
    semantic_initial machine p m state -> gamma (initial_annotation ops (p,m)) state;
  semantic_inclusion_containment : forall lower upper,
    annotation_included ops lower upper = true -> forall state,
    gamma lower state -> gamma upper state;
  semantic_successor_containment : semantic_admitted machine p m -> forall annotation outputs before event after,
    annotation_admitted ops annotation = true ->
    derived_successors ops (p,m) annotation = Some outputs ->
    gamma annotation before -> semantic_step machine p m before event after ->
    exists output, In (Some output) outputs /\ gamma output after
}.

Theorem semantic_fixed_check_identical {P M A} (ops : invariant_interface (P * M) A) p m evidence :
  check_invariant (semantic_fixed_operations ops p m) tt evidence =
  check_invariant ops (p,m) evidence.
Proof. reflexivity. Qed.

Theorem semantic_checked_invariant_sound {P M S E A} (machine : semantic_machine P M S E)
    p m (ops : invariant_interface (P * M) A) gamma
    (contract : semantic_invariant_contract machine p m ops gamma) evidence :
  semantic_admitted machine p m -> check_invariant ops (p,m) evidence = true ->
  forall state, semantic_reachable machine p m state -> covered gamma evidence state.
Proof.
  intros Hadmitted Hcheck state Hreachable.
  eapply (@check_invariant_sound unit A S (semantic_fixed_operations ops p m) gamma
    (fun _ => semantic_initial machine p m)
    (fun _ => semantic_unlabelled_step machine p m)).
  - intros [] s Hinitial. eapply semantic_initial_containment; eauto.
  - exact (semantic_inclusion_containment contract).
  - intros [] annotation outputs before after Hadmit Houtputs Hgamma [event Hstep].
    eapply semantic_successor_containment; eauto.
  - exact Hcheck.
  - exact Hreachable.
Qed.

Theorem semantic_checked_invariant_prefixed {P M S E A} (machine : semantic_machine P M S E)
    p m (ops : invariant_interface (P * M) A) gamma
    (contract : semantic_invariant_contract machine p m ops gamma) evidence :
  semantic_admitted machine p m -> check_invariant ops (p,m) evidence = true ->
  forall state,
    semantic_initial machine p m state \/
      (exists before event, covered gamma evidence before /\ semantic_step machine p m before event state) ->
    covered gamma evidence state.
Proof.
  intros Hadmitted Hcheck state Hpost.
  eapply (@checked_prefixed unit A S (semantic_fixed_operations ops p m) gamma
    (fun _ => semantic_initial machine p m)
    (fun _ => semantic_unlabelled_step machine p m)) with (p := tt).
  - intros [] s Hinitial. eapply semantic_initial_containment; eauto.
  - exact (semantic_inclusion_containment contract).
  - intros [] annotation outputs before after Hadmit Houtputs Hgamma [event Hstep].
    eapply semantic_successor_containment; eauto.
  - exact Hcheck.
  - destruct Hpost as [Hi|[before [event [Hcovered Hstep]]]].
    + left; exact Hi.
    + right; exists before; split; [exact Hcovered|exists event; exact Hstep].
Qed.

Print Assumptions semantic_reachable_wf.
Print Assumptions semantic_checked_invariant_sound.
Print Assumptions semantic_checked_invariant_prefixed.
