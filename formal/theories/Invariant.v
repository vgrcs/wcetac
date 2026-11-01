(* SPDX-License-Identifier: BSD-3-Clause *)
(* Immutable local invariant checking.  The executable definitions do not
   compute a fixed point, choose successors from the certificate, or search
   for a covering annotation.  A semantic instantiation must supply the
   containment theorems stated in [Semantics] below. *)
From Stdlib Require Import List Bool Arith Lia.
Import ListNotations.
Set Implicit Arguments.

Record invariant_interface (Program Annotation : Type) := {
  initial_annotation : Program -> Annotation;
  annotation_admitted : Annotation -> bool;
  annotation_included : Annotation -> Annotation -> bool;
  (* None means the transfer is unsupported.  A None in an otherwise
     successful output list is a proved-infeasible obligation. *)
  derived_successors : Program -> Annotation -> option (list (option Annotation))
}.

Record invariant_evidence (Annotation : Type) := {
  annotation_count : nat;
  entry_reference : nat;
  (* These pure lookup functions are an array interface.  No list indexing is
     hidden in the checker.  The executable adapter must supply immutable,
     constant-time arrays and account for that refinement separately. *)
  annotation_at : nat -> option Annotation;
  coverage_at : nat -> option (list (option nat))
}.

Definition bounded_annotation {A} (e : invariant_evidence A) (i : nat) :=
  if i <? annotation_count e then annotation_at e i else None.

Lemma bounded_annotation_some {A} (e : invariant_evidence A) i a :
  bounded_annotation e i = Some a -> i < annotation_count e.
Proof.
  unfold bounded_annotation. destruct (i <? annotation_count e) eqn:H;
    [apply Nat.ltb_lt in H; auto | discriminate].
Qed.

Fixpoint check_coverage {A} (included : A -> A -> bool)
    (e : invariant_evidence A) (outputs : list (option A))
    (references : list (option nat)) : bool :=
  match outputs, references with
  | [], [] => true
  | None :: outputs', None :: references' =>
      check_coverage included e outputs' references'
  | Some output :: outputs', Some reference :: references' =>
      match bounded_annotation e reference with
      | None => false
      | Some upper => included output upper &&
          check_coverage included e outputs' references'
      end
  | _, _ => false
  end.

Definition check_annotation {P A} (ops : invariant_interface P A) (p : P)
    (e : invariant_evidence A) (i : nat) : bool :=
  match bounded_annotation e i, coverage_at e i with
  | Some a, Some references =>
      annotation_admitted ops a &&
      match derived_successors ops p a with
      | None => false
      | Some outputs => check_coverage (annotation_included ops) e outputs references
      end
  | _, _ => false
  end.

Definition check_invariant {P A} (ops : invariant_interface P A) (p : P)
    (e : invariant_evidence A) : bool :=
  match bounded_annotation e (entry_reference e) with
  | None => false
  | Some entry =>
      annotation_included ops (initial_annotation ops p) entry &&
      forallb (check_annotation ops p e) (seq 0 (annotation_count e))
  end.

Lemma check_coverage_length {A} included (e : invariant_evidence A) outputs refs :
  check_coverage included e outputs refs = true -> length outputs = length refs.
Proof.
  revert refs. induction outputs as [|[output|] outputs IH];
    intros [|[reference|] refs]; simpl; try discriminate; auto.
  destruct (bounded_annotation e reference); try discriminate.
  intros H. apply andb_true_iff in H as [_ H]. simpl. f_equal. auto.
Qed.

Lemma check_coverage_selected {A} included (e : invariant_evidence A)
    outputs refs output :
  check_coverage included e outputs refs = true ->
  In (Some output) outputs ->
  exists reference upper,
    bounded_annotation e reference = Some upper /\ included output upper = true.
Proof.
  revert refs. induction outputs as [|[head|] outputs IH];
    intros [|[reference|] refs] H Hin; simpl in H; try discriminate;
    simpl in Hin; try contradiction.
  - destruct (bounded_annotation e reference) as [upper|] eqn:Hget;
      try discriminate.
    apply andb_true_iff in H as [Hhead Htail].
    destruct Hin as [Heq|Hin].
    + inversion Heq; subst. exists reference, upper. auto.
    + eapply IH; eauto.
  - destruct Hin as [Heq|Hin]; [discriminate | eapply IH; eauto].
Qed.

Lemma check_invariant_row {P A} (ops : invariant_interface P A) p e i :
  check_invariant ops p e = true -> i < annotation_count e ->
  check_annotation ops p e i = true.
Proof.
  unfold check_invariant.
  destruct (bounded_annotation e (entry_reference e)); try discriminate.
  intros H Hi. apply andb_true_iff in H as [_ H].
  apply forallb_forall with (x := i) in H; auto.
  apply in_seq. lia.
Qed.

(* Powersets are represented extensionally by predicates.  The finite table
   is merely evidence for one predicate, not a claimed complete lattice. *)
Section Semantics.
  Context {Program Annotation State : Type}.
  Variable ops : invariant_interface Program Annotation.
  Variable gamma : Annotation -> State -> Prop.
  Variable initial : Program -> State -> Prop.
  Variable step : Program -> State -> State -> Prop.

  Hypothesis initial_containment : forall p s,
    initial p s -> gamma (initial_annotation ops p) s.
  Hypothesis inclusion_containment : forall a b,
    annotation_included ops a b = true -> forall s, gamma a s -> gamma b s.
  Hypothesis successor_containment : forall p a outputs s t,
    annotation_admitted ops a = true ->
    derived_successors ops p a = Some outputs ->
    gamma a s -> step p s t ->
    exists output, In (Some output) outputs /\ gamma output t.

  Definition covered (e : invariant_evidence Annotation) (s : State) : Prop :=
    exists i a, bounded_annotation e i = Some a /\ gamma a s.

  Lemma checked_initial p e : check_invariant ops p e = true ->
    forall s, initial p s -> covered e s.
  Proof.
    unfold check_invariant. destruct (bounded_annotation e (entry_reference e))
      as [entry|] eqn:Hentry; try discriminate.
    intros H s Hinit. apply andb_true_iff in H as [Hinclude _].
    exists (entry_reference e), entry. split; auto.
    eapply inclusion_containment; eauto using initial_containment.
  Qed.

  Lemma checked_closure p e : check_invariant ops p e = true ->
    forall s t, covered e s -> step p s t -> covered e t.
  Proof.
    intros Hcheck s t [i [a [Hget Hgamma]]] Hstep.
    pose proof (@check_invariant_row Program Annotation ops p e i Hcheck
      (@bounded_annotation_some Annotation e i a Hget)) as Hrow.
    unfold check_annotation in Hrow. rewrite Hget in Hrow.
    destruct (coverage_at e i) as [refs|] eqn:Hrefs; try discriminate.
    apply andb_true_iff in Hrow as [Hadmit Hrow].
    destruct (derived_successors ops p a) as [outputs|] eqn:Houtputs;
      try discriminate.
    destruct (@successor_containment p a outputs s t Hadmit Houtputs Hgamma Hstep)
      as [output [Hin Hout]].
    destruct (@check_coverage_selected Annotation (annotation_included ops) e outputs refs
      output Hrow Hin) as [reference [upper [Hupper Hinclude]]].
    exists reference, upper. split; auto. eapply inclusion_containment; eauto.
  Qed.

  Definition successor_image (p : Program) (X : State -> Prop) : State -> Prop :=
    fun t => initial p t \/ exists s, X s /\ step p s t.

  Theorem checked_prefixed p e : check_invariant ops p e = true ->
    forall s, successor_image p (covered e) s -> covered e s.
  Proof.
    intros H s [Hinitial|[t [Ht Hstep]]].
    - eapply checked_initial; eauto.
    - eapply checked_closure; eauto.
  Qed.

  Inductive reachable (p : Program) : State -> Prop :=
  | reachable_initial : forall s, initial p s -> reachable p s
  | reachable_step : forall s t, reachable p s -> step p s t -> reachable p t.

  Theorem successor_image_monotone p (X Y : State -> Prop) :
    (forall s, X s -> Y s) ->
    forall t, successor_image p X t -> successor_image p Y t.
  Proof. intros H t [Hi|[s [Hs Hstep]]]; [left | right]; eauto. Qed.

  Theorem reachable_fixed p s :
    successor_image p (reachable p) s <-> reachable p s.
  Proof.
    split.
    - intros [Hi|[t [Hr Hstep]]].
      + now apply reachable_initial.
      + eapply reachable_step; eauto.
    - intro H. inversion H; subst.
      + now left.
      + right. eauto.
  Qed.

  (* This is fixed-point induction over the collecting reachability
     semantics.  Leastness of the supplied annotation is never required. *)
  Theorem check_invariant_sound p e : check_invariant ops p e = true ->
    forall s, reachable p s -> covered e s.
  Proof.
    intros Hcheck s Hr. induction Hr.
    - eapply checked_initial; eauto.
    - eapply checked_closure; eauto.
  Qed.

  Theorem reachable_least_closed p (X : State -> Prop) :
    (forall s, initial p s -> X s) ->
    (forall s t, X s -> step p s t -> X t) ->
    forall s, reachable p s -> X s.
  Proof. intros Hi Hc s Hr. induction Hr; eauto. Qed.

  Theorem reachable_least_prefixed p (X : State -> Prop) :
    (forall s, successor_image p X s -> X s) ->
    forall s, reachable p s -> X s.
  Proof.
    intros Hpre. apply reachable_least_closed.
    - intros s H. apply Hpre. now left.
    - intros s t Hs Hstep. apply Hpre. right. eauto.
  Qed.
End Semantics.

(* Exact counts for the checker traversal.  Array access, successor generation,
   inclusion checks and arithmetic have separate costs.  No claim that the
   size of the certificate is independent of the program is made here. *)
Definition scheduled_annotation_visits {A} (e : invariant_evidence A) : nat :=
  length (seq 0 (annotation_count e)).

Theorem one_visit_per_annotation {A} (e : invariant_evidence A) :
  scheduled_annotation_visits e = annotation_count e.
Proof. apply length_seq. Qed.

(* Executable instrumentation.  Every examined reference slot counts once,
   including a paired None (an infeasible obligation).  A shape mismatch at
   an empty reference list stops before examining another slot.  The initial
   inclusion check and domain/array operations are separate cost terms. *)
Fixpoint check_coverage_with_work {A} (included : A -> A -> bool)
    (e : invariant_evidence A) (outputs : list (option A))
    (references : list (option nat)) : bool * nat :=
  match outputs, references with
  | [], [] => (true, 0)
  | None :: outputs', None :: references' =>
      let rest := check_coverage_with_work included e outputs' references' in
      (fst rest, S (snd rest))
  | Some output :: outputs', Some reference :: references' =>
      match bounded_annotation e reference with
      | None => (false, 1)
      | Some upper =>
          let rest := check_coverage_with_work included e outputs' references' in
          (included output upper && fst rest, S (snd rest))
      end
  | _ :: _, _ :: _ => (false, 1)
  | _, _ => (false, 0)
  end.

Theorem check_coverage_with_work_refines {A} included (e : invariant_evidence A) outputs refs :
  fst (check_coverage_with_work included e outputs refs) = check_coverage included e outputs refs.
Proof.
  revert refs; induction outputs as [|[output|] outputs IH];
    intros [|[reference|] refs]; simpl; try reflexivity; try apply IH.
  destruct (bounded_annotation e reference); simpl; [rewrite IH|]; reflexivity.
Qed.

Theorem check_coverage_with_work_bound {A} included (e : invariant_evidence A) outputs refs :
  snd (check_coverage_with_work included e outputs refs) <= length refs.
Proof.
  revert refs; induction outputs as [|[output|] outputs IH];
    intros [|[reference|] refs]; simpl; try lia.
  - destruct (bounded_annotation e reference); simpl; specialize (IH refs); lia.
  - specialize (IH refs); lia.
Qed.

Theorem check_coverage_with_work_exact {A} included (e : invariant_evidence A) outputs refs :
  fst (check_coverage_with_work included e outputs refs) = true ->
  snd (check_coverage_with_work included e outputs refs) = length refs.
Proof.
  revert refs; induction outputs as [|[output|] outputs IH];
    intros [|[reference|] refs]; simpl; try discriminate; try reflexivity.
  - destruct (bounded_annotation e reference); simpl; [|discriminate].
    rewrite andb_true_iff; intros [_ H]; rewrite IH by exact H; reflexivity.
  - intro H; rewrite IH by exact H; reflexivity.
Qed.

Definition annotation_coverage_slots {A} (e : invariant_evidence A) i : nat :=
  match coverage_at e i with Some refs => length refs | None => 0 end.

Definition check_annotation_with_work {P A} (ops : invariant_interface P A) (p : P)
    (e : invariant_evidence A) (i : nat) : bool * nat :=
  match bounded_annotation e i, coverage_at e i with
  | Some a, Some references =>
      match derived_successors ops p a with
      | None => (false, 0)
      | Some outputs =>
          let checked := check_coverage_with_work (annotation_included ops) e outputs references in
          (annotation_admitted ops a && fst checked, snd checked)
      end
  | _, _ => (false, 0)
  end.

Theorem check_annotation_with_work_refines {P A} (ops : invariant_interface P A) p e i :
  fst (check_annotation_with_work ops p e i) = check_annotation ops p e i.
Proof.
  unfold check_annotation_with_work, check_annotation.
  destruct (bounded_annotation e i), (coverage_at e i); simpl; try reflexivity.
  destruct (derived_successors ops p a); simpl.
  - rewrite check_coverage_with_work_refines; reflexivity.
  - destruct (annotation_admitted ops a); reflexivity.
Qed.

Theorem check_annotation_with_work_bound {P A} (ops : invariant_interface P A) p e i :
  snd (check_annotation_with_work ops p e i) <= annotation_coverage_slots e i.
Proof.
  unfold check_annotation_with_work, annotation_coverage_slots.
  destruct (bounded_annotation e i), (coverage_at e i); simpl; try lia.
  destruct (derived_successors ops p a); simpl; [apply check_coverage_with_work_bound|lia].
Qed.

Theorem check_annotation_with_work_exact {P A} (ops : invariant_interface P A) p e i :
  fst (check_annotation_with_work ops p e i) = true ->
  snd (check_annotation_with_work ops p e i) = annotation_coverage_slots e i.
Proof.
  unfold check_annotation_with_work, annotation_coverage_slots.
  destruct (bounded_annotation e i), (coverage_at e i); simpl; try discriminate.
  destruct (derived_successors ops p a); simpl; [|discriminate].
  rewrite andb_true_iff; intros [_ H]; apply check_coverage_with_work_exact; exact H.
Qed.

Record invariant_check_work := InvariantCheckWork {
  invariant_check_result : bool;
  invariant_annotation_visits : nat;
  invariant_coverage_visits : nat
}.

Fixpoint check_annotations_with_work {P A} (ops : invariant_interface P A) p e indices : invariant_check_work :=
  match indices with
  | [] => InvariantCheckWork true 0 0
  | i :: rest =>
      let row := check_annotation_with_work ops p e i in
      let tail := check_annotations_with_work ops p e rest in
      InvariantCheckWork (fst row && invariant_check_result tail)
        (S (invariant_annotation_visits tail))
        (snd row + invariant_coverage_visits tail)
  end.

Definition coverage_slots_for {A} (e : invariant_evidence A) indices :=
  fold_right Nat.add 0 (map (annotation_coverage_slots e) indices).

Theorem check_annotations_with_work_refines {P A} (ops : invariant_interface P A) p e indices :
  invariant_check_result (check_annotations_with_work ops p e indices) =
    forallb (check_annotation ops p e) indices.
Proof.
  induction indices; simpl; [reflexivity|].
  rewrite check_annotation_with_work_refines, IHindices; reflexivity.
Qed.

Theorem check_annotations_with_work_annotations {P A} (ops : invariant_interface P A) p e indices :
  invariant_annotation_visits (check_annotations_with_work ops p e indices) = length indices.
Proof. induction indices; simpl; congruence. Qed.

Theorem check_annotations_with_work_coverage_bound {P A} (ops : invariant_interface P A) p e indices :
  invariant_coverage_visits (check_annotations_with_work ops p e indices) <= coverage_slots_for e indices.
Proof.
  induction indices as [|i rest IH]; simpl; [lia|].
  pose proof (check_annotation_with_work_bound ops p e i).
  unfold coverage_slots_for in *; simpl in *; lia.
Qed.

Theorem check_annotations_with_work_coverage_exact {P A} (ops : invariant_interface P A) p e indices :
  invariant_check_result (check_annotations_with_work ops p e indices) = true ->
  invariant_coverage_visits (check_annotations_with_work ops p e indices) = coverage_slots_for e indices.
Proof.
  induction indices as [|i rest IH]; simpl; [reflexivity|].
  rewrite andb_true_iff; intros [Hrow Htail].
  rewrite (check_annotation_with_work_exact ops p e i Hrow), (IH Htail); reflexivity.
Qed.

Definition check_invariant_with_work {P A} (ops : invariant_interface P A) p e : invariant_check_work :=
  match bounded_annotation e (entry_reference e) with
  | None => InvariantCheckWork false 0 0
  | Some entry =>
      let scan := check_annotations_with_work ops p e (seq 0 (annotation_count e)) in
      InvariantCheckWork
        (annotation_included ops (initial_annotation ops p) entry && invariant_check_result scan)
        (invariant_annotation_visits scan) (invariant_coverage_visits scan)
  end.

Theorem check_invariant_with_work_refines {P A} (ops : invariant_interface P A) p e :
  invariant_check_result (check_invariant_with_work ops p e) = check_invariant ops p e.
Proof.
  unfold check_invariant_with_work, check_invariant.
  destruct (bounded_annotation e (entry_reference e)); simpl; [|reflexivity].
  rewrite check_annotations_with_work_refines; reflexivity.
Qed.

Theorem check_invariant_with_work_bound {P A} (ops : invariant_interface P A) p e :
  invariant_annotation_visits (check_invariant_with_work ops p e) +
    invariant_coverage_visits (check_invariant_with_work ops p e) <=
  annotation_count e + coverage_slots_for e (seq 0 (annotation_count e)).
Proof.
  unfold check_invariant_with_work; destruct (bounded_annotation e (entry_reference e)); simpl; [|lia].
  rewrite check_annotations_with_work_annotations, length_seq.
  pose proof (check_annotations_with_work_coverage_bound ops p e (seq 0 (annotation_count e))); lia.
Qed.

Theorem check_invariant_with_work_exact {P A} (ops : invariant_interface P A) p e :
  invariant_check_result (check_invariant_with_work ops p e) = true ->
  invariant_annotation_visits (check_invariant_with_work ops p e) = annotation_count e /\
  invariant_coverage_visits (check_invariant_with_work ops p e) =
    coverage_slots_for e (seq 0 (annotation_count e)).
Proof.
  unfold check_invariant_with_work; destruct (bounded_annotation e (entry_reference e)); simpl; [|discriminate].
  rewrite andb_true_iff; intros [_ Hscan]; split.
  - rewrite check_annotations_with_work_annotations, length_seq; reflexivity.
  - apply check_annotations_with_work_coverage_exact; exact Hscan.
Qed.
