(* SPDX-License-Identifier: BSD-3-Clause *)
(* Immutable array refinement of the local invariant checker. The producer
   supplies only annotations and coverage references; [ops] derives all local
   obligations from the independently supplied program. The semantic premises
   below are exactly those of Invariant.v and concern the consumer operations,
   never a producer or its fixed-point search.

   Annotation and row accesses use bounded primitive-array indices. Each row
   of coverage references is a sequential list: no execution path uses [nth]
   or searches for a covering annotation. List views occur only in proofs.
   Primitive array and uint63 specifications remain runtime assumptions. *)
From Stdlib Require Import List Bool Arith ZArith Lia PArray Uint63.
From WcetProof Require Import Invariant CountArray.
Import ListNotations.
Set Implicit Arguments.
Open Scope nat_scope.

Record immutable_invariant_arrays (A : Type) := InvariantArrays {
  invariant_array_entry : nat;
  invariant_array_annotations : PArray.array@{count_array_universe} (option A);
  invariant_array_coverage :
    PArray.array@{count_array_universe} (option (list (option nat)))
}.

(* The bound is checked before conversion to a native index. Even an index
   at or beyond 2^63 cannot wrap around into a valid certificate entry. *)
Definition invariant_array_lookup {A}
    (a : PArray.array@{count_array_universe} (option A)) i : option A :=
  if i <? count_array_length a then count_array_get a i else None.

Lemma invariant_array_lookup_in_bounds {A}
    (a : PArray.array@{count_array_universe} (option A)) i x :
  invariant_array_lookup a i = Some x ->
  i < count_array_length a /\
  Uint63.ltb (count_array_index i) (PArray.length a) = true.
Proof.
  unfold invariant_array_lookup. destruct (i <? count_array_length a) eqn:Hi;
    [|discriminate]. apply Nat.ltb_lt in Hi. intros _. split; auto.
  now apply count_array_in_bounds.
Qed.

Lemma invariant_array_lookup_outside {A}
    (a : PArray.array@{count_array_universe} (option A)) i :
  count_array_length a <= i -> invariant_array_lookup a i = None.
Proof.
  intros Hi. unfold invariant_array_lookup.
  assert (H : (i <? count_array_length a) = false) by (apply Nat.ltb_ge; exact Hi).
  now rewrite H.
Qed.

Lemma invariant_array_lookup_no_wrap {A}
    (a : PArray.array@{count_array_universe} (option A)) i :
  (Uint63.wB <= Z.of_nat i)%Z -> invariant_array_lookup a i = None.
Proof.
  intros Hi. apply invariant_array_lookup_outside.
  pose proof (Uint63.to_Z_bounded (PArray.length a)) as [Hlo Hhi].
  unfold count_array_length. apply Nat2Z.inj_le.
  rewrite Z2Nat.id by exact Hlo. lia.
Qed.

Definition invariant_array_evidence {A} (a : immutable_invariant_arrays A) :
    invariant_evidence A :=
  {| annotation_count := count_array_length (invariant_array_annotations a);
     entry_reference := invariant_array_entry a;
     annotation_at := invariant_array_lookup (invariant_array_annotations a);
     coverage_at := invariant_array_lookup (invariant_array_coverage a) |}.

Lemma invariant_array_bounded_annotation {A} (a : immutable_invariant_arrays A) i :
  bounded_annotation (invariant_array_evidence a) i =
    invariant_array_lookup (invariant_array_annotations a) i.
Proof.
  unfold bounded_annotation, invariant_array_evidence, invariant_array_lookup;
    simpl. destruct (i <? count_array_length (invariant_array_annotations a));
    reflexivity.
Qed.

Definition invariant_array_shape_ok {A} (a : immutable_invariant_arrays A) : bool :=
  count_array_dimension_ok (count_array_length (invariant_array_annotations a)) &&
  Nat.eqb (count_array_length (invariant_array_coverage a))
    (count_array_length (invariant_array_annotations a)).

Lemma invariant_array_shape_components {A} (a : immutable_invariant_arrays A) :
  invariant_array_shape_ok a = true ->
  (Z.of_nat (count_array_length (invariant_array_annotations a)) < Uint63.wB)%Z /\
  count_array_length (invariant_array_coverage a) =
    count_array_length (invariant_array_annotations a).
Proof.
  unfold invariant_array_shape_ok, count_array_dimension_ok.
  rewrite andb_true_iff, Z.ltb_lt, Nat.eqb_eq. auto.
Qed.

Definition check_invariant_array_with_work {P A} (ops : invariant_interface P A)
    (p : P) (a : immutable_invariant_arrays A) : invariant_check_work :=
  if invariant_array_shape_ok a
  then check_invariant_with_work ops p (invariant_array_evidence a)
  else InvariantCheckWork false 0 0.

Definition check_invariant_array {P A} (ops : invariant_interface P A)
    (p : P) (a : immutable_invariant_arrays A) : bool :=
  invariant_check_result (check_invariant_array_with_work ops p a).

Theorem check_invariant_array_refines {P A} (ops : invariant_interface P A) p a :
  check_invariant_array ops p a =
    (invariant_array_shape_ok a && check_invariant ops p (invariant_array_evidence a)).
Proof.
  unfold check_invariant_array, check_invariant_array_with_work.
  destruct (invariant_array_shape_ok a); simpl;
    [apply check_invariant_with_work_refines|reflexivity].
Qed.

Theorem checked_invariant_array_shape {P A} (ops : invariant_interface P A) p a :
  check_invariant_array ops p a = true -> invariant_array_shape_ok a = true.
Proof. rewrite check_invariant_array_refines, andb_true_iff; tauto. Qed.

Theorem checked_invariant_array_generic {P A} (ops : invariant_interface P A) p a :
  check_invariant_array ops p a = true ->
  check_invariant ops p (invariant_array_evidence a) = true.
Proof. rewrite check_invariant_array_refines, andb_true_iff; tauto. Qed.

Definition invariant_array_coverage_slots {A} (a : immutable_invariant_arrays A) :=
  coverage_slots_for (invariant_array_evidence a)
    (seq 0 (count_array_length (invariant_array_annotations a))).

Theorem check_invariant_array_work_bound {P A} (ops : invariant_interface P A) p a :
  invariant_annotation_visits (check_invariant_array_with_work ops p a) +
    invariant_coverage_visits (check_invariant_array_with_work ops p a) <=
  count_array_length (invariant_array_annotations a) + invariant_array_coverage_slots a.
Proof.
  unfold check_invariant_array_with_work, invariant_array_coverage_slots.
  destruct (invariant_array_shape_ok a); simpl; [|lia].
  apply check_invariant_with_work_bound.
Qed.

Theorem check_invariant_array_work_exact {P A} (ops : invariant_interface P A) p a :
  check_invariant_array ops p a = true ->
  invariant_annotation_visits (check_invariant_array_with_work ops p a) =
    count_array_length (invariant_array_annotations a) /\
  invariant_coverage_visits (check_invariant_array_with_work ops p a) =
    invariant_array_coverage_slots a.
Proof.
  unfold check_invariant_array, check_invariant_array_with_work,
    invariant_array_coverage_slots.
  destruct (invariant_array_shape_ok a); [|discriminate].
  apply check_invariant_with_work_exact.
Qed.

(* Optional list decoder. Allocation is checked against its mathematical
   length before filling; native truncation cannot alter the certificate.
   The initial entry and every coverage reference are validated by checking. *)
Definition invariant_array_of_lists {A} entry (annotations : list A)
    (references : list (list (option nat))) : option (immutable_invariant_arrays A) :=
  if Nat.eqb (List.length annotations) (List.length references) then
    match count_array_of_list None (map (@Some A) annotations),
          count_array_of_list None (map (@Some (list (option nat))) references) with
    | Some aa, Some rr => Some (InvariantArrays entry aa rr)
    | _, _ => None
    end
  else None.

Lemma invariant_array_of_lists_parts {A} entry (annotations : list A) references a :
  invariant_array_of_lists entry annotations references = Some a ->
  invariant_array_entry a = entry /\
  List.length annotations = List.length references /\
  count_array_of_list None (map (@Some A) annotations) =
    Some (invariant_array_annotations a) /\
  count_array_of_list None (map (@Some (list (option nat))) references) =
    Some (invariant_array_coverage a).
Proof.
  unfold invariant_array_of_lists.
  destruct (Nat.eqb (List.length annotations) (List.length references)) eqn:Hlen;
    [apply Nat.eqb_eq in Hlen|discriminate].
  destruct (count_array_of_list None (map Some annotations)) eqn:Ha; [|discriminate].
  destruct (count_array_of_list None (map Some references)) eqn:Hr; [|discriminate].
  intros Heq. inversion Heq; subst; simpl. auto.
Qed.

Theorem invariant_array_of_lists_lengths {A} entry (annotations : list A) references a :
  invariant_array_of_lists entry annotations references = Some a ->
  count_array_length (invariant_array_annotations a) = List.length annotations /\
  count_array_length (invariant_array_coverage a) = List.length references.
Proof.
  intros H. destruct (@invariant_array_of_lists_parts A entry annotations references a H) as [_ [_ [Ha Hr]]].
  split; [apply count_array_of_list_length in Ha|apply count_array_of_list_length in Hr];
    rewrite length_map in *; assumption.
Qed.

Lemma nth_some_is_nth_error {A} (xs : list A) i :
  nth i (map (@Some A) xs) None = nth_error xs i.
Proof. revert i; induction xs; intros [|i]; simpl; auto. Qed.

Lemma invariant_array_of_list_lookup {A} (xs : list A) a i :
  count_array_of_list None (map (@Some A) xs) = Some a ->
  invariant_array_lookup a i = nth_error xs i.
Proof.
  intros Ha. pose proof (count_array_of_list_length _ _ _ _ Ha) as Hlen.
  rewrite length_map in Hlen. unfold invariant_array_lookup.
  destruct (i <? count_array_length a) eqn:Hi.
  - apply Nat.ltb_lt in Hi. rewrite (count_array_of_list_get _ _ _ _ Ha i)
      by (rewrite length_map; lia). apply nth_some_is_nth_error.
  - apply Nat.ltb_ge in Hi. symmetry. apply nth_error_None. lia.
Qed.

Theorem invariant_array_of_lists_annotation {A} entry (annotations : list A) references a i :
  invariant_array_of_lists entry annotations references = Some a ->
  bounded_annotation (invariant_array_evidence a) i = nth_error annotations i.
Proof.
  intros H. destruct (@invariant_array_of_lists_parts A entry annotations references a H) as [_ [_ [Ha _]]].
  rewrite invariant_array_bounded_annotation.
  now apply invariant_array_of_list_lookup.
Qed.

Theorem invariant_array_of_lists_coverage {A} entry (annotations : list A) references a i :
  invariant_array_of_lists entry annotations references = Some a ->
  coverage_at (invariant_array_evidence a) i = nth_error references i.
Proof.
  intros H. destruct (@invariant_array_of_lists_parts A entry annotations references a H) as [_ [_ [_ Hr]]].
  simpl. now apply invariant_array_of_list_lookup.
Qed.

Definition check_invariant_indexed_with_work {P A} (ops : invariant_interface P A)
    p entry (annotations : list A) (references : list (list (option nat))) :=
  match invariant_array_of_lists entry annotations references with
  | Some a => check_invariant_array_with_work ops p a
  | None => InvariantCheckWork false 0 0
  end.

Definition check_invariant_indexed {P A} (ops : invariant_interface P A)
    p entry annotations references :=
  invariant_check_result
    (check_invariant_indexed_with_work ops p entry annotations references).

Definition invariant_list_coverage_slots (references : list (list (option nat))) :=
  fold_right Nat.add 0 (map (@List.length (option nat)) references).

Lemma invariant_tabulate_nth_error {A} (xs : list A) :
  map (nth_error xs) (seq 0 (List.length xs)) = map (@Some A) xs.
Proof.
  apply nth_ext with (d := None) (d' := None).
  - rewrite !length_map, length_seq. reflexivity.
  - intros n Hn. rewrite length_map, length_seq in Hn.
    rewrite count_tabulate_nth by exact Hn.
    symmetry. apply nth_some_is_nth_error.
Qed.

Theorem invariant_array_of_lists_slots {A} entry (annotations : list A) references a :
  invariant_array_of_lists entry annotations references = Some a ->
  invariant_array_coverage_slots a = invariant_list_coverage_slots references.
Proof.
  intros H. destruct (@invariant_array_of_lists_parts A entry annotations references a H)
    as [_ [Hlen _]].
  destruct (@invariant_array_of_lists_lengths A entry annotations references a H)
    as [Ha _].
  unfold invariant_array_coverage_slots, coverage_slots_for,
    invariant_list_coverage_slots. rewrite Ha, Hlen. f_equal.
  transitivity (map (fun i => match nth_error references i with
    | Some row => List.length row | None => 0 end) (seq 0 (List.length references))).
  - apply map_ext. intros i. unfold annotation_coverage_slots.
    now rewrite (@invariant_array_of_lists_coverage A entry annotations references a i H).
  - change (map (fun i => (fun row : option (list (option nat)) =>
       match row with Some r => List.length r | None => 0 end) (nth_error references i))
       (seq 0 (List.length references)) = map (@List.length (option nat)) references).
    rewrite <- map_map, invariant_tabulate_nth_error, map_map. reflexivity.
Qed.

(* Cost of decoding is linear in the number of rows. The payload reference
   lists are shared and then traversed once by the semantic checker. *)
Theorem check_invariant_indexed_work_bound {P A} (ops : invariant_interface P A)
    p entry annotations references :
  invariant_annotation_visits (check_invariant_indexed_with_work ops p entry annotations references) +
    invariant_coverage_visits (check_invariant_indexed_with_work ops p entry annotations references) <=
  List.length annotations + invariant_list_coverage_slots references.
Proof.
  unfold check_invariant_indexed_with_work.
  destruct (invariant_array_of_lists entry annotations references) as [a|] eqn:H;
    simpl; [|lia].
  pose proof (check_invariant_array_work_bound ops p a) as Hb.
  destruct (@invariant_array_of_lists_lengths A entry annotations references a H) as [Ha _].
  now rewrite Ha, (@invariant_array_of_lists_slots A entry annotations references a H) in Hb.
Qed.

Theorem check_invariant_indexed_work_exact {P A} (ops : invariant_interface P A)
    p entry annotations references :
  check_invariant_indexed ops p entry annotations references = true ->
  invariant_annotation_visits (check_invariant_indexed_with_work ops p entry annotations references) =
    List.length annotations /\
  invariant_coverage_visits (check_invariant_indexed_with_work ops p entry annotations references) =
    invariant_list_coverage_slots references.
Proof.
  unfold check_invariant_indexed, check_invariant_indexed_with_work.
  destruct (invariant_array_of_lists entry annotations references) as [a|] eqn:H;
    [|discriminate]. intros Hcheck.
  pose proof (check_invariant_array_work_exact ops p a Hcheck) as Hwork.
  destruct (@invariant_array_of_lists_lengths A entry annotations references a H) as [Ha _].
  now rewrite Ha, (@invariant_array_of_lists_slots A entry annotations references a H) in Hwork.
Qed.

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

  Theorem check_invariant_array_sound p a :
    check_invariant_array ops p a = true ->
    forall s, reachable initial step p s -> covered gamma (invariant_array_evidence a) s.
  Proof.
    intros Hcheck. eapply check_invariant_sound;
      eauto using checked_invariant_array_generic.
  Qed.

  Theorem checked_invariant_array_prefixed p a :
    check_invariant_array ops p a = true ->
    forall s, successor_image initial step p (covered gamma (invariant_array_evidence a)) s ->
      covered gamma (invariant_array_evidence a) s.
  Proof.
    intros Hcheck. eapply checked_prefixed;
      eauto using checked_invariant_array_generic.
  Qed.

  Theorem check_invariant_indexed_sound p entry annotations references :
    check_invariant_indexed ops p entry annotations references = true ->
    forall s, reachable initial step p s ->
      exists i a, nth_error annotations i = Some a /\ gamma a s.
  Proof.
    unfold check_invariant_indexed, check_invariant_indexed_with_work.
    destruct (invariant_array_of_lists entry annotations references) as [a|] eqn:H;
      [|discriminate].
    intros Hcheck s Hreach.
    destruct (@check_invariant_array_sound p a Hcheck s Hreach)
      as [i [upper [Hi Hgamma]]].
    exists i, upper. split; [|assumption].
    now rewrite (@invariant_array_of_lists_annotation Annotation entry annotations references a i H) in Hi.
  Qed.
End Semantics.
