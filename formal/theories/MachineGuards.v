(* SPDX-License-Identifier: BSD-3-Clause *)
(* The signed part of the existing calculated backward comparison, followed
   by sparse saved restrictions and branch disjunction.  This mirrors pairs,
   backwardAnalysis2 and joinFeasibleProjections, not a replacement forward
   analysis.  None in a selected projection denotes an impossible relation;
   Some of the empty map denotes a possible, unrestricted relation.

   The theorem is about the numeric/register projection.  The unsigned
   segment split and hull, tagged/provenance adapters, concrete Control byte
   encoding, instruction decoding, and CFG targets remain separate proofs.
*)
From Stdlib Require Import List ZArith Bool Lia.
From WcetProof Require Import RegisterIdentity Word32 MachineInstructions.
Import ListNotations.
Open Scope Z_scope.
Set Implicit Arguments.

Inductive machine_signed_relation := GuardLT | GuardEQ | GuardGT.
Definition machine_signed_holds relation x y : Prop := match relation with
| GuardLT => x < y | GuardEQ => x = y | GuardGT => y < x end.

Definition guard_interval_meet a b : option signed_interval :=
  let lo := Z.max (interval_lower a) (interval_lower b) in
  let hi := Z.min (interval_upper a) (interval_upper b) in
  if lo <=? hi then Some (SignedInterval lo hi) else None.

Lemma guard_interval_meet_contains a b x :
  interval_gamma a x -> interval_gamma b x ->
  exists result, guard_interval_meet a b = Some result /\ interval_gamma result x.
Proof.
  intros [Hx Ha] [_ Hb]; unfold guard_interval_meet.
  assert (Hlo : Z.max (interval_lower a) (interval_lower b) <= x) by (apply Z.max_lub; lia).
  assert (Hhi : x <= Z.min (interval_upper a) (interval_upper b)) by (apply Z.min_glb; lia).
  assert (Hvalid : (Z.max (interval_lower a) (interval_lower b) <=?
    Z.min (interval_upper a) (interval_upper b)) = true) by (apply Z.leb_le; lia).
  rewrite Hvalid. eexists; split; [reflexivity|]. unfold interval_gamma; simpl; auto.
Qed.

Definition guard_project_lt a b : option (signed_interval * signed_interval) :=
  let aa := SignedInterval (interval_lower a) (Z.min (interval_upper a) (interval_upper b - 1)) in
  let bb := SignedInterval (Z.max (interval_lower b) (interval_lower a + 1)) (interval_upper b) in
  if (interval_lower aa <=? interval_upper aa) && (interval_lower bb <=? interval_upper bb)
  then Some (aa,bb) else None.
Definition guard_project_signed relation a b := match relation with
| GuardLT => guard_project_lt a b
| GuardEQ => option_map (fun common => (common,common)) (guard_interval_meet a b)
| GuardGT => option_map (fun pair => (snd pair,fst pair)) (guard_project_lt b a) end.

(* The source spells min/max as strict conditional bounds.  Check that those
   clauses, including its redundant emptiness test, implement this calculation
   before dealing with machine-word endpoint encoding in a later adapter. *)
Definition guard_source_project_lt a b :=
  let ahi := if interval_upper a <? interval_upper b
    then interval_upper a else interval_upper b - 1 in
  let blo := if interval_lower a <? interval_lower b
    then interval_lower b else interval_lower a + 1 in
  if (interval_upper b <? interval_lower a) ||
     (ahi <? interval_lower a) || (interval_upper b <? blo)
  then None else Some (SignedInterval (interval_lower a) ahi,
                      SignedInterval blo (interval_upper b)).

Theorem guard_source_lt_is_calculated a b : guard_source_project_lt a b = guard_project_lt a b.
Proof.
  unfold guard_source_project_lt,guard_project_lt; cbn [interval_lower interval_upper].
  assert (Hhi : (if interval_upper a <? interval_upper b then interval_upper a else interval_upper b - 1) =
    Z.min (interval_upper a) (interval_upper b - 1)).
  { destruct (interval_upper a <? interval_upper b) eqn:H; [apply Z.ltb_lt in H|apply Z.ltb_ge in H]; lia. }
  assert (Hlo : (if interval_lower a <? interval_lower b then interval_lower b else interval_lower a + 1) =
    Z.max (interval_lower b) (interval_lower a + 1)).
  { destruct (interval_lower a <? interval_lower b) eqn:H; [apply Z.ltb_lt in H|apply Z.ltb_ge in H]; lia. }
  rewrite Hhi,Hlo.
  destruct (interval_lower a <=? Z.min (interval_upper a) (interval_upper b - 1)) eqn:Ha;
    destruct (Z.max (interval_lower b) (interval_lower a + 1) <=? interval_upper b) eqn:Hb;
    apply Z.leb_le in Ha || apply Z.leb_gt in Ha;
    apply Z.leb_le in Hb || apply Z.leb_gt in Hb.
  all: repeat match goal with
    | |- context [Z.ltb ?x ?y] => destruct (x <? y) eqn:?;
      match goal with H : (x <? y) = true |- _ => apply Z.ltb_lt in H
                     | H : (x <? y) = false |- _ => apply Z.ltb_ge in H end
    end; try reflexivity; exfalso; lia.
Qed.

Lemma guard_project_lt_contains a b x y : interval_gamma a x -> interval_gamma b y -> x < y ->
  exists aa bb, guard_project_lt a b = Some (aa,bb) /\ interval_gamma aa x /\ interval_gamma bb y.
Proof.
  intros [Hx Ha] [Hy Hb] Hlt.
  assert (Hhi : x <= Z.min (interval_upper a) (interval_upper b - 1)) by (apply Z.min_glb; lia).
  assert (Hlo : Z.max (interval_lower b) (interval_lower a + 1) <= y) by (apply Z.max_lub; lia).
  unfold guard_project_lt; cbn [interval_lower interval_upper].
  assert ((interval_lower a <=? Z.min (interval_upper a) (interval_upper b - 1)) = true)
    as H1 by (apply Z.leb_le; lia).
  assert ((Z.max (interval_lower b) (interval_lower a + 1) <=? interval_upper b) = true)
    as H2 by (apply Z.leb_le; lia).
  rewrite H1,H2. eexists; eexists; split; [reflexivity|].
  unfold interval_gamma; cbn [interval_lower interval_upper]; intuition lia.
Qed.

Theorem guard_project_signed_contains relation a b x y :
  interval_gamma a x -> interval_gamma b y -> machine_signed_holds relation x y ->
  exists aa bb, guard_project_signed relation a b = Some (aa,bb) /\
    interval_gamma aa x /\ interval_gamma bb y.
Proof.
  destruct relation; cbn [machine_signed_holds guard_project_signed].
  - apply guard_project_lt_contains.
  - intros Ha Hb Heq; subst y.
    destruct (guard_interval_meet_contains Ha Hb) as [result [Hresult Hgamma]].
    rewrite Hresult. exists result,result; auto.
  - intros Ha Hb Hgt.
    destruct (guard_project_lt_contains Hb Ha Hgt) as [bb [aa [Hresult [Hgb Hga]]]].
    rewrite Hresult; exists aa,bb; auto.
Qed.

Theorem guard_project_none_has_no_pair relation a b :
  guard_project_signed relation a b = None ->
  forall x y, interval_gamma a x -> interval_gamma b y -> ~ machine_signed_holds relation x y.
Proof.
  intros Hnone x y Ha Hb Hrelation.
  destruct (@guard_project_signed_contains relation _ _ _ _ Ha Hb Hrelation) as [aa [bb [Hsome _]]].
  congruence.
Qed.

(* Sparse maps denote conjunctions.  A missing key is unrestricted; explicit
   bottom is empty. This distinguishes forgetting from infeasibility. *)
Inductive guard_constraint := GuardAbsent | GuardEmpty | GuardInterval (bounds : signed_interval).
Definition guard_constraint_gamma constraint word : Prop := match constraint with
| GuardAbsent => True | GuardEmpty => False | GuardInterval a => interval_gamma a word end.
Definition guard_constraint_meet a b := match a,b with
| GuardEmpty,_ | _,GuardEmpty => GuardEmpty
| GuardAbsent,x | x,GuardAbsent => x
| GuardInterval x,GuardInterval y => match guard_interval_meet x y with
    Some common => GuardInterval common | None => GuardEmpty end end.
Definition guard_constraint_join a b := match a,b with
| GuardAbsent,_ | _,GuardAbsent => GuardAbsent
| GuardEmpty,x | x,GuardEmpty => x
| GuardInterval x,GuardInterval y => GuardInterval (interval_join x y) end.

Lemma guard_constraint_meet_contains a b x : guard_constraint_gamma a x -> guard_constraint_gamma b x ->
  guard_constraint_gamma (guard_constraint_meet a b) x.
Proof.
  destruct a,b; cbn [guard_constraint_gamma guard_constraint_meet]; try tauto.
  intros Ha Hb. destruct (guard_interval_meet_contains Ha Hb) as [result [Hresult Hgamma]].
  now rewrite Hresult.
Qed.
Lemma guard_constraint_join_left a b x : guard_constraint_gamma a x ->
  guard_constraint_gamma (guard_constraint_join a b) x.
Proof.
  destruct a,b; cbn [guard_constraint_gamma guard_constraint_join]; try tauto.
  apply interval_join_left.
Qed.
Lemma guard_constraint_join_right a b x : guard_constraint_gamma b x ->
  guard_constraint_gamma (guard_constraint_join a b) x.
Proof.
  destruct a,b; cbn [guard_constraint_gamma guard_constraint_join]; try tauto.
  apply interval_join_right.
Qed.

Definition guard_projection := nat -> guard_constraint.
Definition guard_projection_gamma (projection : guard_projection) (file : register_file Z) :=
  forall key, guard_constraint_gamma (projection key) (file key).
Definition guard_empty_projection : guard_projection := fun _ => GuardAbsent.
Definition guard_impossible_projection : guard_projection := fun _ => GuardEmpty.
Definition guard_projection_meet (a b : guard_projection) := fun key => guard_constraint_meet (a key) (b key).
Definition guard_projection_join (a b : guard_projection) := fun key => guard_constraint_join (a key) (b key).
Definition guard_register_projection name bounds : guard_projection :=
  fun key => if Nat.eqb key (register_key name) then GuardInterval bounds else GuardAbsent.
Definition guard_forget name (projection : guard_projection) :=
  fun key => if Nat.eqb key (register_key name) then GuardAbsent else projection key.

Lemma guard_empty_unrestricted file : guard_projection_gamma guard_empty_projection file.
Proof. intros key; exact I. Qed.
Lemma guard_register_projection_contains name bounds file :
  interval_gamma bounds (register_read file name) -> guard_projection_gamma (guard_register_projection name bounds) file.
Proof.
  intros H key; unfold guard_register_projection.
  destruct (Nat.eqb key (register_key name)) eqn:Heq; [apply Nat.eqb_eq in Heq; subst; exact H|exact I].
Qed.
Lemma guard_projection_meet_contains a b file : guard_projection_gamma a file -> guard_projection_gamma b file ->
  guard_projection_gamma (guard_projection_meet a b) file.
Proof. intros Ha Hb key; apply guard_constraint_meet_contains; auto. Qed.
Theorem guard_projection_join_contains a b file :
  guard_projection_gamma a file \/ guard_projection_gamma b file ->
  guard_projection_gamma (guard_projection_join a b) file.
Proof. intros [Ha|Hb] key; [apply guard_constraint_join_left|apply guard_constraint_join_right]; auto. Qed.
Theorem guard_forget_preserves name projection file : guard_projection_gamma projection file ->
  guard_projection_gamma (guard_forget name projection) file.
Proof. intros H key; unfold guard_forget; destruct (Nat.eqb key (register_key name)); [exact I|apply H]. Qed.
Theorem guard_forget_contains_write name projection file value : guard_projection_gamma projection file ->
  guard_projection_gamma (guard_forget name projection) (register_write file name value).
Proof.
  intros H key; unfold guard_forget,register_write.
  destruct (Nat.eqb key (register_key name)); [exact I|apply H].
Qed.

Definition guard_interval_member a x := (interval_lower a <=? x) && (x <=? interval_upper a).
Lemma guard_interval_member_true a x : interval_gamma a x -> guard_interval_member a x = true.
Proof. unfold interval_gamma, guard_interval_member; rewrite andb_true_iff,!Z.leb_le; tauto. Qed.
Definition guard_backward_register seed name restriction :=
  guard_projection_meet seed (guard_register_projection name restriction).
Definition guard_backward_constant seed constant restriction :=
  if guard_interval_member restriction (word_wrap constant) then seed else guard_impossible_projection.
Definition guard_backward_operand seed operand restriction := match operand with
| MachineRegister name => guard_backward_register seed name restriction
| MachineConstant constant => guard_backward_constant seed constant restriction end.
Definition guard_operand_value (file : register_file Z) operand := match operand with
| MachineRegister name => register_read file name | MachineConstant constant => word_wrap constant end.

Lemma guard_backward_operand_contains seed file operand restriction :
  guard_projection_gamma seed file -> interval_gamma restriction (guard_operand_value file operand) ->
  guard_projection_gamma (guard_backward_operand seed operand restriction) file.
Proof.
  destruct operand; cbn [guard_backward_operand guard_operand_value].
  - intros Hseed Hvalue; apply guard_projection_meet_contains; [exact Hseed|now apply guard_register_projection_contains].
  - intros Hseed Hvalue; unfold guard_backward_constant. now rewrite (guard_interval_member_true Hvalue).
Qed.

Definition guard_apply_pair seed lhs rhs aa bb := guard_projection_meet
  (guard_backward_register seed lhs aa) (guard_backward_operand seed rhs bb).
Theorem guard_backward_pair_contains seed file lhs rhs aa bb :
  guard_projection_gamma seed file -> interval_gamma aa (register_read file lhs) ->
  interval_gamma bb (guard_operand_value file rhs) -> guard_projection_gamma (guard_apply_pair seed lhs rhs aa bb) file.
Proof.
  intros Hseed Ha Hb; apply guard_projection_meet_contains.
  - apply guard_projection_meet_contains; [exact Hseed|now apply guard_register_projection_contains].
  - now apply guard_backward_operand_contains.
Qed.

Definition guard_same_register lhs rhs := match rhs with
| MachineRegister name => register_eqb lhs name | MachineConstant _ => false end.
Definition guard_compare_signed relation seed lhs rhs a b : option guard_projection :=
  if guard_same_register lhs rhs then
    match relation with
    | GuardEQ => option_map (fun pair => guard_apply_pair seed lhs rhs (fst pair) (snd pair))
        (guard_project_signed relation a b)
    | _ => None end
  else option_map (fun pair => guard_apply_pair seed lhs rhs (fst pair) (snd pair))
    (guard_project_signed relation a b).

Theorem guard_same_register_value lhs rhs file : guard_same_register lhs rhs = true ->
  register_read file lhs = guard_operand_value file rhs.
Proof.
  destruct rhs; cbn [guard_same_register guard_operand_value]; [|discriminate].
  intro H; apply register_eqb_spec in H; now apply register_alias_read.
Qed.

Theorem guard_calculated_compare_contains relation seed file lhs rhs a b :
  guard_projection_gamma seed file -> interval_gamma a (register_read file lhs) ->
  interval_gamma b (guard_operand_value file rhs) ->
  machine_signed_holds relation (register_read file lhs) (guard_operand_value file rhs) ->
  exists result, guard_compare_signed relation seed lhs rhs a b = Some result /\ guard_projection_gamma result file.
Proof.
  intros Hseed Ha Hb Hrelation.
  destruct (@guard_project_signed_contains relation _ _ _ _ Ha Hb Hrelation) as [aa [bb [Hproject [Haa Hbb]]]].
  unfold guard_compare_signed; destruct (guard_same_register lhs rhs) eqn:Hsame.
  - pose proof (@guard_same_register_value lhs rhs file Hsame) as Hequal.
    destruct relation; cbn [machine_signed_holds] in Hrelation; try lia.
    rewrite Hproject. eexists; split; [reflexivity|]. now apply guard_backward_pair_contains.
  - rewrite Hproject. eexists; split; [reflexivity|]. now apply guard_backward_pair_contains.
Qed.

Definition guard_comparison_register name := machine_numeric_register name && negb (register_eqb name R15).
Definition guard_comparison_admitted lhs rhs := guard_comparison_register lhs &&
  match rhs with MachineRegister name => guard_comparison_register name | MachineConstant _ => true end.
Definition guard_seed (file : register_file signed_interval) lhs rhs := guard_projection_meet
  (guard_register_projection lhs (register_read file lhs))
  (match rhs with MachineRegister name => guard_register_projection name (register_read file name)
                  | MachineConstant _ => guard_empty_projection end).
Definition guard_execute_signed relation file lhs rhs : option (option guard_projection) :=
  if guard_comparison_admitted lhs rhs then
    match machine_read_abstract None file lhs, machine_operand_abstract None file rhs with
    | Some a,Some b => Some (guard_compare_signed relation (guard_seed file lhs rhs) lhs rhs a b)
    | _,_ => None end
  else None.

Lemma guard_seed_contains abstract concrete lhs rhs : machine_registers_gamma abstract concrete ->
  guard_projection_gamma (guard_seed abstract lhs rhs) concrete.
Proof.
  intro Hgamma; apply guard_projection_meet_contains.
  - apply guard_register_projection_contains; apply Hgamma.
  - destruct rhs; [apply guard_register_projection_contains; apply Hgamma|apply guard_empty_unrestricted].
Qed.
Lemma guard_no_occurrence_read_plain file name word : machine_read_concrete None file name = Some word ->
  word = register_read file name.
Proof.
  unfold machine_read_concrete; destruct (register_eqb name CPSR); [discriminate|].
  destruct (register_eqb name R15); [discriminate|]. congruence.
Qed.
Lemma guard_operand_read_plain file operand word : machine_operand_concrete None file operand = Some word ->
  word = guard_operand_value file operand.
Proof. destruct operand; cbn [machine_operand_concrete guard_operand_value]; [apply guard_no_occurrence_read_plain|congruence]. Qed.

Theorem guard_execute_signed_contains relation abstract concrete lhs rhs result :
  machine_registers_gamma abstract concrete -> guard_execute_signed relation abstract lhs rhs = Some result ->
  machine_signed_holds relation (register_read concrete lhs) (guard_operand_value concrete rhs) ->
  exists projection, result = Some projection /\ guard_projection_gamma projection concrete.
Proof.
  intros Hgamma; unfold guard_execute_signed.
  destruct (guard_comparison_admitted lhs rhs); [|discriminate].
  destruct (machine_read_abstract None abstract lhs) as [a|] eqn:Ha; [|discriminate].
  destruct (machine_operand_abstract None abstract rhs) as [b|] eqn:Hb; [|discriminate].
  intros Hresult Hrelation; inversion Hresult; subst result.
  destruct (@machine_read_contains None abstract concrete lhs a Hgamma Ha) as [x [Hx [_ Hga]]].
  destruct (@machine_operand_contains None abstract concrete rhs b Hgamma Hb) as [y [Hy [_ Hgb]]].
  apply guard_no_occurrence_read_plain in Hx; apply guard_operand_read_plain in Hy; subst x y.
  eapply guard_calculated_compare_contains; eauto using guard_seed_contains.
Qed.
Theorem guard_execute_signed_infeasible relation abstract concrete lhs rhs :
  machine_registers_gamma abstract concrete -> guard_execute_signed relation abstract lhs rhs = Some None ->
  ~ machine_signed_holds relation (register_read concrete lhs) (guard_operand_value concrete rhs).
Proof.
  intros Hgamma Hcheck Hrelation.
  destruct (@guard_execute_signed_contains relation _ _ _ _ _ Hgamma Hcheck Hrelation) as [projection [Hfalse _]].
  discriminate.
Qed.

(* A possible relation may carry NO restrictions, e.g. after a write.  The
   option, not map emptiness, controls feasibility of branch disjunction. *)
Definition guard_optional_join (a b : option guard_projection) := match a,b with
| None,x | x,None => x | Some x,Some y => Some (guard_projection_join x y) end.
Definition guard_optional_gamma projection file := match projection with
| None => False | Some p => guard_projection_gamma p file end.
Lemma guard_optional_join_contains a b file : guard_optional_gamma a file \/ guard_optional_gamma b file ->
  guard_optional_gamma (guard_optional_join a b) file.
Proof.
  destruct a,b; cbn [guard_optional_gamma guard_optional_join]; try tauto.
  apply guard_projection_join_contains.
Qed.
Record machine_signed_control := MachineSignedControl {
  guard_less : option guard_projection;
  guard_equal : option guard_projection;
  guard_greater : option guard_projection
}.
Definition guard_component control relation := match relation with
| GuardLT => guard_less control | GuardEQ => guard_equal control | GuardGT => guard_greater control end.
Definition guard_compare_control seed lhs rhs a b := MachineSignedControl
  (guard_compare_signed GuardLT seed lhs rhs a b)
  (guard_compare_signed GuardEQ seed lhs rhs a b)
  (guard_compare_signed GuardGT seed lhs rhs a b).

Theorem guard_compare_control_contains relation seed file lhs rhs a b :
  guard_projection_gamma seed file -> interval_gamma a (register_read file lhs) ->
  interval_gamma b (guard_operand_value file rhs) ->
  machine_signed_holds relation (register_read file lhs) (guard_operand_value file rhs) ->
  guard_optional_gamma (guard_component (guard_compare_control seed lhs rhs a b) relation) file.
Proof.
  intros Hseed Ha Hb Hrelation.
  destruct (@guard_calculated_compare_contains relation _ _ _ _ _ _ Hseed Ha Hb Hrelation) as [result [Hresult Hgamma]].
  destruct relation; cbn [guard_compare_control guard_component guard_less guard_equal guard_greater];
    rewrite Hresult; exact Hgamma.
Qed.

Inductive machine_signed_predicate := PredicateEQ | PredicateNE | PredicateLT | PredicateGE | PredicateGT | PredicateLE.
Definition guard_predicate_relation predicate relation := match predicate,relation with
| PredicateEQ,GuardEQ | PredicateNE,GuardLT | PredicateNE,GuardGT
| PredicateLT,GuardLT | PredicateGE,GuardEQ | PredicateGE,GuardGT
| PredicateGT,GuardGT | PredicateLE,GuardLT | PredicateLE,GuardEQ => true
| _,_ => false end.
Definition guard_predicate_complement predicate := match predicate with
| PredicateEQ => PredicateNE | PredicateNE => PredicateEQ
| PredicateLT => PredicateGE | PredicateGE => PredicateLT
| PredicateGT => PredicateLE | PredicateLE => PredicateGT end.
Definition guard_predicate_holds predicate x y : Prop := match predicate with
| PredicateEQ => x = y | PredicateNE => x <> y | PredicateLT => x < y
| PredicateGE => y <= x | PredicateGT => y < x | PredicateLE => x <= y end.
Theorem guard_predicate_relation_exact predicate relation x y : machine_signed_holds relation x y ->
  (guard_predicate_relation predicate relation = true <-> guard_predicate_holds predicate x y).
Proof.
  destruct predicate,relation; cbn [machine_signed_holds guard_predicate_relation guard_predicate_holds];
    intros H; split; intros; try discriminate; auto; lia.
Qed.
Definition guard_select predicate control :=
  guard_optional_join
    (if guard_predicate_relation predicate GuardLT then guard_less control else None)
    (guard_optional_join
      (if guard_predicate_relation predicate GuardEQ then guard_equal control else None)
      (if guard_predicate_relation predicate GuardGT then guard_greater control else None)).

Theorem guard_selected_component_contains predicate control relation file :
  guard_predicate_relation predicate relation = true ->
  guard_optional_gamma (guard_component control relation) file ->
  guard_optional_gamma (guard_select predicate control) file.
Proof.
  destruct relation; unfold guard_select; intro Hselected; rewrite Hselected; intro Hgamma.
  - apply guard_optional_join_contains; auto.
  - apply guard_optional_join_contains; right. apply guard_optional_join_contains; auto.
  - apply guard_optional_join_contains; right. apply guard_optional_join_contains; auto.
Qed.
Theorem guard_complement_partition predicate relation :
  guard_predicate_relation (guard_predicate_complement predicate) relation =
    negb (guard_predicate_relation predicate relation).
Proof. destruct predicate,relation; reflexivity. Qed.
Theorem guard_complementary_routes_cover predicate control relation file :
  guard_optional_gamma (guard_component control relation) file ->
  guard_optional_gamma (guard_select predicate control) file \/
  guard_optional_gamma (guard_select (guard_predicate_complement predicate) control) file.
Proof.
  intro Hgamma; destruct (guard_predicate_relation predicate relation) eqn:Hselected.
  - left; eapply guard_selected_component_contains; eauto.
  - right; eapply guard_selected_component_contains; [rewrite guard_complement_partition,Hselected; reflexivity|exact Hgamma].
Qed.
Theorem guard_initialized_compare_has_relation seed file lhs rhs a b :
  guard_projection_gamma seed file -> interval_gamma a (register_read file lhs) ->
  interval_gamma b (guard_operand_value file rhs) ->
  exists relation, machine_signed_holds relation (register_read file lhs) (guard_operand_value file rhs) /\
    guard_optional_gamma (guard_component (guard_compare_control seed lhs rhs a b) relation) file.
Proof.
  intros Hseed Ha Hb.
  destruct (Z.lt_trichotomy (register_read file lhs) (guard_operand_value file rhs)) as [Hlt|[Heq|Hgt]].
  - exists GuardLT; split; [exact Hlt|eapply guard_compare_control_contains; eauto].
  - exists GuardEQ; split; [exact Heq|eapply guard_compare_control_contains; eauto].
  - exists GuardGT; split; [exact Hgt|eapply guard_compare_control_contains; eauto].
Qed.

Print Assumptions guard_project_signed_contains.
Print Assumptions guard_calculated_compare_contains.
Print Assumptions guard_complementary_routes_cover.
