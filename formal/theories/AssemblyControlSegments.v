(* SPDX-License-Identifier: BSD-3-Clause
   Review boundary: register/immediate specialization of thesis 6.6.4.2.
   This record packages interval environments, not a new numerical domain.
   It does not model the thesis's control word or stabilization bookkeeping. *)
From Stdlib Require Import List ZArith Bool Lia.
From WcetProof Require Import RegisterIdentity Word32 AssemblyValueSemantics AssemblyValues
  AssemblyBackward AssemblyOrderSemantics AssemblyOrderValues.
Import ListNotations.
Open Scope Z_scope.
Record comparison_segments := ComparisonSegments {
  comparison_less : option value_state;
  comparison_equal : option value_state;
  comparison_greater : option value_state
}.
Definition calculate_comparison_segments a r k := ComparisonSegments
  (backward_condition_segment a r BackwardLT k)
  (backward_condition_segment a r BackwardEQ k)
  (backward_condition_segment a r BackwardGT k).
Definition segment_list (a : option value_state) := match a with Some b => [b] | None => [] end.
Definition segment_union_gamma xs s := exists a, In a xs /\ value_gamma a s.
Lemma segment_list_gamma a s : segment_union_gamma (segment_list a) s <-> backward_value_gamma a s.
Proof.
  destruct a as [a|]; cbn; unfold segment_union_gamma; cbn.
  - split; [intros [b [[<-|[]] H]]; exact H|intro H; exists a; auto].
  - split; [intros [a [[] H]]|contradiction].
Qed.
Lemma segment_append_gamma xs ys s :
  segment_union_gamma (xs++ys) s <-> segment_union_gamma xs s \/ segment_union_gamma ys s.
Proof.
  unfold segment_union_gamma; split.
  - intros [a [Ha Hg]]; apply in_app_or in Ha; destruct Ha; [left|right]; exists a; auto.
  - intros [[a [Ha Hg]]|[a [Ha Hg]]]; exists a; split; auto; apply in_or_app; auto.
Qed.
Inductive signed_segment_guard := SegmentLT | SegmentEQ | SegmentGT | SegmentLE | SegmentGE | SegmentNE.
Definition segment_guard_holds guard x k := match guard with
  | SegmentLT => x<k | SegmentEQ => x=k | SegmentGT => k<x
  | SegmentLE => x<=k | SegmentGE => k<=x | SegmentNE => x<>k end.
Definition select_comparison_segments guard c := match guard with
  | SegmentLT => segment_list (comparison_less c)
  | SegmentEQ => segment_list (comparison_equal c)
  | SegmentGT => segment_list (comparison_greater c)
  | SegmentLE => segment_list (comparison_less c)++segment_list (comparison_equal c)
  | SegmentGE => segment_list (comparison_equal c)++segment_list (comparison_greater c)
  | SegmentNE => segment_list (comparison_less c)++segment_list (comparison_greater c) end.
Theorem selected_comparison_exact a r k guard s : loop_regular r=true ->
  (segment_union_gamma (select_comparison_segments guard (calculate_comparison_segments a r k)) s <->
   value_gamma a s /\ segment_guard_holds guard (register_read (loop_registers s) r) k).
Proof.
  intro Hreg; destruct guard; unfold select_comparison_segments,calculate_comparison_segments;
    cbn -[backward_condition_segment segment_list];
    rewrite ?segment_append_gamma, !segment_list_gamma, !backward_condition_exact by exact Hreg;
    unfold backward_condition_holds,segment_guard_holds;
    destruct (Z.lt_trichotomy (register_read (loop_registers s) r) k) as [Hlt|[Heq|Hgt]]; intuition lia.
Qed.
Definition segment_guard_complement guard := match guard with
  | SegmentLT => SegmentGE | SegmentEQ => SegmentNE | SegmentGT => SegmentLE
  | SegmentLE => SegmentGT | SegmentGE => SegmentLT | SegmentNE => SegmentEQ end.
Theorem selected_comparison_complement a r k guard s : loop_regular r=true ->
  (segment_union_gamma (select_comparison_segments (segment_guard_complement guard)
    (calculate_comparison_segments a r k)) s <->
   value_gamma a s /\ ~segment_guard_holds guard (register_read (loop_registers s) r) k).
Proof.
  intro Hreg; rewrite selected_comparison_exact by exact Hreg.
  destruct guard; unfold segment_guard_complement,segment_guard_holds; intuition lia.
Qed.
(* Publish the saved environments after CMP, preserving their zero labels. *)
Definition publish_segment z segment := map
  (fun a => ValueState (value_pc a+4) (value_registers a) z) (segment_list segment).
Definition publish_comparison c := publish_segment true (comparison_equal c) ++
  publish_segment false (comparison_less c) ++ publish_segment false (comparison_greater c).
Lemma publish_calculated_case a r k cond z :
  publish_segment z (backward_condition_segment a r cond k)=backward_comparison_case a r cond k z.
Proof.
  unfold publish_segment,segment_list,backward_comparison_case;
    destruct (backward_condition_segment a r cond k); reflexivity.
Qed.
Theorem comparison_record_to_executable a r k :
  backward_compare_immediate a r k =
  if loop_regular r then Some (publish_comparison (calculate_comparison_segments a r k)) else None.
Proof.
  unfold publish_comparison,calculate_comparison_segments;
    cbn -[backward_condition_segment publish_segment].
  rewrite !publish_calculated_case; reflexivity.
Qed.
(* This equality connects the saved-segment record directly to the current
   collecting CMP transformer, including its exact unsigned sign partition.
   The immediate is normalized as a Word32 operand, not as unbounded arithmetic. *)
Theorem comparison_record_to_order_successors a r immediate :
  order_successors (fun _ => Some (OrderBase (LoopCompareImmediate r immediate))) a =
  if loop_regular r then Some
    (order_base_outputs (LoopCompareImmediate r immediate) a
      (publish_comparison (calculate_comparison_segments (order_value_core a) r (word_wrap immediate))))
  else None.
Proof.
  unfold order_successors,backward_instruction_successors.
  rewrite comparison_record_to_executable.
  destruct (loop_regular r); reflexivity.
Qed.
(* Saved segments are evolved through intervening instructions, not reapplied
   as constraints on overwritten registers. The representation conversion
   commutes with any pointwise successor operation, including writes. *)
Definition advance_segment_collection (transfer : value_state -> list value_state) xs := flat_map transfer xs.
Theorem comparison_advance_distribution transfer c :
  advance_segment_collection transfer (publish_comparison c) =
  advance_segment_collection transfer (publish_segment true (comparison_equal c)) ++
  advance_segment_collection transfer (publish_segment false (comparison_less c)) ++
  advance_segment_collection transfer (publish_segment false (comparison_greater c)).
Proof. unfold advance_segment_collection,publish_comparison; now rewrite !flat_map_app. Qed.
