(* SPDX-License-Identifier: BSD-3-Clause
   One-pass diagnostic accounting. Count attempted rows, reference slots,
   immutable-table queries and domain-operation calls. The cost of each
   domain operation and array construction is separate, not assumed constant. *)
From Stdlib Require Import List Bool Arith Lia.
From WcetProof Require Import Invariant InvariantResult InvariantArray.
Import ListNotations.
Record invariant_local_work := InvariantLocalWork {
 local_rows:nat; local_references:nat; local_lookups:nat;
 local_initializations:nat; local_admissions:nat; local_transfers:nat; local_inclusions:nat
}.
Definition local_work_zero:=InvariantLocalWork 0 0 0 0 0 0 0.
Definition local_work_add a b:=InvariantLocalWork
 (local_rows a+local_rows b)(local_references a+local_references b)(local_lookups a+local_lookups b)
 (local_initializations a+local_initializations b)(local_admissions a+local_admissions b)
 (local_transfers a+local_transfers b)(local_inclusions a+local_inclusions b).
Definition local_work_units work:=local_rows work+local_references work+local_lookups work+
 local_initializations work+local_admissions work+local_transfers work+local_inclusions work.
Lemma local_work_units_add a b : local_work_units(local_work_add a b)=local_work_units a+local_work_units b.
Proof. unfold local_work_units,local_work_add;cbn;lia. Qed.
Fixpoint coverage_detailed {A} (included:A->A->bool)(e:invariant_evidence A) outputs refs
 : bool*invariant_local_work :=
 match outputs,refs with
 |[],[]=>(true,local_work_zero)
 |None::os,None::rs=>let '(valid,work):=coverage_detailed included e os rs in
 (valid,local_work_add(InvariantLocalWork 0 1 0 0 0 0 0)work)
 |Some output::os,Some reference::rs=>match bounded_annotation e reference with
 |None=>(false,InvariantLocalWork 0 1 1 0 0 0 0)
 |Some upper=>let head:=included output upper in
 let '(valid,work):=coverage_detailed included e os rs in
 (head && valid,local_work_add(InvariantLocalWork 0 1 1 0 0 0 1)work) end
 |_::_,_::_=>(false,InvariantLocalWork 0 1 0 0 0 0 0)
 |_,_=>(false,local_work_zero) end.
Theorem coverage_detailed_refines A included (e:invariant_evidence A) outputs refs :
 fst(coverage_detailed included e outputs refs)=check_coverage included e outputs refs.
Proof.
 revert refs;induction outputs as[|[output|]os IH];intros[|[reference|]rs];cbn;try reflexivity.
 - destruct(bounded_annotation e reference);[|reflexivity].
   destruct(coverage_detailed included e os rs)as[valid work]eqn:E.
   specialize(IH rs);rewrite E in IH;cbn in IH;now rewrite IH.
 - destruct(coverage_detailed included e os rs)as[valid work]eqn:E.
   specialize(IH rs);rewrite E in IH;exact IH.
Qed.
Theorem coverage_detailed_bound A included (e:invariant_evidence A) outputs refs :
 local_work_units(snd(coverage_detailed included e outputs refs))<=3*List.length refs.
Proof.
 revert refs;induction outputs as[|[output|]os IH];intros[|[reference|]rs];
 cbn [coverage_detailed List.length snd];try(unfold local_work_units,local_work_zero;cbn;lia).
 - destruct(bounded_annotation e reference);[|unfold local_work_units;cbn;lia].
   destruct(coverage_detailed included e os rs)as[valid work]eqn:E.
   specialize(IH rs);rewrite E in IH;cbn [snd] in IH.
   cbn [snd];rewrite local_work_units_add;unfold local_work_units at 1;cbn;lia.
 - destruct(coverage_detailed included e os rs)as[valid work]eqn:E.
   specialize(IH rs);rewrite E in IH;cbn [snd] in IH.
   cbn [snd];rewrite local_work_units_add;unfold local_work_units at 1;cbn;lia.
Qed.
Definition annotation_detailed {P A}(ops:invariant_interface P A)p e i
 : invariant_result*invariant_local_work :=
 match bounded_annotation e i,coverage_at e i with
 |Some a,Some refs=>if annotation_admitted ops a then
 match derived_successors ops p a with
 |None=>(InvariantUnsupported,InvariantLocalWork 1 0 2 0 1 1 0)
 |Some outputs=>let '(valid,work):=coverage_detailed(annotation_included ops)e outputs refs in
 (if valid then InvariantValid else InvariantInvalid,
 local_work_add(InvariantLocalWork 1 0 2 0 1 1 0)work) end
 else(InvariantInvalid,InvariantLocalWork 1 0 2 0 1 0 0)
 |_,_=>(InvariantInvalid,InvariantLocalWork 1 0 2 0 0 0 0) end.
Theorem annotation_detailed_refines P A (ops:invariant_interface P A)p e i :
 fst(annotation_detailed ops p e i)=check_annotation_result ops p e i.
Proof.
 unfold annotation_detailed,check_annotation_result.
 destruct(bounded_annotation e i), (coverage_at e i);try reflexivity.
 destruct(annotation_admitted ops a);[|reflexivity].
 destruct(derived_successors ops p a);[|reflexivity].
 destruct(coverage_detailed(annotation_included ops)e l0 l)as[valid work]eqn:E.
 pose proof(coverage_detailed_refines A (annotation_included ops)e l0 l)as H;rewrite E in H;cbn in H.
 now rewrite <-H.
Qed.
Theorem annotation_detailed_bound P A (ops:invariant_interface P A)p e i :
 local_work_units(snd(annotation_detailed ops p e i))<=5+3*annotation_coverage_slots e i.
Proof.
 unfold annotation_detailed,annotation_coverage_slots.
 destruct(bounded_annotation e i), (coverage_at e i);try(unfold local_work_units;cbn;lia).
 destruct(annotation_admitted ops a);[|unfold local_work_units;cbn;lia].
 destruct(derived_successors ops p a);[|unfold local_work_units;cbn;lia].
 destruct(coverage_detailed(annotation_included ops)e l0 l)as[valid work]eqn:E.
 pose proof(coverage_detailed_bound A (annotation_included ops)e l0 l)as H;rewrite E in H;cbn [snd] in H.
 cbn [snd];rewrite local_work_units_add;unfold local_work_units at 1;cbn;lia.
Qed.
Fixpoint rows_detailed {P A}(ops:invariant_interface P A)p e start count
 : invariant_result*invariant_local_work :=
 match count with
 |O=>(InvariantValid,local_work_zero)
 |S remaining=>let '(result,work):=annotation_detailed ops p e start in
 match result with
 |InvariantValid=>let '(tail,tail_work):=rows_detailed ops p e (S start) remaining in
 (tail,local_work_add work tail_work)
 |other=>(other,work)end end.
Theorem rows_detailed_refines P A (ops:invariant_interface P A)p e start count :
 fst(rows_detailed ops p e start count)=check_rows_result ops p e(seq start count).
Proof.
 revert start;induction count;intro start;[reflexivity|].
 cbn [rows_detailed seq check_rows_result].
 destruct(annotation_detailed ops p e start)as[result work]eqn:E.
 pose proof(annotation_detailed_refines P A ops p e start)as H;rewrite E in H;cbn in H;rewrite <-H.
 destruct result;try reflexivity.
 destruct(rows_detailed ops p e (S start)count)as[tail tw]eqn:Et.
 specialize(IHcount(S start));rewrite Et in IHcount;exact IHcount.
Qed.
Theorem rows_detailed_bound P A (ops:invariant_interface P A)p e start count :
 local_work_units(snd(rows_detailed ops p e start count))<=
 5*count+3*coverage_slots_for e(seq start count).
Proof.
 revert start;induction count;intro start;[unfold local_work_units,local_work_zero;cbn;lia|].
 cbn [rows_detailed].
 destruct(annotation_detailed ops p e start)as[result work]eqn:E.
 pose proof(annotation_detailed_bound P A ops p e start)as H;rewrite E in H;cbn [snd] in H.
 specialize(IHcount(S start));destruct result;cbn [snd].
 - destruct(rows_detailed ops p e (S start)count)as[tail tw]eqn:Et.
   cbn [snd] in IHcount.
   cbn [snd];rewrite local_work_units_add.
   unfold coverage_slots_for in *;cbn [seq map fold_right];lia.
 - unfold coverage_slots_for in *;cbn [seq map fold_right];lia.
 - unfold coverage_slots_for in *;cbn [seq map fold_right];lia.
Qed.
Definition invariant_detailed {P A}(ops:invariant_interface P A)p e
 : invariant_result*invariant_local_work :=
 match bounded_annotation e(entry_reference e)with
 |None=>(InvariantInvalid,InvariantLocalWork 0 0 1 0 0 0 0)
 |Some entry=>let initial:=initial_annotation ops p in
 if annotation_included ops initial entry then
 let '(result,work):=rows_detailed ops p e 0(annotation_count e) in
 (result,local_work_add(InvariantLocalWork 0 0 1 1 0 0 1)work)
 else(InvariantInvalid,InvariantLocalWork 0 0 1 1 0 0 1)end.
Theorem invariant_detailed_refines P A (ops:invariant_interface P A)p e :
 fst(invariant_detailed ops p e)=check_invariant_result ops p e.
Proof.
 unfold invariant_detailed,check_invariant_result.
 destruct(bounded_annotation e(entry_reference e));[|reflexivity].
 destruct(annotation_included ops(initial_annotation ops p)a);[|reflexivity].
 destruct(rows_detailed ops p e 0(annotation_count e))as[result work]eqn:E.
 pose proof(rows_detailed_refines P A ops p e 0(annotation_count e))as H;rewrite E in H;exact H.
Qed.
Theorem invariant_detailed_bound P A (ops:invariant_interface P A)p e :
 local_work_units(snd(invariant_detailed ops p e))<=
 3+5*annotation_count e+3*coverage_slots_for e(seq 0(annotation_count e)).
Proof.
 unfold invariant_detailed;destruct(bounded_annotation e(entry_reference e));
 [|unfold local_work_units;cbn;lia].
 destruct(annotation_included ops(initial_annotation ops p)a);[|unfold local_work_units;cbn;lia].
 destruct(rows_detailed ops p e 0(annotation_count e))as[result work]eqn:E.
 pose proof(rows_detailed_bound P A ops p e 0(annotation_count e))as H;rewrite E in H;cbn [snd] in H.
 cbn [snd];rewrite local_work_units_add;unfold local_work_units at 1;cbn;lia.
Qed.

(* Preserve the existing public attempted-row statistic while exposing the
   additional counters. No domain operation is treated as unit-cost internally. *)
From WcetProof Require Import InvariantResultWork.
Lemma coverage_detailed_rows A included (e:invariant_evidence A) outputs refs :
 local_rows (snd (coverage_detailed included e outputs refs)) = 0.
Proof.
 revert refs; induction outputs as [|[output|]os IH]; intros [|[reference|]rs]; cbn; try reflexivity.
 - destruct (bounded_annotation e reference); [|reflexivity].
   destruct (coverage_detailed included e os rs) as [valid work] eqn:E.
   specialize (IH rs); rewrite E in IH; exact IH.
 - destruct (coverage_detailed included e os rs) as [valid work] eqn:E.
   specialize (IH rs); rewrite E in IH; exact IH.
Qed.
Lemma annotation_detailed_rows P A (ops:invariant_interface P A) p e i :
 local_rows (snd (annotation_detailed ops p e i)) = 1.
Proof.
 unfold annotation_detailed.
 destruct (bounded_annotation e i), (coverage_at e i); try reflexivity.
 destruct (annotation_admitted ops a); [|reflexivity].
 destruct (derived_successors ops p a); [|reflexivity].
 pose proof (coverage_detailed_rows A (annotation_included ops) e l0 l) as H.
 destruct (coverage_detailed (annotation_included ops) e l0 l) as [valid work];
 cbn [snd local_rows local_work_add] in *; now rewrite H.
Qed.
Lemma rows_detailed_row_count P A (ops:invariant_interface P A) p e count start :
 local_rows (snd (rows_detailed ops p e start count)) =
 snd (check_rows_result_work ops p e (seq start count)).
Proof.
 revert start; induction count; intro start; [reflexivity|].
 cbn [rows_detailed seq check_rows_result_work].
 pose proof (annotation_detailed_refines P A ops p e start) as R.
 pose proof (annotation_detailed_rows P A ops p e start) as H.
 destruct (annotation_detailed ops p e start) as [result work] eqn:E.
 cbn [fst snd] in R,H; rewrite <-R.
 destruct result; cbn [snd]; try exact H.
 specialize (IHcount (S start)).
 destruct (rows_detailed ops p e (S start) count) as [result tail] eqn:T.
 cbn [snd local_rows local_work_add] in *; rewrite H,IHcount; reflexivity.
Qed.
Theorem invariant_detailed_row_count P A (ops:invariant_interface P A) p e :
 local_rows (snd (invariant_detailed ops p e)) = snd (check_invariant_result_work ops p e).
Proof.
 unfold invariant_detailed,check_invariant_result_work.
 destruct (bounded_annotation e (entry_reference e)); [|reflexivity].
 destruct (annotation_included ops (initial_annotation ops p) a); [|reflexivity].
 pose proof (rows_detailed_row_count P A ops p e (annotation_count e) 0) as H.
 destruct (rows_detailed ops p e 0 (annotation_count e)) as [result work]; exact H.
Qed.
Print Assumptions invariant_detailed_refines.
Print Assumptions invariant_detailed_bound.
Print Assumptions invariant_detailed_row_count.

Definition invariant_array_detailed {P A} (ops:invariant_interface P A) p arrays :=
 if invariant_array_shape_ok arrays then invariant_detailed ops p (invariant_array_evidence arrays)
 else (InvariantInvalid,local_work_zero).
Theorem invariant_array_detailed_refines P A (ops:invariant_interface P A) p arrays :
 fst (invariant_array_detailed ops p arrays) = check_invariant_array_result ops p arrays.
Proof.
 unfold invariant_array_detailed,check_invariant_array_result.
 destruct (invariant_array_shape_ok arrays); [apply invariant_detailed_refines|reflexivity].
Qed.
Theorem invariant_array_detailed_bound P A (ops:invariant_interface P A) p arrays :
 local_work_units (snd (invariant_array_detailed ops p arrays)) <=
 3 + 5 * annotation_count (invariant_array_evidence arrays) +
 3 * coverage_slots_for (invariant_array_evidence arrays)
   (seq 0 (annotation_count (invariant_array_evidence arrays))).
Proof.
 unfold invariant_array_detailed; destruct (invariant_array_shape_ok arrays);
 [apply invariant_detailed_bound|apply Nat.le_0_l].
Qed.
Print Assumptions invariant_array_detailed_refines.
Print Assumptions invariant_array_detailed_bound.
