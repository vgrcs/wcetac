(* SPDX-License-Identifier: BSD-3-Clause
   Parameterized operation costs for the actual detailed invariant checker.
   Prices bound individual structural, lookup and domain invocations; this
   theorem does not assert that domain implementations have constant cost. *)
From Stdlib Require Import List Arith Lia.
From WcetProof Require Import Invariant InvariantResult InvariantDetailedWork.
Definition invariant_weighted_cost (prices work:invariant_local_work) :=
 local_rows prices*local_rows work+local_references prices*local_references work+
 local_lookups prices*local_lookups work+local_initializations prices*local_initializations work+
 local_admissions prices*local_admissions work+local_transfers prices*local_transfers work+
 local_inclusions prices*local_inclusions work.
Definition invariant_reference_price prices :=local_references prices+local_lookups prices+local_inclusions prices.
Definition invariant_row_price prices :=local_rows prices+2*local_lookups prices+local_admissions prices+local_transfers prices.
Definition invariant_initial_price prices :=local_lookups prices+local_initializations prices+local_inclusions prices.
Lemma invariant_weighted_add prices a b :
 invariant_weighted_cost prices(local_work_add a b)=
 invariant_weighted_cost prices a+invariant_weighted_cost prices b.
Proof. unfold invariant_weighted_cost,local_work_add;cbn -[invariant_weighted_cost];unfold invariant_reference_price,invariant_row_price,invariant_initial_price in *;nia. Qed.
Theorem coverage_weighted_bound prices A included (e:invariant_evidence A) outputs refs :
 invariant_weighted_cost prices(snd(coverage_detailed included e outputs refs))<=invariant_reference_price prices*List.length refs.
Proof.
 unfold invariant_reference_price,invariant_row_price,invariant_initial_price in *.
 revert refs;induction outputs as[|[output|]os IH];intros[|[reference|]rs];
 cbn [coverage_detailed List.length snd];try(unfold invariant_weighted_cost,invariant_reference_price,invariant_row_price,invariant_initial_price,local_work_zero;cbn -[invariant_weighted_cost];unfold invariant_reference_price,invariant_row_price,invariant_initial_price in *;nia).
 - destruct(bounded_annotation e reference);[|unfold invariant_weighted_cost,invariant_reference_price,invariant_row_price,invariant_initial_price;cbn -[invariant_weighted_cost];unfold invariant_reference_price,invariant_row_price,invariant_initial_price in *;nia].
   destruct(coverage_detailed included e os rs)as[valid work]eqn:E.
   specialize(IH rs);rewrite E in IH;cbn [snd] in IH.
   cbn [snd];rewrite invariant_weighted_add;unfold invariant_weighted_cost at 1;cbn -[invariant_weighted_cost];unfold invariant_reference_price,invariant_row_price,invariant_initial_price in *;nia.
 - destruct(coverage_detailed included e os rs)as[valid work]eqn:E.
   specialize(IH rs);rewrite E in IH;cbn [snd] in IH.
   cbn [snd];rewrite invariant_weighted_add;unfold invariant_weighted_cost at 1;cbn -[invariant_weighted_cost];unfold invariant_reference_price,invariant_row_price,invariant_initial_price in *;nia.
Qed.
Theorem annotation_weighted_bound prices P A (ops:invariant_interface P A)p e i :
 invariant_weighted_cost prices(snd(annotation_detailed ops p e i))<=invariant_row_price prices+invariant_reference_price prices*annotation_coverage_slots e i.
Proof.
 unfold invariant_reference_price,invariant_row_price,invariant_initial_price in *.
 unfold annotation_detailed,annotation_coverage_slots.
 destruct(bounded_annotation e i), (coverage_at e i);try(unfold invariant_weighted_cost,invariant_reference_price,invariant_row_price,invariant_initial_price;cbn -[invariant_weighted_cost];unfold invariant_reference_price,invariant_row_price,invariant_initial_price in *;nia).
 destruct(annotation_admitted ops a);[|unfold invariant_weighted_cost,invariant_reference_price,invariant_row_price,invariant_initial_price;cbn -[invariant_weighted_cost];unfold invariant_reference_price,invariant_row_price,invariant_initial_price in *;nia].
 destruct(derived_successors ops p a);[|unfold invariant_weighted_cost,invariant_reference_price,invariant_row_price,invariant_initial_price;cbn -[invariant_weighted_cost];unfold invariant_reference_price,invariant_row_price,invariant_initial_price in *;nia].
 destruct(coverage_detailed(annotation_included ops)e l0 l)as[valid work]eqn:E.
 pose proof(coverage_weighted_bound prices A (annotation_included ops)e l0 l)as H;rewrite E in H;cbn [snd] in H.
 cbn [snd];rewrite invariant_weighted_add;unfold invariant_weighted_cost at 1;cbn -[invariant_weighted_cost];unfold invariant_reference_price,invariant_row_price,invariant_initial_price in *;nia.
Qed.
Theorem rows_weighted_bound prices P A (ops:invariant_interface P A)p e start count :
 invariant_weighted_cost prices(snd(rows_detailed ops p e start count))<=
 invariant_row_price prices*count+invariant_reference_price prices*coverage_slots_for e(seq start count).
Proof.
 unfold invariant_reference_price,invariant_row_price,invariant_initial_price in *.
 revert start;induction count;intro start;[unfold invariant_weighted_cost,invariant_reference_price,invariant_row_price,invariant_initial_price,local_work_zero;cbn -[invariant_weighted_cost];unfold invariant_reference_price,invariant_row_price,invariant_initial_price in *;nia|].
 cbn [rows_detailed].
 destruct(annotation_detailed ops p e start)as[result work]eqn:E.
 pose proof(annotation_weighted_bound prices P A ops p e start)as H;rewrite E in H;cbn [snd] in H.
 specialize(IHcount(S start));destruct result;cbn [snd].
 - destruct(rows_detailed ops p e (S start)count)as[tail tw]eqn:Et.
   cbn [snd] in IHcount.
   cbn [snd];rewrite invariant_weighted_add.
   unfold coverage_slots_for in *;cbn [seq map fold_right];unfold invariant_reference_price,invariant_row_price,invariant_initial_price in *;nia.
 - unfold coverage_slots_for in *;cbn [seq map fold_right];unfold invariant_reference_price,invariant_row_price,invariant_initial_price in *;nia.
 - unfold coverage_slots_for in *;cbn [seq map fold_right];unfold invariant_reference_price,invariant_row_price,invariant_initial_price in *;nia.
Qed.
Theorem invariant_weighted_bound prices P A (ops:invariant_interface P A)p e :
 invariant_weighted_cost prices(snd(invariant_detailed ops p e))<=
 invariant_initial_price prices+invariant_row_price prices*annotation_count e+invariant_reference_price prices*coverage_slots_for e(seq 0(annotation_count e)).
Proof.
 unfold invariant_reference_price,invariant_row_price,invariant_initial_price in *.
 unfold invariant_detailed;destruct(bounded_annotation e(entry_reference e));
 [|unfold invariant_weighted_cost,invariant_reference_price,invariant_row_price,invariant_initial_price;cbn -[invariant_weighted_cost];unfold invariant_reference_price,invariant_row_price,invariant_initial_price in *;nia].
 destruct(annotation_included ops(initial_annotation ops p)a);[|unfold invariant_weighted_cost,invariant_reference_price,invariant_row_price,invariant_initial_price;cbn -[invariant_weighted_cost];unfold invariant_reference_price,invariant_row_price,invariant_initial_price in *;nia].
 destruct(rows_detailed ops p e 0(annotation_count e))as[result work]eqn:E.
 pose proof(rows_weighted_bound prices P A ops p e 0(annotation_count e))as H;rewrite E in H;cbn [snd] in H.
 cbn [snd];rewrite invariant_weighted_add;unfold invariant_weighted_cost at 1;cbn -[invariant_weighted_cost];unfold invariant_reference_price,invariant_row_price,invariant_initial_price in *;nia.
Qed.
Print Assumptions invariant_weighted_bound.
Definition invariant_unit_prices :=InvariantLocalWork 1 1 1 1 1 1 1.
Theorem invariant_unit_prices_reference work :
 invariant_weighted_cost invariant_unit_prices work=local_work_units work.
Proof. unfold invariant_weighted_cost,invariant_unit_prices,local_work_units;cbn;lia. Qed.
Theorem invariant_unit_budget_reference A (evidence:invariant_evidence A) :
 @invariant_initial_price invariant_unit_prices+
 invariant_row_price invariant_unit_prices*annotation_count evidence+
 invariant_reference_price invariant_unit_prices*coverage_slots_for evidence(seq 0(annotation_count evidence))=
 3+5*annotation_count evidence+3*coverage_slots_for evidence(seq 0(annotation_count evidence)).
Proof. reflexivity. Qed.
