(* SPDX-License-Identifier: BSD-3-Clause
   Calculation prices are additional domain-operation costs, not execution-time
   charges. The measured traversal retains both existing counters and stops at
   the same failed row. Prices do not influence certificate acceptance. *)
From Stdlib Require Import List Arith Lia Bool.
From WcetProof Require Import CountQueryWork.
Local Open Scope nat_scope.

Definition count_query_result := ((bool * nat) * nat)%type.
Definition count_calculation_result := (count_query_result * nat)%type.

Fixpoint count_calculation_list {A}
    (check : A -> count_calculation_result) (rows : list A)
    : count_calculation_result :=
  match rows with
  | nil => (((true,1),0),0)
  | row::rest =>
      let checked := check row in
      if fst(fst(fst checked)) then
        let tail := count_calculation_list check rest in
        (((fst(fst(fst tail)), S(snd(fst(fst checked))+snd(fst(fst tail)))),
          snd(fst checked)+snd(fst tail)), snd checked+snd tail)
      else (((false,S(snd(fst(fst checked)))),snd(fst checked)),snd checked)
  end.

Theorem count_calculation_list_reference A
    (check : A -> count_calculation_result) rows :
  fst(count_calculation_list check rows) =
  count_query_list (fun row => fst(check row)) rows.
Proof.
 induction rows as [|row rest IH];[reflexivity|].
 cbn [count_calculation_list count_query_list].
 destruct(check row)as[[[valid work]queries]cost];cbn [fst snd].
 destruct valid;[rewrite <- IH|];reflexivity.
Qed.

Theorem count_calculation_list_bound A
    (check : A -> count_calculation_result) budget rows :
  (forall row, In row rows -> snd(check row)<=budget row) ->
  snd(count_calculation_list check rows)<=
  fold_right(fun row total=>budget row+total)0 rows.
Proof.
 intro H;induction rows as[|row rest IH];[reflexivity|].
 assert(Hhead:snd(check row)<=budget row)by(apply H;now left).
 assert(Htail:snd(count_calculation_list check rest)<=
 fold_right(fun row total=>budget row+total)0 rest).
 { apply IH;intros;apply H;now right. }
 cbn [count_calculation_list fold_right].
 destruct(check row)as[[[valid work]queries]cost];cbn [fst snd]in *.
 destruct valid;cbn [snd];lia.
Qed.

(* Bound a reached row using a fixed calculation allowance and a price per
   existing local structural unit. Charging skipped calculations is permitted;
   dropping a reached calculation is not. Each concrete adapter documents the
   correspondence between its allowance and its source-level operations. *)
Definition count_calculation_wrap fixed per_unit (checked:count_query_result)
    : count_calculation_result :=
  (checked,fixed+per_unit*snd(fst checked)).
Lemma count_calculation_wrap_reference fixed per_unit checked :
 fst(count_calculation_wrap fixed per_unit checked)=checked.
Proof. reflexivity. Qed.

Theorem count_calculation_list_structural_bound A
 (check:A->count_query_result) fixed per_unit rows :
 snd(count_calculation_list
   (fun row=>count_calculation_wrap fixed per_unit(check row)) rows)<=
 fixed*length rows+per_unit*snd(fst(count_query_list check rows)).
Proof.
 induction rows as[|row rest IH];[cbn;lia|].
 cbn [count_calculation_list count_query_list count_calculation_wrap].
 destruct(check row)as[[valid work]queries];cbn [fst snd]in *.
 destruct(count_query_list check rest)as[[tailvalid tailwork]tailqueries].
 cbn [fst snd]in *.
 destruct valid;cbn [count_calculation_wrap fst snd List.length];nia.
Qed.
Print Assumptions count_calculation_list_reference.
Print Assumptions count_calculation_list_bound.
Print Assumptions count_calculation_list_structural_bound.

(* A bound in reached structural work, rather than all supplied rows. This
   allows the existing executable counters to carry a conservative calculation
   surcharge without rerunning the checker or adding a second traversal. *)
Theorem count_calculation_list_reached_bound A
 (check:A->count_calculation_result) price rows :
 (forall row, snd(check row)<=price*S(snd(fst(fst(check row))))) ->
 snd(count_calculation_list check rows)<=
 price*snd(fst(count_query_list(fun row=>fst(check row))rows)).
Proof.
 intro H;induction rows as[|row rest IH];[cbn;lia|].
 specialize(H row).
 cbn [count_calculation_list count_query_list].
 destruct(check row)as[[[valid work]queries]cost];cbn [fst snd]in *.
 destruct valid;cbn [fst snd];nia.
Qed.
Lemma count_query_list_positive A (check:A->count_query_result) rows :
 1<=snd(fst(count_query_list check rows)).
Proof.
 destruct rows as[|row rest];[reflexivity|].
 cbn [count_query_list];destruct(check row)as[[valid work]queries];
 cbn [fst snd];destruct valid;cbn [fst snd];lia.
Qed.
Theorem count_calculation_wrap_reached_bound A
 (check:A->count_query_result) fixed per_unit rows :
 snd(count_calculation_list
 (fun row=>count_calculation_wrap fixed per_unit(check row))rows)<=
 (fixed+per_unit)*snd(fst(count_query_list check rows)).
Proof.
 apply count_calculation_list_reached_bound.
 intro row;unfold count_calculation_wrap;cbn [fst snd];nia.
Qed.
Print Assumptions count_calculation_wrap_reached_bound.
