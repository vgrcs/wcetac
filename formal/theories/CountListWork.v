(* SPDX-License-Identifier: BSD-3-Clause
   Short-circuit traversal accounting for count/potential/progress rows.
   Callback work is supplied by the local checker; arithmetic and domain costs
   are not silently treated as constant. No invariant or machine dependency. *)
From Stdlib Require Import List Bool Arith Lia.
Import ListNotations.
Set Implicit Arguments.

Fixpoint count_list_check_work {A} (check : A -> bool * nat) (rows : list A)
    : bool * nat :=
  match rows with
  | [] => (true, 1)
  | row :: rest =>
      let '(valid, local) := check row in
      if valid then
        let '(valid_rest, work) := count_list_check_work check rest in
        (valid_rest, S (local + work))
      else (false, S local)
  end.

(* Specification only: not part of the measured executable traversal. *)
Fixpoint count_list_local_work {A} (check : A -> bool * nat) (rows : list A) :=
  match rows with
  | [] => 0
  | row :: rest => snd (check row) + count_list_local_work check rest
  end.

Theorem count_list_check_reference A (check : A -> bool * nat) rows :
  fst (count_list_check_work check rows) =
  forallb (fun row => fst (check row)) rows.
Proof.
  induction rows as [|row rest IH]; [reflexivity|].
  simpl. destruct (check row) as [valid local]. destruct valid; simpl; [|reflexivity].
  destruct (count_list_check_work check rest); simpl in *; exact IH.
Qed.

Theorem count_list_check_bound A (check : A -> bool * nat) rows :
  snd (count_list_check_work check rows) <=
  S (length rows) + count_list_local_work check rows.
Proof.
  induction rows as [|row rest IH]; [simpl; lia|].
  simpl. destruct (check row) as [valid local]. destruct valid; simpl; [|lia].
  destruct (count_list_check_work check rest); simpl in *; lia.
Qed.

Theorem count_list_check_success A (check : A -> bool * nat) rows :
  fst (count_list_check_work check rows) = true ->
  snd (count_list_check_work check rows) =
  S (length rows) + count_list_local_work check rows.
Proof.
  induction rows as [|row rest IH]; [reflexivity|].
  simpl. destruct (check row) as [valid local]. destruct valid; simpl; [|discriminate].
  destruct (count_list_check_work check rest) as [valid_rest work]; simpl in *.
  intro H. specialize (IH H). lia.
Qed.

Theorem count_list_check_local_bound A (check : A -> bool * nat) bound rows :
  (forall row, In row rows -> snd (check row) <= bound row) ->
  snd (count_list_check_work check rows) <=
  S (length rows) + fold_right (fun row total => bound row + total) 0 rows.
Proof.
  intro H. pose proof (count_list_check_bound check rows) as Hscan.
  assert (count_list_local_work check rows <=
    fold_right (fun row total => bound row + total) 0 rows).
  { clear Hscan. revert H. induction rows as [|row rest IH]; intro H; simpl; [lia|].
    assert (snd (check row) <= bound row) by (apply H; now left).
    assert (count_list_local_work check rest <=
      fold_right (fun row total => bound row + total) 0 rest).
    { apply IH. intros; apply H; now right. }
    lia. }
  lia.
Qed.

Print Assumptions count_list_check_reference.
Print Assumptions count_list_check_bound.
Print Assumptions count_list_check_success.
Print Assumptions count_list_check_local_bound.
