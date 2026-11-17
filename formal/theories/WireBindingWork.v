(* SPDX-License-Identifier: BSD-3-Clause
   Independent-input identity checking. Integer comparison/conversion bit costs
   are separate; the metric counts list nodes and comparison invocations. *)
From Stdlib Require Import List String ZArith Arith Lia Bool.
From WcetProof Require Import Wire WireDecodeWork WireIntegerWork WireWordWork.
Local Open Scope nat_scope.
Fixpoint wire_integer_list_equal_work (left right:list Z) : bool * nat :=
 match left,right with
 | nil,nil => (true,1)
 | x::xs,y::ys => if Z.eqb x y then
     let tail := wire_integer_list_equal_work xs ys in (fst tail,2+snd tail)
   else (false,2)
 | _,_ => (false,1)
 end.
Theorem wire_integer_list_equal_work_reference left right :
 fst (wire_integer_list_equal_work left right) = wire_integer_list_equal left right.
Proof.
 revert right; induction left as [|x xs IH]; intros [|y ys]; try reflexivity.
 cbn [wire_integer_list_equal_work wire_integer_list_equal].
 destruct (Z.eqb x y); cbn [fst andb]; [apply IH|reflexivity].
Qed.
Theorem wire_integer_list_equal_work_bound left right :
 snd (wire_integer_list_equal_work left right) <= 2 * Nat.min (List.length left) (List.length right) + 1.
Proof.
 revert right; induction left as [|x xs IH]; intros [|y ys]; cbn; try lia.
 destruct (Z.eqb x y); cbn [snd]; [specialize (IH ys); lia|lia].
Qed.
Definition wire_bind_tokens_work program model claimed_program claimed_model :=
 let p := wire_integer_list_equal_work program claimed_program in
 if fst p then let m := wire_integer_list_equal_work model claimed_model in
 (fst m,S (snd p + snd m)) else (false,S (snd p)).
Theorem wire_bind_tokens_work_reference program model claimed_program claimed_model :
 fst (wire_bind_tokens_work program model claimed_program claimed_model) =
 andb (wire_integer_list_equal program claimed_program) (wire_integer_list_equal model claimed_model).
Proof.
 unfold wire_bind_tokens_work; rewrite <- !wire_integer_list_equal_work_reference.
 destruct (wire_integer_list_equal_work program claimed_program) as [[|] work]; reflexivity.
Qed.
Theorem wire_bind_tokens_work_bound program model claimed_program claimed_model :
 snd (wire_bind_tokens_work program model claimed_program claimed_model) <=
 2 * (List.length program + List.length model) + 3.
Proof.
 pose proof (wire_integer_list_equal_work_bound program claimed_program) as P.
 pose proof (wire_integer_list_equal_work_bound model claimed_model) as M.
 pose proof (Nat.le_min_l (List.length program) (List.length claimed_program)).
 pose proof (Nat.le_min_l (List.length model) (List.length claimed_model)).
 unfold wire_bind_tokens_work.
 destruct (wire_integer_list_equal_work program claimed_program) as [[|] work]; cbn [fst snd] in *; lia.
Qed.
Print Assumptions wire_integer_list_equal_work_reference.
Print Assumptions wire_integer_list_equal_work_bound.
Print Assumptions wire_bind_tokens_work_reference.
Print Assumptions wire_bind_tokens_work_bound.
