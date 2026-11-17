(* SPDX-License-Identifier: BSD-3-Clause
   Scalar token parser instances. Units count token inspections and scalar
   validation invocations; integer comparison/conversion bit costs are separate. *)
From Stdlib Require Import List ZArith QArith Arith Lia.
From WcetProof Require Import Wire WireParserWork WireParserComposition.
Import ListNotations.
Local Open Scope nat_scope.
Definition read_nat_work : work_parser nat := fun input =>
 match input with
 | [] => (None,1)
 | x::rest => (if Z.leb 0 x then Some(Z.to_nat x,rest) else None,2)
 end.
Theorem read_nat_work_reference input : fst (read_nat_work input) = read_nat input.
Proof. destruct input; reflexivity. Qed.
Theorem read_nat_work_contract input : parser_work_contract 1 1 input (read_nat_work input).
Proof.
 destruct input as [|x rest]; unfold read_nat_work,parser_work_contract; cbn [fst snd].
 - simpl; lia.
 - destruct (Z.leb 0 x); cbn [List.length fst snd]; intuition lia.
Qed.
Theorem read_nat_work_consumes : parser_consumes read_nat_work.
Proof.
 intros input value rest H; destruct input as [|x tail]; [discriminate|].
 unfold read_nat_work in H; destruct (Z.leb 0 x); inversion H; subst; simpl; lia.
Qed.
Definition read_q_work : work_parser Q := fun input =>
 match input with
 | [] => (None,1)
 | _::[] => (None,2)
 | numerator::denominator::rest =>
   (if Z.ltb 0 denominator then Some(Qmake numerator (Z.to_pos denominator),rest) else None,3)
 end.
Theorem read_q_work_reference input : fst (read_q_work input) = read_q input.
Proof. destruct input as [|n [|d rest]]; reflexivity. Qed.
Theorem read_q_work_contract input : parser_work_contract 1 1 input (read_q_work input).
Proof.
 destruct input as [|n [|d rest]]; unfold read_q_work,parser_work_contract; cbn [fst snd].
 - simpl; lia.
 - simpl; lia.
 - destruct (Z.ltb 0 d); cbn [List.length fst snd]; intuition lia.
Qed.
Theorem read_q_work_consumes : parser_consumes read_q_work.
Proof.
 intros input value rest H; destruct input as [|n [|d tail]]; try discriminate.
 unfold read_q_work in H; destruct (Z.ltb 0 d); inversion H; subst; simpl; lia.
Qed.
Theorem read_nat_list_contract input :
 parser_work_contract 4 4 input (read_list_work read_nat_work input).
Proof.
 change (parser_work_contract (1+1+2) (1+3) input (read_list_work read_nat_work input)).
 apply read_list_consumed_contract; [apply read_nat_work_contract|apply read_nat_work_consumes].
Qed.
Theorem read_q_list_contract input :
 parser_work_contract 4 4 input (read_list_work read_q_work input).
Proof.
 change (parser_work_contract (1+1+2) (1+3) input (read_list_work read_q_work input)).
 apply read_list_consumed_contract; [apply read_q_work_contract|apply read_q_work_consumes].
Qed.
Print Assumptions read_nat_work_reference.
Print Assumptions read_nat_work_contract.
Print Assumptions read_nat_work_consumes.
Print Assumptions read_q_work_reference.
Print Assumptions read_q_work_contract.
Print Assumptions read_q_work_consumes.
Print Assumptions read_nat_list_contract.
Print Assumptions read_q_list_contract.
