(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List ZArith.
From WcetProof Require Import WireParserWork WireParserComposition.
Import ListNotations.
Local Open Scope Z_scope.
Definition two_tokens_work := pbind_work read_z_work (fun _ => read_z_work).
Example two_tokens_success : two_tokens_work [4;5;6] = (Some(5,[6]),3%nat).
Proof. reflexivity. Qed.
Example two_tokens_fail_first : two_tokens_work [] = (None,2%nat).
Proof. reflexivity. Qed.
Example two_tokens_fail_second : two_tokens_work [4] = (None,3%nat).
Proof. reflexivity. Qed.
Example two_tokens_composed_contract input : parser_work_contract 1 3 input (two_tokens_work input).
Proof.
 unfold two_tokens_work; change (parser_work_contract 1 (1+1+1)%nat input (pbind_work read_z_work (fun _ => read_z_work) input)).
 apply pbind_work_contract; intros; apply read_z_work_contract.
Qed.

Example repeated_tokens_input_bound n input :
 (snd (read_many_work n read_z_work input) <= 3 * List.length input + 2)%nat.
Proof. apply read_many_z_input_linear. Qed.
Example nonconsuming_parser_has_no_progress_contract :
 ~ parser_consumes (preturn_work 0%Z).
Proof.
 intro H; specialize (H [] 0%Z [] eq_refl); simpl in H.
 exact (PeanoNat.Nat.lt_irrefl 0 H).
Qed.

Definition nested_tokens_work := read_list_work (read_list_work read_z_work).
Example nested_tokens_empty_element :
 nested_tokens_work [2;0;1;7] = (Some([[];[7]],[]),16%nat).
Proof. reflexivity. Qed.
Example nested_tokens_truncated :
 fst (nested_tokens_work [2;0]) = None.
Proof. reflexivity. Qed.
Lemma token_list_contract input : parser_work_contract 4 4 input (read_list_work read_z_work input).
Proof.
 change (parser_work_contract (1+1+2)%nat (1+3)%nat input (read_list_work read_z_work input)).
 apply read_list_consumed_contract; [apply read_z_work_contract|apply read_z_work_consumes].
Qed.
Example nested_tokens_contract input : parser_work_contract 10 7 input (nested_tokens_work input).
Proof.
 unfold nested_tokens_work.
 change (parser_work_contract (4+4+2)%nat (4+3)%nat input (read_list_work (read_list_work read_z_work) input)).
 apply read_list_consumed_contract; [apply token_list_contract|].
 apply read_list_work_consumes; apply read_z_work_consumes.
Qed.
