(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import String List Ascii.
From WcetProof Require Import Wire WireWordWork.
Import ListNotations.
Local Open Scope string_scope.
Example words_empty : wire_words_work "" [] = ([],1%nat).
Proof. reflexivity. Qed.
Example words_long_token : wire_words_work "1234" [] = (["1234"],17%nat).
Proof. reflexivity. Qed.
Example words_spaces : wire_words_work " 12  34 " [] = (["12";"34"],21%nat).
Proof. reflexivity. Qed.
Example words_pending : wire_words_work "2 " ["1"%char] = (["12"],9%nat).
Proof. reflexivity. Qed.
Definition words_scaling n :=
 let result := wire_words_work (string_of_list_ascii (repeat "x"%char n)) [] in
 (List.length (fst result),
  match fst result with []=>0%nat|word::_=>String.length word end,
  snd result).
