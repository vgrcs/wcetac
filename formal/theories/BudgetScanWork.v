(* SPDX-License-Identifier: BSD-3-Clause
   Measured resource guards. Counts byte/list visits and scalar invocations;
   scalar arithmetic bit costs remain separate. *)
From Stdlib Require Import List String Bool Arith Lia.
From WcetProof Require Import CollectingBudget ArrayConstructionWork.
Local Open Scope nat_scope.
Fixpoint budget_string_acc fuel (input:string) spent : bool*nat :=
 match input with
 | EmptyString => (true,S spent)
 | String _ rest => match fuel with
   | O => (false,S spent)
   | S next => budget_string_acc next rest (S spent) end
 end.
Lemma budget_string_acc_reference fuel input spent :
 fst(budget_string_acc fuel input spent)=collecting_string_within fuel input.
Proof. revert fuel spent; induction input; intros [|fuel] spent; cbn; auto. Qed.
Lemma budget_string_acc_bound fuel input spent :
 snd(budget_string_acc fuel input spent)<=spent+S(String.length input).
Proof.
 revert fuel spent; induction input; intros [|fuel] spent; cbn; try lia.
 specialize(IHinput fuel (S spent));lia.
Qed.
Definition budget_string_work fuel input := budget_string_acc fuel input 0.
Theorem budget_string_reference fuel input :
 fst(budget_string_work fuel input)=collecting_string_within fuel input.
Proof. apply budget_string_acc_reference. Qed.
Theorem budget_string_bound fuel input :
 snd(budget_string_work fuel input)<=S(String.length input).
Proof. apply (budget_string_acc_bound fuel input 0). Qed.
Definition budget_documents_work limits p m c :=
 let wp:=budget_string_work (collecting_document_limit limits) p in
 if fst wp then
 let wm:=budget_string_work (collecting_document_limit limits) m in
 if fst wm then
 let wc:=budget_string_work (collecting_document_limit limits) c in
 (fst wc,snd wp+snd wm+snd wc+2)
 else (false,snd wp+snd wm+2)
 else (false,snd wp+1).
Theorem budget_documents_reference limits p m c :
 fst(budget_documents_work limits p m c)=collecting_documents_within limits p m c.
Proof.
 unfold budget_documents_work,collecting_documents_within.
 rewrite !budget_string_reference.
 destruct(collecting_string_within _ p), (collecting_string_within _ m); reflexivity.
Qed.
Theorem budget_documents_bound limits p m c :
 snd(budget_documents_work limits p m c)<=
 String.length p+String.length m+String.length c+5.
Proof.
 unfold budget_documents_work.
 pose proof(budget_string_bound (collecting_document_limit limits) p).
 pose proof(budget_string_bound (collecting_document_limit limits) m).
 pose proof(budget_string_bound (collecting_document_limit limits) c).
 destruct(fst(budget_string_work _ p));[destruct(fst(budget_string_work _ m))|];cbn [snd];lia.
Qed.
Fixpoint budget_nested_work {A B} (items:A->list B) (rows:list A) : nat*nat :=
 match rows with
 | nil => (0,1)
 | cons row rest =>
 let size:=construction_length(items row) in
 let next:=budget_nested_work items rest in
 (fst size+fst next,snd size+snd next+1)
 end.
Theorem budget_nested_exact A B (items:A->list B) rows :
 budget_nested_work items rows =
 (fold_right(fun row total=>List.length(items row)+total) 0 rows,
 fold_right(fun row total=>List.length(items row)+total) 0 rows+2*List.length rows+1).
Proof.
 induction rows; cbn; [reflexivity|]. rewrite construction_length_exact,IHrows.
 cbn [fst snd]; f_equal;lia.
Qed.
Print Assumptions budget_documents_reference.
Print Assumptions budget_documents_bound.
Print Assumptions budget_nested_exact.
