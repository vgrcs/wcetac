(* SPDX-License-Identifier: BSD-3-Clause
   Measured repetition of token parsers. Local parser work is explicit; this
   accounts neither for arbitrary-precision arithmetic nor invariant checking. *)
From Stdlib Require Import List ZArith Arith Lia.
From WcetProof Require Import Wire.
Import ListNotations.
Local Open Scope nat_scope.

Definition work_parser A := list Z -> option (A * list Z) * nat.
Fixpoint read_many_work {A} (n:nat) (p:work_parser A) (input:list Z)
 : option (list A * list Z) * nat :=
 match n with
 | O => (Some ([],input),1)
 | S k =>
   let local := p input in
   match fst local with
   | None => (None,S (snd local))
   | Some (x,rest) =>
     let tail := read_many_work k p rest in
     (match fst tail with None=>None | Some (xs,last)=>Some (x::xs,last) end,
      S (snd local + snd tail))
   end
 end.
Theorem read_many_work_reference A n (p:work_parser A) reference input :
 (forall tokens, fst (p tokens) = reference tokens) ->
 fst (read_many_work n p input) = read_many n reference input.
Proof.
 intro H; revert input; induction n as [|n IH]; intro input; [reflexivity|].
 cbn [read_many_work read_many]. unfold pbind. rewrite <-H.
 destruct (p input) as [[[x rest]|] work]; cbn [fst snd]; [|reflexivity].
 rewrite IH. destruct (read_many n reference rest) as [[xs last]|]; reflexivity.
Qed.
Theorem read_many_work_bound A n (p:work_parser A) budget input :
 (forall tokens, snd (p tokens) <= budget) ->
 snd (read_many_work n p input) <= n * (budget + 1) + 1.
Proof.
 intro H; revert input; induction n as [|n IH]; intro input; [simpl; lia|].
 cbn [read_many_work]. pose proof (H input) as Hlocal.
 destruct (p input) as [[[x rest]|] work]; cbn [fst snd] in *; [|lia].
 specialize (IH rest). destruct (read_many_work n p rest) as [result tail]; simpl in *; lia.
Qed.
Theorem read_many_work_input_bound A n (p:work_parser A) budget input :
 n <= List.length input ->
 (forall tokens, snd (p tokens) <= budget) ->
 snd (read_many_work n p input) <= List.length input * (budget + 1) + 1.
Proof. intros Hn Hp; pose proof (read_many_work_bound A n p budget input Hp); nia. Qed.

Definition read_z_work : work_parser Z := fun input => (read_z input,1).
Theorem read_z_work_reference input : fst (read_z_work input) = read_z input.
Proof. reflexivity. Qed.
Theorem read_many_z_work_bound n input :
 snd (read_many_work n read_z_work input) <= 2 * n + 1.
Proof.
 pose proof (read_many_work_bound Z n read_z_work 1 input ltac:(intro; reflexivity)).
 lia.
Qed.
Print Assumptions read_many_work_reference.
Print Assumptions read_many_work_bound.
Print Assumptions read_many_work_input_bound.
Print Assumptions read_many_z_work_bound.

Lemma read_size_count_input_bound input count rest :
 read_size input = Some (count,rest) -> count <= List.length input.
Proof.
 rewrite read_size_reference; unfold pbind,read_z.
 destruct input as [|x tail]; [discriminate|].
 destruct (Z.leb 0 x && Z.leb x (Z.of_nat (List.length tail)))%bool eqn:H; [|discriminate].
 apply Bool.andb_true_iff in H as [Hn Hl]. apply Z.leb_le in Hn,Hl.
 intro E; inversion E; subst.
 assert (Z.to_nat x <= List.length rest).
 { apply Nat2Z.inj_le; rewrite Z2Nat.id by lia; exact Hl. }
 simpl; lia.
Qed.
Definition read_list_work {A} (p:work_parser A) input :=
 let header := read_size_with_work input in
 match fst header with
 | None => (None,snd header)
 | Some (count,rest) =>
   let body := read_many_work count p rest in
   (fst body,snd header + snd body)
 end.
Theorem read_list_work_reference A (p:work_parser A) reference input :
 (forall tokens, fst (p tokens) = reference tokens) ->
 fst (read_list_work p input) =
 (letp count := read_size in read_many count reference) input.
Proof.
 intro H; unfold read_list_work,pbind,read_size.
 destruct (read_size_with_work input) as [[[count rest]|] work]; cbn [fst snd]; [|reflexivity].
 now apply read_many_work_reference.
Qed.
Theorem read_list_work_bound A (p:work_parser A) budget input :
 (forall tokens, snd (p tokens) <= budget) ->
 snd (read_list_work p input) <= List.length input * (budget + 2) + 2.
Proof.
 intro H; unfold read_list_work.
 pose proof (read_size_work_input_bound input) as Hheader.
 destruct (read_size_with_work input) as [[[count rest]|] work] eqn:E; cbn [fst snd] in *; [|nia].
 assert (Hsize : read_size input = Some(count,rest)) by (unfold read_size; now rewrite E).
 apply read_size_count_input_bound in Hsize.
 pose proof (read_many_work_bound A count p budget rest H).
 destruct (read_many_work count p rest); cbn [fst snd] in *; nia.
Qed.
Print Assumptions read_size_count_input_bound.
Print Assumptions read_list_work_reference.
Print Assumptions read_list_work_bound.
