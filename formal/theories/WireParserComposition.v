(* SPDX-License-Identifier: BSD-3-Clause
   Consumed-token accounting for sequential parsers. Unlike a bound in the
   length of each remaining suffix, this contract composes without repeatedly
   charging the same unconsumed tokens. Arithmetic costs remain separate. *)
From Stdlib Require Import List ZArith Arith Lia.
From WcetProof Require Import Wire WireParserWork.
Local Open Scope nat_scope.
Definition parser_work_contract {A} rate overhead (input:list Z)
 (result:option (A * list Z) * nat) :=
 match fst result with
 | None => snd result <= rate * List.length input + overhead
 | Some (_,rest) => List.length rest <= List.length input /\
   snd result <= rate * (List.length input - List.length rest) + overhead
 end.
Lemma parser_work_contract_weaken A (result:option (A * list BinNums.Z) * nat)
 input rate overhead rate' overhead' :
 rate <= rate' -> overhead <= overhead' ->
 parser_work_contract rate overhead input result ->
 parser_work_contract rate' overhead' input result.
Proof.
 intros Hr Ho H; destruct result as [[[value rest]|] work];
 unfold parser_work_contract in *; cbn [fst snd] in *; intuition nia.
Qed.
Definition pbind_work {A B} (p:work_parser A) (f:A->work_parser B) input :=
 let first := p input in
 match fst first with
 | None => (None,S (snd first))
 | Some (value,rest) => let second := f value rest in
   (fst second,S (snd first + snd second))
 end.
Theorem pbind_work_reference A B (p:work_parser A) (f:A->work_parser B) rp rf input :
 (forall tokens, fst (p tokens) = rp tokens) ->
 (forall value tokens, fst (f value tokens) = rf value tokens) ->
 fst (pbind_work p f input) = pbind rp rf input.
Proof.
 intros Hp Hf; unfold pbind_work,pbind; rewrite <-Hp.
 destruct (p input) as [[[value rest]|] work]; cbn [fst snd]; [apply Hf|reflexivity].
Qed.
Theorem pbind_work_contract A B (p:work_parser A) (f:A->work_parser B) rate left right input :
 parser_work_contract rate left input (p input) ->
 (forall value tokens, parser_work_contract rate right tokens (f value tokens)) ->
 parser_work_contract rate (left + right + 1) input (pbind_work p f input).
Proof.
 intros Hp Hf; unfold pbind_work.
 destruct (p input) as [[[value rest]|] work] eqn:E;
 unfold parser_work_contract in Hp; cbn [fst snd] in Hp.
 - specialize (Hf value rest).
   destruct (f value rest) as [[[result last]|] tail] eqn:F;
   unfold parser_work_contract in Hf |- *; cbn [fst snd] in *; rewrite F; cbn [fst snd].
   + destruct Hp as [Hrest Hp]; destruct Hf as [Hlast Hf]; split; [lia|nia].
   + destruct Hp as [Hrest Hp]; nia.
 - unfold parser_work_contract; cbn [fst snd]; lia.
Qed.
Theorem read_z_work_contract input : parser_work_contract 1 1 input (read_z_work input).
Proof. destruct input; unfold parser_work_contract,read_z_work,read_z; simpl; intuition lia. Qed.
Definition preturn_work {A} (value:A) : work_parser A := fun input => (Some(value,input),1).
Theorem preturn_work_reference A (value:A) input :
 fst (preturn_work value input) = preturn value input.
Proof. reflexivity. Qed.
Theorem preturn_work_contract A (value:A) input :
 parser_work_contract 0 1 input (preturn_work value input).
Proof. unfold parser_work_contract,preturn_work; simpl; intuition lia. Qed.
Print Assumptions pbind_work_reference.
Print Assumptions pbind_work_contract.
Print Assumptions read_z_work_contract.
Print Assumptions preturn_work_contract.

Definition parser_consumes {A} (p:work_parser A) :=
 forall input value rest, fst (p input) = Some(value,rest) ->
 List.length rest < List.length input.

Theorem read_many_consumed_contract A (p:work_parser A) rate overhead n input :
 (forall tokens, parser_work_contract rate overhead tokens (p tokens)) ->
 parser_consumes p ->
 parser_work_contract (rate + overhead + 1) (overhead + 1)
 input (read_many_work n p input).
Proof.
 intros Hp Hconsume; revert input; induction n as [|n IH]; intro input.
 - unfold parser_work_contract; cbn [read_many_work fst snd]; split; lia.
 - cbn [read_many_work]. pose proof (Hp input) as Hlocal.
   destruct (p input) as [[[value rest]|] work] eqn:E.
   + assert (Hstrict : List.length rest < List.length input).
     { apply (Hconsume input value rest). now rewrite E. }
     unfold parser_work_contract in Hlocal; cbn [fst snd] in Hlocal.
     destruct Hlocal as [Hrest Hlocal]. specialize (IH rest).
     cbn [fst snd].
     destruct (read_many_work n p rest) as [[[values last]|] tail] eqn:F;
       unfold parser_work_contract in IH |- *; cbn [fst snd] in *.
     * destruct IH as [Hlast IH]; split; [lia|nia].
     * nia.
   + unfold parser_work_contract in Hlocal |- *; cbn [fst snd] in *; nia.
Qed.
Theorem read_z_work_consumes : parser_consumes read_z_work.
Proof.
 intros input value rest H; destruct input; [discriminate|].
 inversion H; subst; simpl; lia.
Qed.
Theorem read_many_z_input_linear n input :
 snd (read_many_work n read_z_work input) <= 3 * List.length input + 2.
Proof.
 pose proof (read_many_consumed_contract Z read_z_work 1 1 n input
   read_z_work_contract read_z_work_consumes) as H.
 destruct (read_many_work n read_z_work input) as [[[values rest]|] work];
 unfold parser_work_contract in H; cbn [fst snd] in *; nia.
Qed.
Print Assumptions read_many_consumed_contract.
Print Assumptions read_z_work_consumes.
Print Assumptions read_many_z_input_linear.

Lemma read_many_consumed_count A (p:work_parser A) n input values rest :
 parser_consumes p -> fst (read_many_work n p input) = Some(values,rest) ->
 n + List.length rest <= List.length input.
Proof.
 intro Hconsume; revert input values rest; induction n as [|n IH]; intros input values rest H.
 - inversion H; subst; simpl; lia.
 - cbn [read_many_work] in H.
   destruct (p input) as [[[value next]|] work] eqn:E; [|discriminate].
   cbn [fst snd] in H.
   destruct (read_many_work n p next) as [[[tail last]|] work'] eqn:F; [|discriminate].
   inversion H; subst.
   assert (Hstep: List.length next < List.length input).
   { apply (Hconsume input value next); now rewrite E. }
   specialize (IH next tail rest ltac:(now rewrite F)); lia.
Qed.
Lemma read_size_consumed_shape input count rest :
 read_size input = Some(count,rest) ->
 count <= List.length rest /\ List.length input = S (List.length rest).
Proof.
 rewrite read_size_reference; unfold pbind,read_z.
 destruct input as [|x tail]; [discriminate|].
 destruct (Z.leb 0 x && Z.leb x (Z.of_nat (List.length tail)))%bool eqn:H; [|discriminate].
 apply Bool.andb_true_iff in H as [Hn Hl]; apply Z.leb_le in Hn,Hl.
 intro E; inversion E; subst; split; [|reflexivity].
 apply Nat2Z.inj_le; rewrite Z2Nat.id by lia; exact Hl.
Qed.
Theorem read_list_work_consumes A (p:work_parser A) :
 parser_consumes p -> parser_consumes (read_list_work p).
Proof.
 intros Hp input values last H; unfold read_list_work in H.
 destruct (read_size_with_work input) as [[[count rest]|] header] eqn:E; [|discriminate].
 assert (Hs:read_size input=Some(count,rest)) by (unfold read_size; now rewrite E).
 apply read_size_consumed_shape in Hs as [_ Hshape].
 cbn [fst snd] in H.
 pose proof (read_many_consumed_count A p count rest values last Hp H); lia.
Qed.
Theorem read_list_consumed_contract A (p:work_parser A) rate overhead input :
 (forall tokens, parser_work_contract rate overhead tokens (p tokens)) ->
 parser_consumes p ->
 parser_work_contract (rate + overhead + 2) (overhead + 3) input (read_list_work p input).
Proof.
 intros Hp Hconsume; unfold read_list_work.
 pose proof (read_size_work_input_bound input) as Hheader.
 destruct (read_size_with_work input) as [[[count rest]|] header] eqn:E.
 - assert (Hs:read_size input=Some(count,rest)) by (unfold read_size; now rewrite E).
   pose proof (read_size_consumed_shape input count rest Hs) as [Hcount Hshape].
   pose proof (read_size_work_success input count rest Hs) as Hcost.
   rewrite E in Hcost; cbn [snd] in Hcost.
   pose proof (read_many_consumed_contract A p rate overhead count rest Hp Hconsume) as Hbody.
   cbn [fst snd].
   destruct (read_many_work count p rest) as [[[values last]|] body] eqn:F;
   unfold parser_work_contract in Hbody |- *; cbn [fst snd] in *.
   + pose proof (read_many_consumed_count A p count rest values last Hconsume
       ltac:(now rewrite F)) as Hused.
     destruct Hbody as [Hlast Hbody]; split; [lia|nia].
   + nia.
 - unfold parser_work_contract; cbn [fst snd] in *; nia.
Qed.
Print Assumptions read_many_consumed_count.
Print Assumptions read_list_work_consumes.
Print Assumptions read_list_consumed_contract.
