(* SPDX-License-Identifier: BSD-3-Clause
   Container guards inspect only the claimed prefix, stopping on short input.
   Work counts recursive inspections, with integer arithmetic cost separate. *)
From Stdlib Require Import List Bool Arith ZArith Lia.
Import ListNotations.
Local Open Scope Z_scope.
Fixpoint wire_has_tokens_with_work (count:Z) (tokens:list Z) : bool*nat :=
 if count <=? 0 then (true,1%nat) else
 match tokens with
 |[] => (false,1%nat)
 |_::rest=>let '(ok,work):=wire_has_tokens_with_work(count-1)rest in (ok,S work)
 end.
Definition wire_has_tokens count tokens := fst(wire_has_tokens_with_work count tokens).
Theorem wire_has_tokens_spec count tokens :
 wire_has_tokens count tokens = (count <=? Z.of_nat(List.length tokens)).
Proof.
 revert count;induction tokens as[|token rest IH];intro count.
 - unfold wire_has_tokens;cbn [wire_has_tokens_with_work List.length].
   change(fst(if count<=?0 then(true,1%nat)else(false,1%nat))=(count<=?0)).
   destruct(count<=?0);reflexivity.
 - unfold wire_has_tokens in *;cbn [wire_has_tokens_with_work List.length].
   destruct(count<=?0)eqn:Hzero.
   + apply Z.leb_le in Hzero;simpl; symmetry;apply Z.leb_le;lia.
   + destruct(wire_has_tokens_with_work(count-1)rest)as[ok work]eqn:Hw.
     specialize(IH(count-1));rewrite Hw in IH;cbn in IH;rewrite IH.
     rewrite Nat2Z.inj_succ.
     destruct(count-1<=?Z.of_nat(List.length rest))eqn:Htest.
     * apply Z.leb_le in Htest;symmetry;apply Z.leb_le;lia.
     * apply Z.leb_gt in Htest;symmetry;apply Z.leb_gt;lia.
Qed.
Theorem wire_has_tokens_work_input_bound count tokens :
 (snd(wire_has_tokens_with_work count tokens)<=S(List.length tokens))%nat.
Proof.
 revert count;induction tokens as[|token rest IH];intro count;
 cbn [wire_has_tokens_with_work List.length];destruct(count<=?0);cbn;try lia.
 destruct(wire_has_tokens_with_work(count-1)rest)as[ok work]eqn:Hw;cbn.
 specialize(IH(count-1));rewrite Hw in IH;cbn in IH;lia.
Qed.
Theorem wire_has_tokens_work_success count tokens :
 0<=count -> count<=Z.of_nat(List.length tokens) ->
 snd(wire_has_tokens_with_work count tokens)=S(Z.to_nat count).
Proof.
 revert count;induction tokens as[|token rest IH];intros count Hn Hlen.
 - cbn [List.length]in Hlen;assert(count=0)by lia;subst;reflexivity.
 - cbn [wire_has_tokens_with_work].
   destruct(count<=?0)eqn:Hzero.
   + apply Z.leb_le in Hzero;assert(count=0)by lia;subst;reflexivity.
   + apply Z.leb_gt in Hzero.
     destruct(wire_has_tokens_with_work(count-1)rest)as[ok work]eqn:Hw;cbn.
     specialize(IH(count-1)ltac:(lia)ltac:(cbn [List.length]in Hlen;rewrite Nat2Z.inj_succ in Hlen;lia)).
     rewrite Hw in IH;cbn in IH;rewrite IH.
     replace count with (Z.succ(count-1))at 2 by lia.
     rewrite Z2Nat.inj_succ by lia;reflexivity.
Qed.
Theorem wire_has_tokens_suffix_independent count prefix suffix :
 0<=count -> count<=Z.of_nat(List.length prefix) ->
 wire_has_tokens_with_work count(prefix++suffix)=wire_has_tokens_with_work count prefix.
Proof.
 revert count;induction prefix as[|token rest IH];intros count Hn Hlen.
 - cbn [List.length]in Hlen;assert(count=0)by lia;subst;destruct suffix;reflexivity.
 - cbn [app wire_has_tokens_with_work].
   destruct(count<=?0)eqn:Hzero;[reflexivity|].
   rewrite IH;[reflexivity|apply Z.leb_gt in Hzero;lia|].
   cbn [List.length]in Hlen;rewrite Nat2Z.inj_succ in Hlen;lia.
Qed.
