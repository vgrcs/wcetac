(* SPDX-License-Identifier: BSD-3-Clause
   Architectural word accesses, independent of caches, scheduling and counts.
   This is the value-level extension; it does not itself admit pipeline tasks. *)
From Stdlib Require Import List Bool Arith ZArith Lia.
From WcetProof Require Import RegisterIdentity Word32 WordMemory WordMemoryValues WordMemoryFinite WordMemoryAddress
 AssemblyValueSemantics AssemblyValues AssemblyOrderSemantics AssemblyOrderValues.
Import ListNotations.
Open Scope Z_scope.
Inductive word_memory_effect := WordLoad (destination:register_name) | WordStore (source:register_name).
Record word_memory_instruction := WordMemoryInstruction {
 word_memory_base:register_name; word_memory_offset:Z; word_memory_effect_of:word_memory_effect }.
Definition word_memory_operand ins := match word_memory_effect_of ins with WordLoad r|WordStore r=>r end.
Definition word_memory_instruction_admitted ins := loop_regular (word_memory_base ins) && loop_regular (word_memory_operand ins).
Definition memory_value_advance a := OrderValue
 (ValueState (value_pc (order_value_core a)+4) (value_registers (order_value_core a)) (value_zero (order_value_core a)))
 (order_value_signed a) (order_value_unsigned a).
Definition memory_state_advance s := OrderState
 (LoopState (order_pc s+4) (loop_registers (order_core s)) (loop_zero (order_core s)))
 (order_signed_less s) (order_unsigned_less s).
Definition memory_value_load a r bounds := OrderValue
 (ValueState (value_pc (order_value_core a)+4) (register_write (value_registers (order_value_core a)) r bounds)
 (value_zero (order_value_core a))) (order_value_signed a) (order_value_unsigned a).
Definition memory_state_load s r word := OrderState
 (LoopState (order_pc s+4) (register_write (loop_registers (order_core s)) r word)
 (loop_zero (order_core s))) (order_signed_less s) (order_unsigned_less s).
Definition word_memory_next size ins s memory :=
 if word_memory_instruction_admitted ins then
 match checked_word_index 0 (Z.of_nat size-1)
 (word_effective_address (register_read (loop_registers (order_core s)) (word_memory_base ins)) (word_memory_offset ins)) with
 | None=>None | Some index=>match word_memory_effect_of ins with
   | WordLoad rd=>Some(memory_state_load s rd (memory index),memory)
   | WordStore rs=>Some(memory_state_advance s,concrete_word_store memory index
     (register_read (loop_registers (order_core s)) rs)) end end else None.
Definition word_memory_value_next budget ins a cells :=
 if word_memory_instruction_admitted ins then
 match word_memory_addresses cells budget
 (register_read (value_registers (order_value_core a)) (word_memory_base ins)) (word_memory_offset ins) with
 | None=>None | Some addresses=>match word_memory_effect_of ins with
   | WordLoad rd=>match finite_memory_load cells addresses with
     | None=>None | Some cell=>Some(memory_value_load a rd (cell_interval cell),cells) end
   | WordStore rs=>match finite_memory_store cells addresses
     (InitializedWord (register_read (value_registers (order_value_core a)) rs)) with
     | None=>None | Some next=>Some(memory_value_advance a,next) end end end else None.
Lemma memory_regular_operand_contains a s r : order_gamma a s -> loop_regular r=true ->
 interval_gamma (register_read (value_registers (order_value_core a)) r)
 (register_read (loop_registers (order_core s)) r).
Proof.
 intros [[_ [_ Hr]] _] Hreg. unfold loop_regular in Hreg; apply Nat.ltb_lt in Hreg.
 apply Hr; exact Hreg.
Qed.
Lemma memory_value_advance_sound a s : order_gamma a s -> order_gamma (memory_value_advance a) (memory_state_advance s).
Proof.
 intros [[Hp [Hz Hr]] [Hs Hu]]. unfold order_gamma,memory_value_advance,memory_state_advance,value_gamma,order_pc; simpl.
 split; [|split;assumption]. split; [lia|]. split; assumption.
Qed.
Lemma memory_value_load_sound a s r bounds word : order_gamma a s -> interval_gamma bounds word ->
 order_gamma (memory_value_load a r bounds) (memory_state_load s r word).
Proof.
 intros [Hcore [Hs Hu]] Hw. destruct Hcore as [Hp [Hz Hr]].
 unfold order_gamma,memory_value_load,memory_state_load; simpl.
 split; [|split;assumption]. unfold value_gamma; simpl.
 split; [unfold order_pc;lia|]. split; [exact Hz|].
 intros key Hkey; unfold register_write; destruct (Nat.eqb key (register_key r)); auto.
Qed.
(* Successful abstract transfer guarantees both a concrete next state and its
   containment for every represented state, not just for successful executions. *)
Theorem word_memory_value_next_sound budget ins a cells after cells_after s memory :
 word_memory_value_next budget ins a cells=Some(after,cells_after) ->
 order_gamma a s -> finite_memory_gamma cells memory ->
 exists next memory_after,
 word_memory_next (length cells) ins s memory=Some(next,memory_after) /\
 order_gamma after next /\ finite_memory_gamma cells_after memory_after.
Proof.
 unfold word_memory_value_next. destruct (word_memory_instruction_admitted ins) eqn:Had; [|discriminate].
 destruct (word_memory_addresses cells budget
 (register_read (value_registers (order_value_core a)) (word_memory_base ins)) (word_memory_offset ins)) as [addresses|] eqn:Ha; [|discriminate].
 intros Htransfer Hg Hmemory.
 pose proof Had as Hregs; unfold word_memory_instruction_admitted in Hregs; apply andb_true_iff in Hregs as [Hbase Hoperand].
 destruct (word_memory_addresses_cover _ _ _ _ _ _ Ha (memory_regular_operand_contains _ _ _ Hg Hbase)) as [index [Hin [Hindex Hrange]]].
 unfold word_memory_next; rewrite Had,Hindex.
 destruct (word_memory_effect_of ins) as [rd|rs] eqn:He.
 - destruct (finite_memory_load cells addresses) as [cell|] eqn:Hl; try discriminate.
   inversion Htransfer; subst. eexists; eexists; split; [reflexivity|]. split; [|exact Hmemory].
   apply memory_value_load_sound; [exact Hg|]. apply (proj2 (cell_interval_gamma _ _)).
   eapply finite_memory_load_contains; eauto.
 - destruct (finite_memory_store cells addresses
     (InitializedWord (register_read (value_registers (order_value_core a)) rs))) as [stored|] eqn:Hs; try discriminate.
   inversion Htransfer; subst. eexists; eexists; split; [reflexivity|]. split.
   + apply memory_value_advance_sound; exact Hg.
   + eapply finite_memory_store_contains; [exact Hs|exact Hmemory|exact Hin|].
     cbn. apply memory_regular_operand_contains; [exact Hg|].
     unfold word_memory_operand in Hoperand; rewrite He in Hoperand; exact Hoperand.
Qed.
Theorem word_memory_value_next_length budget ins a cells after cells_after :
 word_memory_value_next budget ins a cells=Some(after,cells_after) -> length cells_after=length cells.
Proof.
 unfold word_memory_value_next. destruct (word_memory_instruction_admitted ins); [|discriminate].
 destruct (word_memory_addresses _ _ _ _); [|discriminate].
 destruct (word_memory_effect_of ins).
 - destruct (finite_memory_load _ _); intro H; inversion H; reflexivity.
 - destruct (finite_memory_store _ _ _) eqn:Hs; intro H; inversion H; subst.
   eapply finite_memory_store_length; eauto.
Qed.
