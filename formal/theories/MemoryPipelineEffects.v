(* SPDX-License-Identifier: BSD-3-Clause
   Memory-stage effects from immutable decoded operands and current memory.
   Scheduling must derive operand agreement; this module does not assume every
   admitted pipeline already satisfies it, or turn it into certificate evidence. *)
From Stdlib Require Import List Bool ZArith.
From WcetProof Require Import RegisterIdentity Word32 WordMemory WordMemoryAddress
 AssemblyValueSemantics AssemblyOrderSemantics AssemblyWordMemory.
Import ListNotations.
Definition memory_read_names ins := word_memory_base ins ::
 match word_memory_effect_of ins with WordLoad _=>[] | WordStore source=>[source] end.
Definition memory_write_names ins := match word_memory_effect_of ins with WordLoad destination=>[destination] | WordStore _=>[] end.
Definition memory_reservation_names ins := memory_read_names ins++memory_write_names ins.
Definition memory_operand_agreement ins snapshot s := forall r,In r (memory_read_names ins) ->
 register_read snapshot r=register_read (loop_registers(order_core s)) r.
Definition memory_buffered_next size ins snapshot s memory :=
 if word_memory_instruction_admitted ins then
 match checked_word_index 0 (Z.of_nat size-1)
 (word_effective_address (register_read snapshot (word_memory_base ins)) (word_memory_offset ins)) with
 | None=>None | Some index=>match word_memory_effect_of ins with
   | WordLoad rd=>Some(memory_state_load s rd (memory index),memory)
   | WordStore rs=>Some(memory_state_advance s,concrete_word_store memory index (register_read snapshot rs)) end end else None.
Theorem memory_buffered_architectural size ins snapshot s memory :
 memory_operand_agreement ins snapshot s ->
 memory_buffered_next size ins snapshot s memory=word_memory_next size ins s memory.
Proof.
 intro Hagree. assert (Hbase:register_read snapshot (word_memory_base ins)=
 register_read (loop_registers(order_core s)) (word_memory_base ins)).
 { apply Hagree; left; reflexivity. }
 unfold memory_buffered_next,word_memory_next; rewrite Hbase.
 destruct (word_memory_instruction_admitted ins); [|reflexivity].
 destruct (checked_word_index _ _ _); [|reflexivity].
 destruct (word_memory_effect_of ins) eqn:He; [reflexivity|].
 assert (Hs:register_read snapshot source=register_read(loop_registers(order_core s)) source).
 { apply Hagree; unfold memory_read_names; rewrite He; right;left;reflexivity. }
 rewrite Hs; reflexivity.
Qed.
Theorem memory_buffered_flags size ins snapshot s memory next after :
 memory_buffered_next size ins snapshot s memory=Some(next,after) ->
 loop_zero(order_core next)=loop_zero(order_core s) /\
 order_signed_less next=order_signed_less s /\ order_unsigned_less next=order_unsigned_less s.
Proof.
 unfold memory_buffered_next. destruct (word_memory_instruction_admitted ins); [|discriminate].
 destruct (checked_word_index _ _ _); [|discriminate].
 destruct (word_memory_effect_of ins); intro H; inversion H; repeat split; reflexivity.
Qed.
Theorem memory_buffered_unwritten size ins snapshot s memory next after key :
 memory_buffered_next size ins snapshot s memory=Some(next,after) ->
 (forall r,In r (memory_write_names ins) -> register_key r<>key) ->
 loop_registers(order_core next) key=loop_registers(order_core s) key.
Proof.
 unfold memory_buffered_next. destruct (word_memory_instruction_admitted ins); [|discriminate].
 destruct (checked_word_index _ _ _); [|discriminate].
 destruct (word_memory_effect_of ins) eqn:He; intros H Hkey; inversion H; subst; [|reflexivity].
 cbn. unfold register_write. destruct (Nat.eqb key (register_key destination)) eqn:Heq; [|reflexivity].
 apply Nat.eqb_eq in Heq; exfalso; apply (Hkey destination); [unfold memory_write_names;rewrite He;left;reflexivity|symmetry;exact Heq].
Qed.
Theorem memory_buffered_preserves_other_operands size writer reader snapshot current memory next after reader_snapshot :
 memory_buffered_next size writer snapshot current memory=Some(next,after) ->
 memory_operand_agreement reader reader_snapshot current ->
 (forall w r,In w (memory_write_names writer) -> In r (memory_read_names reader) -> register_key w<>register_key r) ->
 memory_operand_agreement reader reader_snapshot next.
Proof.
 intros Hstep Hagree Hdisjoint r Hin. rewrite (Hagree r Hin).
 unfold register_read; symmetry. eapply memory_buffered_unwritten; [exact Hstep|].
 intros w Hw; apply Hdisjoint; assumption.
Qed.
