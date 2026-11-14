(* SPDX-License-Identifier: BSD-3-Clause
   Sequential architectural semantics shared by value and count proofs.
   No timing, cache, pipeline or traversal-count state. *)
From Stdlib Require Import ZArith Bool.
From WcetProof Require Import RegisterIdentity Word32.
Open Scope Z_scope.

Inductive loop_instruction :=
| LoopAdd (destination source : register_name) (immediate : Z)
| LoopSub (destination source : register_name) (immediate : Z)
| LoopCompareZero (source : register_name)
| LoopBranchNE (target : Z)
| LoopCompareImmediate (source : register_name) (immediate : Z)
| LoopBranchEQ (target : Z).

Definition loop_compare_instruction r k :=
  if k =? 0 then LoopCompareZero r else LoopCompareImmediate r k.

Record loop_state := LoopState {
  loop_pc : Z;
  loop_registers : register_file Z;
  loop_zero : bool
}.
Definition loop_program := Z -> option loop_instruction.
Definition loop_regular r := (register_key r <? 15)%nat.
Definition loop_next (program : loop_program) (s : loop_state) : option loop_state :=
  let p := loop_pc s in let r := loop_registers s in let z := loop_zero s in
  match program p with
  | Some (LoopAdd rd rn k) => if loop_regular rd && loop_regular rn then
      Some (LoopState (p+4) (register_write r rd (word_wrap (register_read r rn+k))) z)
      else None
  | Some (LoopSub rd rn k) => if loop_regular rd && loop_regular rn then
      Some (LoopState (p+4) (register_write r rd (word_wrap (register_read r rn-k))) z)
      else None
  | Some (LoopCompareZero rn) => if loop_regular rn then
      Some (LoopState (p+4) r (Z.eqb (register_read r rn) 0)) else None
  | Some (LoopBranchNE target) =>
      Some (LoopState (if z then p+4 else target) r z)
  | Some (LoopCompareImmediate rn k) => if loop_regular rn then
      Some (LoopState (p+4) r (Z.eqb (register_read r rn) (word_wrap k))) else None
  | Some (LoopBranchEQ target) =>
      Some (LoopState (if z then target else p+4) r z)
  | None => None end.
Definition loop_step program s t := loop_next program s = Some t.
