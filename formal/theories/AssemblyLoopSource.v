(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Small source adapter for the standalone loop-bound experiment. Reuses the
   verified lexer/Menhir parser. Does not extend WCET certificate admission.
   The example's full parse/layout is checked by computation. General accepted-
   source correspondence for this subset is in AssemblySourceCorrespondence. *)
From Stdlib Require Import List String ZArith Bool.
From WcetProof Require Import AssemblySyntax AssemblyParse AssemblyLoopBounds.
From WcetProof Require Export AssemblyValueSource.
Import ListNotations.
Open Scope string_scope.
Open Scope Z_scope.

Definition countdown_source := "main:
loop:
    add r1, r1, #1
    sub r0, r0, #1
    cmp r0, #0
    bne loop
".
Definition countdown_code :=
  [(0,LoopAdd RegisterIdentity.R1 RegisterIdentity.R1 1);
   (4,LoopSub RegisterIdentity.R0 RegisterIdentity.R0 1);
   (8,LoopCompareZero RegisterIdentity.R0);(12,LoopBranchNE 0)].

Theorem countdown_source_loaded : loop_load_source countdown_source = Some countdown_code.
Proof. vm_compute; reflexivity. Qed.
Theorem countdown_source_image pc : loop_code_image countdown_code pc = countdown_program pc.
Proof. reflexivity. Qed.

(* This theorem binds the loop proof to the actual parsed source, not to an
   unrelated unrolled program. Source is fixed; bound and initial state are not. *)
Theorem countdown_source_prefix_bound code upper n registers zero t count length :
  loop_load_source countdown_source = Some code ->
  upper <= Word32.word_maximum -> 1<=n<=upper ->
  PotentialCount.counted_path (loop_step (loop_code_image code)) countdown_increment
    (countdown_initial n registers zero) t count length -> 0<=count<=n.
Proof.
  rewrite countdown_source_loaded; intros H Hu Hn Hp; inversion H; subst code.
  eapply countdown_all_prefix_bound; eauto.
Qed.

Theorem countdown_source_terminates code upper n registers zero :
  loop_load_source countdown_source = Some code ->
  upper <= Word32.word_maximum -> 1<=n<=upper -> exists t count length,
    PotentialCount.counted_path (loop_step (loop_code_image code)) countdown_increment
      (countdown_initial n registers zero) t count length /\
    countdown_terminal t /\ count=n.
Proof.
  rewrite countdown_source_loaded; intros H Hu Hn; inversion H; subst code.
  eapply countdown_terminates; eauto.
Qed.

Print Assumptions countdown_source_prefix_bound.
Print Assumptions countdown_source_terminates.
