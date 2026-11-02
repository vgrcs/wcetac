(* SPDX-License-Identifier: BSD-3-Clause
   Seeded startup event words and exact first-retirement rounds. These tests
   are residual scheduling witnesses, not full timing or LR certificates. *)
From Stdlib Require Import List Bool Arith Lia.
From WcetProof Require Import MachineRoundCore MachineResidualSchedule
  MachineResidualStartup PipelinePrefix.
Import ListNotations.
Local Open Scope nat_scope.

Definition startup_no_resources (_ : nat) : list nat := [].
Definition startup_shared_resource (_ : nat) := [0].

Example startup_admission_covers_full_ordered_seed :
  residual_startup_phases_admitted [RoundMEM;RoundEX;RoundDI] = true.
Proof. reflexivity. Qed.

Example startup_invalid_representation_is_excluded :
  residual_startup_phases_admitted [] = false /\
  residual_startup_phases_admitted [RoundDI;RoundMEM] = false /\
  residual_startup_phases_admitted [RoundMissFI;RoundMissFI] = false /\
  residual_startup_phases_admitted [RoundMEM;RoundMEM] = false /\
  residual_startup_phases_admitted [RoundDI;RoundDI;RoundDI;RoundDI] = false.
Proof. repeat split; reflexivity. Qed.

Example startup_sole_mem_two_free_slots :
  residual_startup_word startup_no_resources 3 [false;false;false;false] 0 [RoundMEM] =
    [PipelineFetch 1;PipelineRetire 0].
Proof. reflexivity. Qed.

Example startup_ex_fills_both_slots_before_retirement :
  residual_startup_word startup_shared_resource 3 [true;false;true;false] 0 [RoundEX] =
    [PipelineFetch 1;PipelineFetch 2;PipelineRetire 0].
Proof. reflexivity. Qed.

Example startup_full_seed_retires_without_fetch :
  residual_startup_word startup_no_resources 10 [false;false;false;false] 7
    [RoundMEM;RoundEX;RoundDI] = [PipelineRetire 7].
Proof. reflexivity. Qed.

Example startup_fi_retirement_has_no_fictitious_past :
  map residual_retires
    (residual_source_prefix startup_shared_resource 3 [true;true;true;true]
      (MachineResidualState [(0,RoundMissFI)] 1)) = [ []; []; []; [0] ].
Proof. reflexivity. Qed.

Example startup_younger_dependency_remains_reserved :
  map residual_decode
    (residual_source_prefix startup_shared_resource 3 [false;false]
      (MachineResidualState [(0,RoundEX);(1,RoundDI)] 2)) = [None;None] /\
  residual_startup_word startup_shared_resource 3 [false;false;true;true] 0
    [RoundEX;RoundDI] = [PipelineFetch 2;PipelineRetire 0].
Proof. split; reflexivity. Qed.

Example startup_cache_and_resource_choices_do_not_determine_word
    first second a b c d e f g h :
  residual_startup_word first 50 [a;b;c;d] 42 [RoundDI;RoundDI] =
  residual_startup_word second 60 [e;f;g;h] 42 [RoundDI;RoundDI].
Proof. apply residual_startup_word_independent; [reflexivity|cbn [residual_startup_fetches residual_startup_rounds length Nat.sub Nat.min]; lia|cbn [residual_startup_fetches residual_startup_rounds length Nat.sub Nat.min]; lia]. Qed.

Example startup_insufficient_source_changes_the_word :
  residual_startup_word startup_no_resources 1 [false;false;false;false] 0 [RoundMEM] =
    [PipelineRetire 0] /\
  ~ (0 + length [RoundMEM] + residual_startup_fetches [RoundMEM] <= 1).
Proof. split; [reflexivity|cbn [residual_startup_fetches residual_startup_rounds length Nat.sub Nat.min]; lia]. Qed.

Print Assumptions startup_cache_and_resource_choices_do_not_determine_word.
