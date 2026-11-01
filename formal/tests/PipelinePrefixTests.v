(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List Arith Lia.
From WcetProof Require Import PipelineSchedule PipelinePrefix.
Import ListNotations.

Definition prefix_warm_program := PipelineProgram (fun _ => false) (fun _ => []).
Definition prefix_cold_program := PipelineProgram (fun _ => true) (fun _ => []).
Definition prefix_warm_timing := PipelineTiming
  (fun i => nth i [0;1;2;4;5;6] 0)
  (fun i => nth i [1;2;3;5;6;7] 0)
  (fun i => nth i [3;4;5;7;8;9] 0).
Definition prefix_cold_timing := PipelineTiming
  (fun i => nth i [0;1;2;5;6;7] 0)
  (fun i => nth i [2;3;4;7;8;9] 0)
  (fun i => nth i [4;5;6;9;10;11] 0).

Ltac prefix_wait :=
  first [apply pipeline_wait_ready; vm_compute; reflexivity
        |apply pipeline_wait_blocked; [vm_compute; reflexivity|prefix_wait]].
Ltac prefix_cases i Hi :=
  assert (i=0 \/ i=1 \/ i=2 \/ i=3 \/ i=4 \/ i=5) as Hcases by lia;
  destruct Hcases as [Hcase|[Hcase|[Hcase|[Hcase|[Hcase|Hcase]]]]]; subst i.

Example prefix_warm_operational :
  pipeline_round_trace prefix_warm_program prefix_warm_timing 6.
Proof.
  constructor; intros i Hi; prefix_cases i Hi.
  all: try prefix_wait.
  all: apply pipeline_tail_exists.
Qed.
Example prefix_cold_operational :
  pipeline_round_trace prefix_cold_program prefix_cold_timing 6.
Proof.
  constructor; intros i Hi; prefix_cases i Hi.
  all: try prefix_wait.
  all: apply pipeline_tail_exists.
Qed.
Example prefix_different_finish_rounds :
  pipeline_retire prefix_warm_timing 0 <> pipeline_retire prefix_cold_timing 0.
Proof. vm_compute; discriminate. Qed.
Example prefix_first_retirement_word :
  pipeline_completed_word prefix_warm_timing 6 0 =
    [PipelineFetch 0;PipelineFetch 1;PipelineFetch 2;PipelineRetire 0].
Proof. vm_compute; reflexivity. Qed.
Example prefix_later_same_round_fetch_before_join :
  pipeline_completed_word prefix_warm_timing 6 1 =
    [PipelineFetch 0;PipelineFetch 1;PipelineFetch 2;PipelineRetire 0;
     PipelineFetch 3;PipelineRetire 1].
Proof. vm_compute; reflexivity. Qed.
Example prefix_cold_has_same_word :
  pipeline_completed_word prefix_cold_timing 6 1 =
  pipeline_completed_word prefix_warm_timing 6 1.
Proof.
  eapply pipeline_completed_word_independent;
    [apply prefix_cold_operational|apply prefix_warm_operational|lia].
Qed.
Example prefix_third_younger_next_round :
  pipeline_issue prefix_cold_timing 5 = pipeline_retire prefix_cold_timing 2 + 1.
Proof. apply (pipeline_third_younger_after_retirement prefix_cold_program prefix_cold_timing 6 prefix_cold_operational 2);
  lia. Qed.
Example prefix_available_image_truncation :
  pipeline_completed_word prefix_warm_timing 2 0 =
    [PipelineFetch 0;PipelineFetch 1;PipelineRetire 0].
Proof. vm_compute; reflexivity. Qed.
Example prefix_empty_segment : pipeline_chronological_word prefix_warm_timing 0 = [].
Proof. reflexivity. Qed.
Example prefix_completed_whole_segment :
  pipeline_completed_word prefix_warm_timing 6 5 =
    [PipelineFetch 0;PipelineFetch 1;PipelineFetch 2;PipelineRetire 0;
     PipelineFetch 3;PipelineRetire 1;PipelineFetch 4;PipelineRetire 2;
     PipelineFetch 5;PipelineRetire 3;PipelineRetire 4;PipelineRetire 5].
Proof. vm_compute; reflexivity. Qed.
Definition prefix_repeated_address event :=
  match event with PipelineFetch i => (true, i mod 2)
    | PipelineRetire i => (false, i) end.
Example prefix_repeated_addresses_preserved :
  map prefix_repeated_address (pipeline_completed_word prefix_warm_timing 6 0) =
  [(true,0);(true,1);(true,0);(false,0)].
Proof. vm_compute; reflexivity. Qed.
Example prefix_repeated_addresses_independent :
  map prefix_repeated_address (pipeline_completed_word prefix_warm_timing 6 4) =
  map prefix_repeated_address (pipeline_completed_word prefix_cold_timing 6 4).
Proof.
  eapply pipeline_completed_observations_independent;
    [apply prefix_warm_operational|apply prefix_cold_operational|lia].
Qed.
