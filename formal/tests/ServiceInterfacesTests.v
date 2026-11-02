(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Existence is a separate service premise. A representation function by
   itself cannot prove that a request has a completion event. *)
From Stdlib Require Import QArith Lqa.
From WcetProof Require Import ServiceInterfaces.
Local Open Scope Q_scope.

Definition si_absent_completion : pending_service_interface unit unit :=
  {| pending_service_contract := fun _ => True;
     pending_service_deadline := fun _ => 1;
     pending_service_completed := fun _ _ => False;
     pending_service_completion_time := fun _ => 0 |}.

Example si_no_pending_law_without_completion :
  ~ pending_service_laws si_absent_completion.
Proof.
  intros Hlaw.
  destruct (pending_service_progress Hlaw tt I) as [completion [Hcomplete _]].
  exact Hcomplete.
Qed.

Definition si_late_completion : pending_service_interface unit unit :=
  {| pending_service_contract := fun _ => True;
     pending_service_deadline := fun _ => 1;
     pending_service_completed := fun _ _ => True;
     pending_service_completion_time := fun _ => 2 |}.

Example si_existence_alone_does_not_establish_deadline :
  (exists completion, pending_service_completed si_late_completion tt completion) /\
  ~ pending_service_laws si_late_completion.
Proof.
  split; [exists tt; exact I|]. intros Hlaw.
  destruct (pending_service_progress Hlaw tt I) as [completion [_ Hdeadline]].
  change (2 <= 1) in Hdeadline. lra.
Qed.
