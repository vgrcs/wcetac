(* SPDX-License-Identifier: BSD-3-Clause
   Timing observations are model-specific; generic composition does not assume
   a fixed response bound or identify actual response with an envelope increment. *)
From Stdlib Require Import List QArith Lqa.
From WcetProof Require Import ServiceInterfaces.
Import ListNotations.
Local Open Scope Q_scope.
Set Implicit Arguments.

Record service_timing (Model State Event : Type) := {
 timing_admitted : Model -> Prop;
 timing_step : Model -> State -> Event -> State -> Prop;
 timing_clock : State -> Q;
 timing_charge : Model -> State -> Event -> State -> Q
}.
Record service_timing_laws {M S E} (t : service_timing M S E) : Prop := {
 timing_charge_covers : forall m s e s', timing_admitted t m ->
   timing_step t m s e s' ->
   timing_clock t s' - timing_clock t s <= timing_charge t m s e s'
}.
Inductive service_timed_trace {M S E} (t : service_timing M S E) (m:M) : S -> Q -> S -> Prop :=
| ServiceTraceNil s : service_timed_trace t m s 0 s
| ServiceTraceCons s e middle rest finish :
 timing_step t m s e middle -> service_timed_trace t m middle rest finish ->
 service_timed_trace t m s (timing_charge t m s e middle + rest) finish.
Theorem service_timing_telescopes {M S E} (t:service_timing M S E)
 (laws:service_timing_laws t) m before charged after :
 timing_admitted t m -> service_timed_trace t m before charged after ->
 timing_clock t after - timing_clock t before <= charged.
Proof.
 intros Had Htrace; induction Htrace; [lra|].
 pose proof (timing_charge_covers laws m s e middle Had H); lra.
Qed.
Theorem service_timing_bound {M S E} (t:service_timing M S E)
 (laws:service_timing_laws t) m before charged after bound :
 timing_admitted t m -> service_timed_trace t m before charged after ->
 charged <= bound -> timing_clock t after - timing_clock t before <= bound.
Proof. intros Had Htrace Hb; pose proof (service_timing_telescopes laws Had Htrace); lra. Qed.
Print Assumptions service_timing_telescopes.
Print Assumptions service_timing_bound.
