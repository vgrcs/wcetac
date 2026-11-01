(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Exact LRU / conservative must-cache instantiation of the operational fetch
   product.  All generic cache-soundness premises are discharged by CacheLRU.
   Instruction values come from the same immutable image on both sides.

   This proves the age-map interpretation, not the concrete Haskell container
   implementation or alignment of separate pipeline schedules.  The shadow
   clock is the coordinated calculation along the actual event word.  Service
   transitions retain the service/ownership hypotheses of LRSemantics. *)
From Stdlib Require Import QArith List Lqa.
From WcetProof Require Import LRArithmetic LRService LRClock LRSemantics
  CacheLRU LRFetchSemantics LRFetchAlignment.
Import ListNotations.
Local Open Scope Q_scope.

Section LRUFetch.
Context {Address Value : Type}.
Variable address_eq_dec : forall x y : Address, {x=y}+{x<>y}.
Variable value_eq_dec : forall x y : Value, {x=y}+{x<>y}.
Variable capacity : nat.
Variable instruction : Address -> Value.

Definition lr_lru_step := @lr_fetch_step Address (@age_cache Address Value) (@age_cache Address Value)
  cache_hit (cache_concrete_access address_eq_dec capacity instruction).
Definition lr_lru_run := @lr_fetch_run Address (@age_cache Address Value) (@age_cache Address Value)
  cache_hit (cache_concrete_access address_eq_dec capacity instruction).
Definition lr_lru_shadow_step := @lr_fetch_shadow_step Address (@age_cache Address Value)
  cache_hit (cache_must_access address_eq_dec capacity instruction) (cache_must_join value_eq_dec).
Definition lr_lru_shadow_run := @lr_fetch_shadow_run Address (@age_cache Address Value)
  cache_hit (cache_must_access address_eq_dec capacity instruction) (cache_must_join value_eq_dec).
Definition lr_lru_covers := @lr_fetch_covers (@age_cache Address Value) (@age_cache Address Value)
  cache_contains.
Definition lr_lru_shadow_misses := @lr_fetch_shadow_misses Address (@age_cache Address Value)
  cache_hit (cache_must_access address_eq_dec capacity instruction) (cache_must_join value_eq_dec).
Definition lr_lru_boundary_admitted (event : @lr_fetch_event Address (@age_cache Address Value)) :=
  match event with
  | LRFetchRetire extra | LRFetchControl extra => cache_admitted capacity instruction extra
  | _ => True
  end.
Definition lr_lru_events_admitted events := Forall lr_lru_boundary_admitted events.

Theorem lr_lru_step_sound theta rho requestSize upperSize charge event before after shadow :
  0 <= theta -> 0 < rho -> 1 <= charge -> theta + upperSize/rho <= charge ->
  requestSize <= upperSize -> lr_lru_step theta rho requestSize event before after ->
  lr_lru_covers theta rho shadow before ->
  lr_lru_covers theta rho (lr_lru_shadow_step charge event shadow) after.
Proof.
  apply lr_fetch_step_sound.
  - exact cache_must_hit_sound.
  - exact (cache_must_access_contains address_eq_dec capacity instruction).
  - intros a c extra H. apply cache_join_contains_left, H.
Qed.
Theorem lr_lru_run_sound theta rho requestSize upperSize charge events before after shadow :
  0 <= theta -> 0 < rho -> 1 <= charge -> theta + upperSize/rho <= charge ->
  requestSize <= upperSize -> lr_lru_run theta rho requestSize events before after ->
  lr_lru_covers theta rho shadow before ->
  lr_lru_covers theta rho (lr_lru_shadow_run charge events shadow) after.
Proof.
  apply lr_fetch_run_sound.
  - exact cache_must_hit_sound.
  - exact (cache_must_access_contains address_eq_dec capacity instruction).
  - intros a c extra H. apply cache_join_contains_left, H.
Qed.

(* Different idle placement and additional logical rounds are permitted.
   The scheduler must still establish the ordered resource word and the
   logical-round inequality; neither premise asserts the LR timing bound. *)
Theorem lr_lru_retimed_run_sound theta rho requestSize upperSize charge
    actual calculated before after shadow :
  0 <= theta -> 0 < rho -> 1 <= charge -> theta + upperSize/rho <= charge ->
  requestSize <= upperSize -> lr_lru_run theta rho requestSize actual before after ->
  lr_lru_covers theta rho shadow before ->
  lr_fetch_resource_word actual = lr_fetch_resource_word calculated ->
  (lr_fetch_round_count actual <= lr_fetch_round_count calculated)%nat ->
  lr_lru_covers theta rho (lr_lru_shadow_run charge calculated shadow) after.
Proof.
  apply lr_fetch_retimed_run_sound.
  - exact cache_must_hit_sound.
  - exact (cache_must_access_contains address_eq_dec capacity instruction).
  - intros a c extra H. apply cache_join_contains_left, H.
Qed.
Corollary lr_lru_rounded_retimed_run_sound theta rho requestSize upperSize
    actual calculated before after shadow :
  0 <= theta -> 0 < rho -> requestSize <= upperSize ->
  lr_lru_run theta rho requestSize actual before after ->
  lr_lru_covers theta rho shadow before ->
  lr_fetch_resource_word actual = lr_fetch_resource_word calculated ->
  (lr_fetch_round_count actual <= lr_fetch_round_count calculated)%nat ->
  lr_lru_covers theta rho
    (lr_lru_shadow_run (inject_Z (lr_ceiling theta rho upperSize)) calculated shadow) after.
Proof.
  intros Htheta Hrate Hsize Hrun Hinitial Hword Hrounds.
  eapply lr_lru_retimed_run_sound; eauto.
  - apply lr_ceiling_at_least_one.
  - apply lr_ceiling_outward.
Qed.

Theorem lr_lru_step_concrete_admitted theta rho requestSize event before after :
  lr_lru_step theta rho requestSize event before after ->
  cache_admitted capacity instruction (lr_fetch_concrete_cache before) ->
  cache_admitted capacity instruction (lr_fetch_concrete_cache after).
Proof.
  intros Hstep Hadmit. inversion Hstep; subst; simpl; try assumption;
    apply cache_concrete_access_admitted; assumption.
Qed.
Theorem lr_lru_run_concrete_admitted theta rho requestSize events before after :
  lr_lru_run theta rho requestSize events before after ->
  cache_admitted capacity instruction (lr_fetch_concrete_cache before) ->
  cache_admitted capacity instruction (lr_fetch_concrete_cache after).
Proof.
  intros Hrun. induction Hrun; intros Hadmit; [exact Hadmit|].
  apply IHHrun. eapply lr_lru_step_concrete_admitted; eauto.
Qed.
Theorem lr_lru_shadow_step_admitted charge event shadow :
  lr_lru_boundary_admitted event ->
  cache_admitted capacity instruction (lr_fetch_shadow_cache shadow) ->
  cache_admitted capacity instruction (lr_fetch_shadow_cache (lr_lru_shadow_step charge event shadow)).
Proof.
  destruct event; simpl; intros Hextra Hadmit; try assumption.
  - apply cache_must_access_admitted, Hadmit.
  - apply cache_must_join_admitted; assumption.
  - apply cache_must_join_admitted; assumption.
Qed.
Theorem lr_lru_shadow_run_admitted charge events shadow :
  lr_lru_events_admitted events ->
  cache_admitted capacity instruction (lr_fetch_shadow_cache shadow) ->
  cache_admitted capacity instruction (lr_fetch_shadow_cache (lr_lru_shadow_run charge events shadow)).
Proof.
  intros Hevents. revert shadow. induction Hevents; intros shadow Hadmit; simpl; [exact Hadmit|].
  apply IHHevents. apply lr_lru_shadow_step_admitted; assumption.
Qed.

Definition lr_lru_cold theta := @lr_fetch_initial (@age_cache Address Value) theta cache_empty.
Definition lr_lru_cold_shadow := @lr_fetch_initial_shadow (@age_cache Address Value) cache_empty.
Theorem lr_lru_cold_admitted theta :
  cache_admitted capacity instruction (lr_fetch_concrete_cache (lr_lru_cold theta)) /\
  cache_admitted capacity instruction (lr_fetch_shadow_cache lr_lru_cold_shadow) /\
  lr_service_work_nonnegative (lr_fetch_service (lr_lru_cold theta)).
Proof.
  split; [apply cache_empty_admitted|]. split; [apply cache_empty_admitted|].
  apply lr_service_initial_work_nonnegative.
Qed.
Theorem lr_lru_cold_covers theta rho :
  lr_lru_covers theta rho lr_lru_cold_shadow (lr_lru_cold theta).
Proof. apply lr_fetch_initial_covers, cache_empty_contains. Qed.

Theorem lr_lru_run_instruction_immutable theta rho requestSize events before after
    charge shadow address :
  lr_lru_run theta rho requestSize events before after ->
  cache_admitted capacity instruction (lr_fetch_concrete_cache before) ->
  lr_lru_events_admitted events ->
  cache_admitted capacity instruction (lr_fetch_shadow_cache shadow) ->
  cache_read instruction (lr_fetch_concrete_cache after) address = instruction address /\
  cache_read instruction
    (lr_fetch_shadow_cache (lr_lru_shadow_run charge events shadow)) address = instruction address.
Proof.
  intros Hrun Hconcrete Hevents Hshadow. split; apply cache_read_immutable with (capacity:=capacity).
  - eapply lr_lru_run_concrete_admitted; eauto.
  - apply lr_lru_shadow_run_admitted; assumption.
Qed.

Theorem lr_lru_counted_bound theta rho requestSize upperSize charge events before after shadow :
  0 <= theta -> 0 < rho -> 1 <= charge -> theta + upperSize/rho <= charge ->
  requestSize <= upperSize -> lr_lru_run theta rho requestSize events before after ->
  lr_lru_covers theta rho shadow before ->
  lr_service_clock (lr_fetch_service after) <=
    lr_fetch_upper_clock shadow + lr_natQ (lr_fetch_round_count events) +
    (charge-1) * lr_natQ (lr_lru_shadow_misses (lr_fetch_shadow_cache shadow) events) /\
  lr_service_envelope theta rho (lr_fetch_service after) <=
    lr_fetch_upper_clock shadow + lr_natQ (lr_fetch_round_count events) +
    (charge-1) * lr_natQ (lr_lru_shadow_misses (lr_fetch_shadow_cache shadow) events).
Proof.
  apply lr_fetch_counted_bound.
  - exact cache_must_hit_sound.
  - exact (cache_must_access_contains address_eq_dec capacity instruction).
  - intros a c extra H. apply cache_join_contains_left, H.
Qed.
Corollary lr_lru_rounded_cold_bound theta rho requestSize upperSize events after :
  0 <= theta -> 0 < rho -> requestSize <= upperSize ->
  lr_lru_run theta rho requestSize events (lr_lru_cold theta) after ->
  lr_service_clock (lr_fetch_service after) <=
    lr_natQ (lr_fetch_round_count events) +
    (inject_Z (lr_ceiling theta rho upperSize)-1) * lr_natQ (lr_lru_shadow_misses cache_empty events) /\
  lr_service_envelope theta rho (lr_fetch_service after) <=
    lr_natQ (lr_fetch_round_count events) +
    (inject_Z (lr_ceiling theta rho upperSize)-1) * lr_natQ (lr_lru_shadow_misses cache_empty events).
Proof.
  intros Htheta Hrate Hsize Hrun.
  pose proof (lr_lru_counted_bound theta rho requestSize upperSize
    (inject_Z (lr_ceiling theta rho upperSize)) events (lr_lru_cold theta) after lr_lru_cold_shadow
    Htheta Hrate (lr_ceiling_at_least_one theta rho upperSize)
    (lr_ceiling_outward theta rho upperSize) Hsize Hrun (lr_lru_cold_covers theta rho)) as Hbound.
  destruct Hbound as [Hclock Henvelope]. simpl in Hclock, Henvelope. split; lra.
Qed.
End LRUFetch.

Print Assumptions lr_lru_run_sound.
Print Assumptions lr_lru_run_concrete_admitted.
Print Assumptions lr_lru_shadow_run_admitted.
Print Assumptions lr_lru_run_instruction_immutable.
Print Assumptions lr_lru_rounded_cold_bound.
Print Assumptions lr_lru_retimed_run_sound.
Print Assumptions lr_lru_rounded_retimed_run_sound.
