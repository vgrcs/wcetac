(* SPDX-License-Identifier: BSD-3-Clause
   Register intervals with separate alternatives for the stored zero flag.
   CMP splits the value, so branch filtering needs no stale projection map. *)
From Stdlib Require Import List ZArith Bool Lia.
From WcetProof Require Import RegisterIdentity Word32 AssemblyValueSemantics.
Import ListNotations.
Open Scope Z_scope.

Record value_state := ValueState {
  value_pc : Z;
  value_registers : register_file signed_interval;
  value_zero : bool
}.
Definition value_gamma a s :=
  loop_pc s = value_pc a /\ loop_zero s = value_zero a /\
  forall k, (k < 15)%nat -> interval_gamma (value_registers a k) (loop_registers s k).

Definition value_top := SignedInterval word_minimum word_maximum.
Definition value_shift (a : signed_interval) k :=
  match machine_range (interval_lower a+k) (interval_upper a+k) with
  | Some b => b | None => value_top end.
Lemma value_shift_sound a k x : interval_gamma a x ->
  interval_gamma (value_shift a k) (word_wrap (x+k)).
Proof.
  intro H; unfold value_shift.
  destruct (machine_range (interval_lower a+k) (interval_upper a+k)) eqn:E.
  - eapply machine_range_contains; [exact E|unfold interval_gamma in H; lia].
  - unfold interval_gamma, value_top; cbn; split; apply word_wrap_range.
Qed.



Definition value_clip a lo hi :=
  let l := Z.max (interval_lower a) lo in
  let h := Z.min (interval_upper a) hi in
  if l <=? h then Some (SignedInterval l h) else None.
Lemma value_clip_sound a lo hi x : interval_gamma a x -> lo <= x <= hi ->
  exists b, value_clip a lo hi = Some b /\ interval_gamma b x.
Proof.
  intros [Hw Ha] Hb; unfold value_clip.
  assert (Hl : Z.max (interval_lower a) lo <= x) by (apply Z.max_lub; lia).
  assert (Hh : x <= Z.min (interval_upper a) hi) by (apply Z.min_glb; lia).
  assert (E : (Z.max (interval_lower a) lo <=? Z.min (interval_upper a) hi) = true) by (apply Z.leb_le; lia).
  rewrite E.
  eexists; split; [reflexivity|]; split; cbn; auto.
Qed.

Definition value_compare_case a r z lo hi :=
  match value_clip (register_read (value_registers a) r) lo hi with
  | None => []
  | Some b => [ValueState (value_pc a+4)
      (register_write (value_registers a) r b) z]
  end.
Definition value_successors program a : option (list value_state) :=
  match program (value_pc a) with
  | Some (LoopAdd rd rn k) => if loop_regular rd && loop_regular rn then
      Some [ValueState (value_pc a+4)
        (register_write (value_registers a) rd
          (value_shift (register_read (value_registers a) rn) k)) (value_zero a)]
      else None
  | Some (LoopSub rd rn k) => if loop_regular rd && loop_regular rn then
      Some [ValueState (value_pc a+4)
        (register_write (value_registers a) rd
          (value_shift (register_read (value_registers a) rn) (-k))) (value_zero a)]
      else None
  | Some (LoopCompareZero rn) => if loop_regular rn then
      Some (value_compare_case a rn true 0 0 ++
            value_compare_case a rn false word_minimum (-1) ++
            value_compare_case a rn false 1 word_maximum)
      else None
  | Some (LoopBranchNE target) =>
      Some [ValueState (if value_zero a then value_pc a+4 else target)
        (value_registers a) (value_zero a)]
  | Some (LoopCompareImmediate rn k) => if loop_regular rn then
      let v := word_wrap k in
      Some (value_compare_case a rn true v v ++
            value_compare_case a rn false word_minimum (v-1) ++
            value_compare_case a rn false (v+1) word_maximum) else None
  | Some (LoopBranchEQ target) =>
      Some [ValueState (if value_zero a then target else value_pc a+4)
        (value_registers a) (value_zero a)]
  | None => None end.

Lemma value_write_sound a s rd b v p z :
  value_gamma a s -> interval_gamma b v ->
  value_gamma (ValueState p (register_write (value_registers a) rd b) z)
    (LoopState p (register_write (loop_registers s) rd v) z).
Proof.
  intros [_ [_ H]] Hv; split; [reflexivity|]; split; [reflexivity|].
  intros k Hk; unfold register_write; cbn.
  destruct (Nat.eqb k (register_key rd)); auto.
Qed.

Lemma value_compare_covered a s rn z lo hi :
  value_gamma a s -> loop_regular rn = true ->
  lo <= register_read (loop_registers s) rn <= hi ->
  exists b, In b (value_compare_case a rn z lo hi) /\
    value_gamma b (LoopState (loop_pc s+4) (loop_registers s) z).
Proof.
  intros H Hr Hrange; destruct H as [Hp [Hz Hregs]].
  unfold loop_regular in Hr; apply Nat.ltb_lt in Hr.
  destruct (value_clip_sound _ _ _ _ (Hregs _ Hr) Hrange) as [b [Hb Hx]].
  unfold value_compare_case, register_read in *; rewrite Hb.
  eexists; split; [left; reflexivity|].
  split; cbn; [lia|]; split; [reflexivity|].
  intros k Hk; unfold register_write.
  destruct (Nat.eqb k (register_key rn)) eqn:E; [apply Nat.eqb_eq in E; subst; exact Hx|auto].
Qed.

Theorem value_successors_sound program a s t outputs :
  value_gamma a s -> value_successors program a = Some outputs ->
  loop_step program s t -> exists b, In b outputs /\ value_gamma b t.
Proof.
  intros H Hout Hstep; destruct H as [Hp [Hz Hregs]].
  assert (Hg : value_gamma a s) by (split; [exact Hp|]; split; assumption).
  unfold value_successors in Hout; unfold loop_step, loop_next in Hstep.
  rewrite Hp in Hstep.
  destruct (program (value_pc a)) as [ins|] eqn:E; [|discriminate].
  destruct ins as [rd rn k|rd rn k|rn|target|rn k|target].
  - destruct (loop_regular rd && loop_regular rn) eqn:Hr; [|discriminate].
    inversion Hout; subst outputs; inversion Hstep; subst t.
    eexists; split; [left; reflexivity|]. rewrite Hz.
    apply value_write_sound; [exact Hg|]. apply value_shift_sound.
    apply Hregs. apply andb_true_iff in Hr as [_ Hr]; now unfold loop_regular in Hr; apply Nat.ltb_lt in Hr.
  - destruct (loop_regular rd && loop_regular rn) eqn:Hr; [|discriminate].
    inversion Hout; subst outputs; inversion Hstep; subst t.
    eexists; split; [left; reflexivity|]. rewrite Hz.
    apply value_write_sound; [exact Hg|]. replace (register_read (loop_registers s) rn-k)
      with (register_read (loop_registers s) rn + -k) by lia.
    apply value_shift_sound. apply Hregs.
    apply andb_true_iff in Hr as [_ Hr]; now unfold loop_regular in Hr; apply Nat.ltb_lt in Hr.
  - destruct (loop_regular rn) eqn:Hr; [|discriminate].
    inversion Hout; subst outputs; inversion Hstep; subst t.
    destruct (Z.eqb (register_read (loop_registers s) rn) 0) eqn:Hzero.
    + apply Z.eqb_eq in Hzero.
      destruct (value_compare_covered a s rn true 0 0 Hg Hr ltac:(lia)) as [b [Hb Hb']].
      exists b; split; [apply in_or_app; left; exact Hb|now rewrite Hp in Hb'].
    + apply Z.eqb_neq in Hzero.
      pose proof (Hregs (register_key rn) (proj1 (Nat.ltb_lt _ _) Hr)) as [Hw _].
      destruct (Z_lt_ge_dec (register_read (loop_registers s) rn) 0).
      * destruct (value_compare_covered a s rn false word_minimum (-1) Hg Hr ltac:(unfold register_read in *; lia)) as [b [Hb Hb']].
        exists b; split; [apply in_or_app; right; apply in_or_app; left; exact Hb|now rewrite Hp in Hb'].
      * destruct (value_compare_covered a s rn false 1 word_maximum Hg Hr ltac:(unfold register_read in *; lia)) as [b [Hb Hb']].
        exists b; split; [apply in_or_app; right; apply in_or_app; right; exact Hb|now rewrite Hp in Hb'].
  - inversion Hout; subst outputs; inversion Hstep; subst t.
    eexists; split; [left; reflexivity|].
    split; cbn; [now rewrite Hz|]; split; cbn; auto.
  - destruct (loop_regular rn) eqn:Hr; [|discriminate].
    inversion Hout; subst outputs; inversion Hstep; subst t.
    destruct (Z.eqb (register_read (loop_registers s) rn) (word_wrap k)) eqn:Heq.
    + apply Z.eqb_eq in Heq.
      destruct (value_compare_covered a s rn true (word_wrap k) (word_wrap k) Hg Hr ltac:(lia)) as [b [Hb Hb']].
      exists b; split; [apply in_or_app; left; exact Hb|now rewrite Hp in Hb'].
    + apply Z.eqb_neq in Heq.
      pose proof (Hregs (register_key rn) (proj1 (Nat.ltb_lt _ _) Hr)) as [Hw _].
      destruct (Z_lt_ge_dec (register_read (loop_registers s) rn) (word_wrap k)).
      * destruct (value_compare_covered a s rn false word_minimum (word_wrap k-1) Hg Hr ltac:(unfold register_read in *; lia)) as [b [Hb Hb']].
        exists b; split; [apply in_or_app; right; apply in_or_app; left; exact Hb|now rewrite Hp in Hb'].
      * destruct (value_compare_covered a s rn false (word_wrap k+1) word_maximum Hg Hr ltac:(unfold register_read in *; lia)) as [b [Hb Hb']].
        exists b; split; [apply in_or_app; right; apply in_or_app; right; exact Hb|now rewrite Hp in Hb'].
  - inversion Hout; subst outputs; inversion Hstep; subst t.
    eexists; split; [left; reflexivity|].
    split; cbn; [now rewrite Hz|]; split; cbn; auto.

Qed.

Theorem value_successors_progress program a s outputs :
  value_gamma a s -> value_successors program a = Some outputs ->
  exists t, loop_step program s t.
Proof.
  intros [Hp _] Ho; unfold value_successors in Ho; unfold loop_step, loop_next.
  rewrite Hp; destruct (program (value_pc a)) as [ins|]; [|discriminate].
  destruct ins as [rd rn k|rd rn k|rn|target|rn k|target].
  - destruct (loop_regular rd && loop_regular rn); [eexists; reflexivity|discriminate].
  - destruct (loop_regular rd && loop_regular rn); [eexists; reflexivity|discriminate].
  - destruct (loop_regular rn); [eexists; reflexivity|discriminate].
  - eexists; reflexivity.
  - destruct (loop_regular rn); [eexists; reflexivity|discriminate].
  - eexists; reflexivity.

Qed.
