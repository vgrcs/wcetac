(* SPDX-License-Identifier: BSD-3-Clause
   Canonical successor coordinates, derived from transition equivariance. *)
From Stdlib Require Import List Bool Arith ZArith Lia.
From WcetProof Require Import RegisterIdentity MachineOwnership MachineRoundCore
 MachineOccurrenceNames MachineOccurrenceArbitration MachineOccurrenceTransition
 CollectingNormalized CfgRound CfgOccurrenceNames CfgFreshness.
Import ListNotations.
Set Implicit Arguments.

Lemma cfg_rename_identity core : round_rename_core (fun n=>n) core = core.
Proof.
 destruct core as [r pc [a b c] fresh request cache service]; unfold round_rename_core,round_rename_slots; simpl.
 destruct a as [reuse|[occ seq phase operands results saved]],
 b as [reuse'|[occ' seq' phase' operands' results' saved']],
 c as [reuse''|[occ'' seq'' phase'' operands'' results'' saved'']];
 try destruct occ; try destruct occ'; try destruct occ''; reflexivity.
Qed.
Lemma cfg_rename_core_compose f g core :
 round_rename_core f (round_rename_core g core) = round_rename_core (fun n=>f (g n)) core.
Proof.
 destruct core as [r pc [a b c] fresh request cache service];
 destruct a,b,c; reflexivity.
Qed.
Lemma cfg_rename_support f core :
 round_naming_support (round_rename_core f core) = map f (round_naming_support core).
Proof.
 unfold round_naming_support,round_live_names; cbn [round_rename_core round_core_next_issue round_core_slots].
 rewrite cfg_rename_slot_list. cbn [map]. f_equal.
 induction (machine_round_slot_list (round_core_slots core)) as [|slot rest IH]; simpl; auto.
 destruct slot; simpl; rewrite IH; reflexivity.
Qed.
Lemma cfg_rank_map f names n :
 (forall i j, In i names -> In j names -> (i < j)%nat -> (f i < f j)%nat) ->
 In n names -> occurrence_rank (map f names) (f n) = occurrence_rank names n.
Proof.
 intros Ho Hn.
 assert (Htest:forall i,In i names -> (f i <? f n)%nat=(i <? n)%nat).
 { intros i Hi. destruct (Nat.lt_ge_cases i n) as [Hlt|Hge].
   - pose proof (Ho i n Hi Hn Hlt) as Hf. apply Nat.ltb_lt in Hlt,Hf. now rewrite Hlt,Hf.
   - assert (Hf:(f n <= f i)%nat).
     { destruct (Nat.eq_dec i n); [subst; lia|pose proof (Ho n i Hn Hi ltac:(lia)); lia]. }
     apply Nat.ltb_ge in Hge,Hf. now rewrite Hge,Hf. }
 clear Ho Hn. unfold occurrence_rank. induction names as [|i rest IH]; simpl; auto.
 rewrite Htest by now left. destruct (i <? n)%nat; simpl; rewrite IH; auto; intros; apply Htest; now right.
Qed.
Theorem cfg_normalize_rename f core : round_name_order f core ->
 round_normalize_names (round_rename_core f core) = round_normalize_names core.
Proof.
 intro Ho. unfold round_normalize_names. rewrite cfg_rename_core_compose.
 apply cfg_rename_core_ext. intros n Hin.
 unfold round_canonical_names. rewrite cfg_rename_support. now apply cfg_rank_map.
Qed.

(* A map fixing all input names and the next fresh name can only change
   irrelevant names. Equivariance then implies no output name is invented. *)
Definition cfg_successor_support core := S (round_core_next_issue core) :: round_naming_support core.
Definition cfg_separate_names core n :=
 if existsb (Nat.eqb n) (cfg_successor_support core) then n else S n.
Lemma cfg_separate_fixed core n : In n (cfg_successor_support core) -> cfg_separate_names core n = n.
Proof.
 intro Hin. unfold cfg_separate_names. assert (E:existsb (Nat.eqb n) (cfg_successor_support core)=true).
 { apply existsb_exists. exists n. split; auto. apply Nat.eqb_refl. }
 now rewrite E.
Qed.
Lemma cfg_renamed_support_fixed f core : round_rename_core f core = core ->
 forall n,In n (round_naming_support core) -> f n=n.
Proof.
 intro Heq. assert (E:map f (round_naming_support core)=round_naming_support core).
 { rewrite <- cfg_rename_support,Heq. reflexivity. }
 clear Heq. induction (round_naming_support core) as [|head rest IH]; intros n Hin; [contradiction|].
 inversion E as [[Ehead Etail]]. destruct Hin as [<-|Hin]; auto.
Qed.
Theorem cfg_prepare_name_support program parameters state core next prepared :
 cfg_prepare program parameters state core = RoundCoreSuccess (next,prepared) ->
 forall n,In n (round_naming_support (machine_round_prepared_after prepared)) ->
 In n (cfg_successor_support core).
Proof.
 intro Hstep. set (f:=cfg_separate_names core).
 assert (Hfix:forall n,In n (round_naming_support core) -> f n=n).
 { intros n Hin. apply cfg_separate_fixed. now right. }
 assert (Horder:round_name_order f core).
 { intros i j Hi Hj Hlt. rewrite (Hfix i Hi),(Hfix j Hj). exact Hlt. }
 assert (Hfresh:f (S (round_core_next_issue core))=S (f (round_core_next_issue core))).
 { rewrite (Hfix _ (or_introl eq_refl)). apply cfg_separate_fixed. now left. }
 assert (Hcore:round_rename_core f core=core).
 { transitivity (round_rename_core (fun n=>n) core); [apply cfg_rename_core_ext; exact Hfix|apply cfg_rename_identity]. }
 pose proof (@cfg_rename_prepare program parameters f state core Horder Hfresh) as E.
 rewrite Hcore,Hstep in E. cbn [round_result_map fst snd] in E.
 assert (Hafter:round_rename_core f (machine_round_prepared_after prepared)=machine_round_prepared_after prepared).
 { injection E as E. exact (f_equal machine_round_prepared_after (eq_sym E)). }
 intros n Hin. pose proof (cfg_renamed_support_fixed Hafter Hin) as Hn.
 unfold f,cfg_separate_names in Hn.
 destruct (existsb (Nat.eqb n) (cfg_successor_support core)) eqn:Hmem; [|lia].
 apply existsb_exists in Hmem as [m [Hm Heq]]. apply Nat.eqb_eq in Heq; now subst m.
Qed.
Theorem cfg_normalized_successor program parameters state core next prepared :
 cfg_fresh core -> cfg_prepare program parameters state core = RoundCoreSuccess (next,prepared) ->
 exists normalized,
 cfg_prepare program parameters state (round_normalize_names core) = RoundCoreSuccess (next,normalized) /\
 round_normalize_names (machine_round_prepared_after normalized) =
 round_normalize_names (machine_round_prepared_after prepared).
Proof.
 intros Hfresh Hstep. set (extended:=round_extend_names (round_canonical_names core) (round_core_next_issue core)).
 exists (round_rename_prepared extended prepared). split.
 - rewrite cfg_normalize_prepare by (apply cfg_fresh_names; exact Hfresh).
   rewrite Hstep. reflexivity.
 - cbn [round_rename_prepared machine_round_prepared_after]. apply cfg_normalize_rename.
   intros i j Hi Hj Hlt. unfold extended.
   apply (round_extend_order (@round_canonical_order core) (proj1 (cfg_fresh_names core) Hfresh)); auto;
   eapply cfg_prepare_name_support; eauto.
Qed.
