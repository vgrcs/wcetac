(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Every computed unit-history partition has a natural block representation.
   The representation and dense occurrence IDs are derived, not supplied. *)
From Stdlib Require Import List Arith ZArith Lia QArith.
From WcetProof Require Import LRHistory RoundRobinResource RoundRobinOwnerArrival
  RoundRobinComposition RoundRobinPartitionExecution.
Import ListNotations.
Local Open Scope nat_scope.

Lemma rr_unit_sublist_shape source requests :
  (forall r, In r requests -> In r (map rr_unit_history_request source)) ->
  exists arrivals, requests = map rr_unit_history_request arrivals.
Proof.
  induction requests as [|r rest IH]; intros H; [exists []; reflexivity|].
  destruct (in_map_iff rr_unit_history_request source r) as [Hforward _].
  destruct (Hforward (H r (or_introl eq_refl))) as [a [Ea Ha]].
  destruct (IH ltac:(intros q Hq; apply H; right; exact Hq)) as [arrivals E].
  exists (a::arrivals); simpl; rewrite Ea,E; reflexivity.
Qed.

Lemma rr_computed_unit_period_shape rho source p :
  In p (lr_history_partition rho (map rr_unit_history_request source)) ->
  exists base arrivals, p = LRHistoryPeriod (rr_qnat base) (map rr_unit_history_request arrivals).
Proof.
  intros Hin.
  pose proof (lr_history_partition_virtual rho (map rr_unit_history_request source)) as Hv.
  apply Forall_forall with (x:=p) in Hv; [|exact Hin].
  destruct (rr_unit_sublist_shape source (lr_period_requests p)) as [arrivals Ea].
  - intros r Hr. rewrite <- (lr_history_partition_exact rho (map rr_unit_history_request source)).
    apply in_concat. exists (lr_period_requests p); split; [apply in_map; exact Hin|exact Hr].
  - destruct (lr_virtual_period_first_request rho p Hv) as [first [rest [Efirst Ebase]]].
    destruct arrivals as [|a arrivals]; [rewrite Ea in Efirst; discriminate|].
    rewrite Ea in Efirst. injection Efirst as Ehead Etail.
    exists a,(a::arrivals). destruct p as [base requests]; simpl in *.
    rewrite Ea,Ebase, <- Ehead. reflexivity.
Qed.

Lemma rr_encode_periods periods :
  Forall (fun p => exists base arrivals,
    p = LRHistoryPeriod (rr_qnat base) (map rr_unit_history_request arrivals)) periods ->
  forall offset, exists blocks,
    map rr_block_history blocks = periods /\
    Forall (fun b => length (rr_block_ids b) = length (rr_block_arrivals b)) blocks /\
    concat (map rr_block_ids blocks) = seq offset (length (concat (map lr_period_requests periods))).
Proof.
  intros Hshape. induction Hshape as [|p periods Hshape Hshapes IH]; intros offset.
  - exists []; repeat split; constructor.
  - destruct Hshape as [base [arrivals ->]].
    destruct (IH (offset+length arrivals)) as [blocks [E [Hlength Hids]]].
    exists (RROwnerBlock base (seq offset (length arrivals)) arrivals::blocks).
    split; [simpl; rewrite E; reflexivity|]. split.
    + constructor; [simpl; apply length_seq|exact Hlength].
    + cbn [map concat rr_block_ids lr_period_requests].
      rewrite length_app,length_map, seq_app,Hids. reflexivity.
Qed.

Theorem rr_computed_unit_partition_encoding rho source :
  exists blocks,
    lr_history_partition rho (map rr_unit_history_request source) = map rr_block_history blocks /\
    Forall (fun b => length (rr_block_ids b) = length (rr_block_arrivals b)) blocks /\
    concat (map rr_block_ids blocks) = seq 0 (length source).
Proof.
  assert (Hshape : Forall (fun p => exists base arrivals,
    p = LRHistoryPeriod (rr_qnat base) (map rr_unit_history_request arrivals))
    (lr_history_partition rho (map rr_unit_history_request source))).
  { apply Forall_forall; intros p Hin. eapply rr_computed_unit_period_shape; exact Hin. }
  destruct (rr_encode_periods _ Hshape 0) as [blocks [E [Hl Hi]]].
  exists blocks. split; [symmetry; exact E|]. split; [exact Hl|].
  rewrite lr_history_partition_exact,length_map in Hi. exact Hi.
Qed.
Print Assumptions rr_computed_unit_partition_encoding.

Lemma rr_unit_history_injective a b : rr_unit_history_request a = rr_unit_history_request b -> a=b.
Proof.
  intros E. pose proof (f_equal lr_request_arrival E) as Ea.
  change (rr_qnat a = rr_qnat b) in Ea. unfold rr_qnat in Ea.
  injection Ea as Ez. lia.
Qed.
Lemma rr_unit_history_list_injective xs ys :
  map rr_unit_history_request xs = map rr_unit_history_request ys -> xs=ys.
Proof.
  revert ys. induction xs as [|x xs IH]; intros ys E; destruct ys; simpl in E; try discriminate;
    [reflexivity|]. injection E as Eh Et. assert (Hhead : x=n) by lia.
  rewrite Hhead,(IH _ Et); reflexivity.
Qed.
Lemma rr_block_request_flatten blocks :
  rr_blocks_requests blocks = map (fun a => (a,1)) (concat (map rr_block_arrivals blocks)).
Proof. induction blocks; simpl; [reflexivity|]. unfold rr_blocks_requests in *; simpl in *.
  rewrite map_app. rewrite IHblocks. reflexivity. Qed.

Theorem rr_unit_encoded_requests population source blocks :
  lr_history_partition (1/rr_qnat population) (map rr_unit_history_request source) = map rr_block_history blocks ->
  rr_blocks_requests blocks = map (fun a => (a,1)) source.
Proof.
  intros E. pose proof (rr_partition_preserves_request_sequence population _ blocks E) as Hsource.
  apply rr_unit_history_list_injective in Hsource.
  rewrite rr_block_request_flatten, <- Hsource; reflexivity.
Qed.
Print Assumptions rr_unit_encoded_requests.
