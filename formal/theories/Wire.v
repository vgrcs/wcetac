(* SPDX-License-Identifier: BSD-3-Clause *)
(* Versioned transport for COMPONENT evidence.  This format deliberately does
   not authorize a WCET result: source/ISA/pipeline instantiation is separate.
   Decimal decoding is performed by the extracted Stdlib parser; the runtime
   wrapper never supplies pre-decoded integers or rational denominators. *)
From Stdlib Require Import List String Ascii ZArith QArith DecimalString Bool Lia.
From WcetProof Require Import WireSize Count CountArray Flow FlowArray CountFlow CountFlowArray LRArithmetic.
Import ListNotations.
Local Open Scope Z_scope.

Definition wire_space (c : ascii) : bool :=
  existsb (Ascii.eqb c) (map ascii_of_nat [9; 10; 13; 32]%nat).

Fixpoint wire_words (input : string) (current : list ascii) : list string :=
  match input with
  | EmptyString => match current with
      | [] => [] | _ => [string_of_list_ascii (rev_append current [])] end
  | String c rest =>
      if wire_space c then
        match current with
        | [] => wire_words rest []
        | _ => string_of_list_ascii (rev_append current []) :: wire_words rest []
        end
      else wire_words rest (c :: current)
  end.

Definition wire_integer (s : string) : option Z :=
  option_map Z.of_int (DecimalString.NilZero.int_of_string s).

Fixpoint wire_integers (words : list string) : option (list Z) :=
  match words with
  | [] => Some []
  | word :: rest =>
      match wire_integer word, wire_integers rest with
      | Some x, Some xs => Some (x :: xs)
      | _, _ => None
      end
  end.

Definition parser (A : Type) := list Z -> option (A * list Z).
Definition pbind {A B} (p : parser A) (f : A -> parser B) : parser B :=
  fun input => match p input with
    | Some (value, rest) => f value rest | None => None end.
Definition preturn {A} (value : A) : parser A := fun input => Some (value,input).
Notation "'letp' x ':=' p 'in' q" := (pbind p (fun x => q))
  (at level 200, x binder, p at level 100, q at level 200).

Definition read_z : parser Z := fun input => match input with
  | [] => None | x :: rest => Some (x, rest) end.
Definition read_nat : parser nat :=
  letp x := read_z in
  fun rest => if Z.leb 0 x then Some (Z.to_nat x, rest) else None.

(* A declared container length cannot exceed the remaining encoded tokens.
   In particular, malformed input cannot cause allocation proportional to an
   arbitrary enormous integer.  Each encoded node has at least its rank. *)
Definition read_size_with_work (input:list Z) : option(nat*list Z)*nat :=
 match input with
 |[] => (None,1%nat)
 |x::rest => let '(enough,work):=wire_has_tokens_with_work x rest in
   (if Z.leb 0 x && enough then Some(Z.to_nat x,rest)else None,S work)
 end.
Definition read_size : parser nat := fun input=>fst(read_size_with_work input).

(* Exact compatibility with the previous suffix-length guard. *)
Theorem read_size_reference input : read_size input =
 (letp x := read_z in
  fun rest => if Z.leb 0 x && Z.leb x (Z.of_nat(List.length rest))
    then Some(Z.to_nat x,rest) else None) input.
Proof.
 unfold read_size,read_size_with_work,pbind,read_z;destruct input as[|x rest];[reflexivity|].
 destruct(wire_has_tokens_with_work x rest)as[ok work]eqn:Hw;cbn.
 pose proof(wire_has_tokens_spec x rest)as Hs;unfold wire_has_tokens in Hs;rewrite Hw in Hs;cbn in Hs.
 now rewrite Hs.
Qed.
Theorem read_size_work_input_bound input :
 (snd(read_size_with_work input)<=S(List.length input))%nat.
Proof.
 destruct input as[|x rest];[cbn;lia|].
 unfold read_size_with_work;destruct(wire_has_tokens_with_work x rest)as[ok work]eqn:Hw;cbn.
 pose proof(wire_has_tokens_work_input_bound x rest)as H;rewrite Hw in H;cbn in H;lia.
Qed.
Theorem read_size_work_success input count rest :
 read_size input=Some(count,rest) -> snd(read_size_with_work input)=(count+2)%nat.
Proof.
 destruct input as[|x tail];[discriminate|].
 rewrite read_size_reference;unfold pbind,read_z.
 destruct(Z.leb 0 x && Z.leb x(Z.of_nat(List.length tail)))eqn:Hrange;[|discriminate].
 apply andb_true_iff in Hrange as[Hn Hl];apply Z.leb_le in Hn,Hl.
 intro H;inversion H;subst count rest.
 unfold read_size_with_work;destruct(wire_has_tokens_with_work x tail)as[ok work]eqn:Hw;cbn.
 pose proof(wire_has_tokens_work_success x tail Hn Hl)as Hwork;rewrite Hw in Hwork;cbn in Hwork;lia.
Qed.

Definition read_q : parser Q :=
  letp numerator := read_z in
  letp denominator := read_z in
  fun rest => if Z.ltb 0 denominator
    then Some (Qmake numerator (Z.to_pos denominator), rest) else None.

Fixpoint read_many {A} (n : nat) (p : parser A) : parser (list A) :=
  match n with
  | O => preturn []
  | S k => letp x := p in letp xs := read_many k p in preturn (x :: xs)
  end.

Definition read_count_edge : parser count_edge :=
  letp source := read_nat in letp target := read_nat in letp dimension := read_z in
  fun rest =>
    if Z.eqb dimension (-1) then Some (CountEdge source target None, rest)
    else if Z.leb 0 dimension then
      Some (CountEdge source target (Some (Z.to_nat dimension)), rest)
    else None.

Definition read_flow_edge : parser flow_edge :=
  letp source := read_nat in letp target := read_nat in
  letp capacity := read_z in letp cost := read_z in
  preturn (FlowEdge source target capacity cost).

Record component_packet := {
  packet_theta : Q; packet_rho : Q;
  packet_counts : count_graph; packet_count_witness : count_witness;
  packet_ranks : list nat;
  packet_projection : list nat;
  packet_flow : flow_graph; packet_flow_witness : flow_witness
}.

Definition read_component_packet : parser component_packet :=
  letp magic := read_z in letp version := read_z in
  if Z.eqb magic 57434554 && Z.eqb version 2 then
  letp theta := read_q in letp rho := read_q in
  letp nodes := read_size in letp dimensions := read_size in
  letp entries_size := read_size in letp entries := read_many entries_size read_nat in
  letp transitions_size := read_size in
  letp transitions := read_many transitions_size read_count_edge in
  letp rows := read_many nodes (read_many dimensions read_z) in
  letp upper := read_many dimensions read_z in
  letp ranks := read_many nodes read_nat in
  letp projection := read_many nodes read_nat in
  letp vertices := read_size in letp entry := read_nat in letp exit := read_nat in
  letp edges_size := read_size in letp edges := read_many edges_size read_flow_edge in
  letp columns := read_many edges_size read_nat in
  letp primal := read_many edges_size read_q in
  letp potential := read_many vertices read_q in
  letp lower := read_many edges_size read_q in
  letp upper_flow := read_many edges_size read_q in letp claimed := read_q in
  preturn {| packet_theta := theta; packet_rho := rho;
    packet_counts := CountGraph nodes dimensions entries transitions;
    packet_count_witness := CountWitness rows upper; packet_ranks := ranks;
    packet_projection := projection;
    packet_flow := FlowGraph vertices entry exit edges;
    packet_flow_witness := FlowWitness columns primal potential lower upper_flow claimed |}
  else fun _ => None.

Definition decode_component_packet (input : string) : option component_packet :=
  match wire_integers (wire_words input []) with
  | None => None
  | Some numbers => match read_component_packet numbers with
      | Some (packet, []) => Some packet
      | _ => None end
  end.

Record component_result := {
  lr_valid : bool; counts_valid : bool; progress_valid : bool;
  count_flow_valid : bool; flow_valid : bool;
  count_visits : nat; control_visits : nat; count_flow_visits : nat; flow_edge_visits : nat
}.

Fixpoint wire_integer_list_equal (left right : list Z) : bool :=
  match left, right with
  | [], [] => true
  | x :: xs, y :: ys => Z.eqb x y && wire_integer_list_equal xs ys
  | _, _ => false
  end.

Lemma wire_integer_list_equal_spec left right :
  wire_integer_list_equal left right = true <-> left = right.
Proof.
  revert right; induction left as [|x xs IH]; intros [|y ys]; simpl.
  - tauto.
  - split; discriminate.
  - split; discriminate.
  - rewrite andb_true_iff, Z.eqb_eq, IH; split; [intros [-> ->]; reflexivity|].
    intro H; inversion H; auto.
Qed.

(* Numerical count capacities and optimization capacities have one identity.
   Program/CFG/counter interpretation is a separate semantic bridge. *)
Definition component_capacity_link (packet : component_packet) : bool :=
  Nat.eqb (count_dimensions (packet_counts packet)) (flow_size (packet_flow packet)) &&
  wire_integer_list_equal (count_upper (packet_count_witness packet))
    (map flow_capacity (flow_edges (packet_flow packet))).

Theorem component_capacity_link_spec packet : component_capacity_link packet = true ->
  count_dimensions (packet_counts packet) = flow_size (packet_flow packet) /\
  count_upper (packet_count_witness packet) = map flow_capacity (flow_edges (packet_flow packet)).
Proof.
  unfold component_capacity_link; rewrite andb_true_iff, Nat.eqb_eq, wire_integer_list_equal_spec.
  tauto.
Qed.

Definition check_components (packet : component_packet) : component_result :=
  let counts := check_count_indexed_with_work (packet_counts packet) (packet_count_witness packet) in
  let progress := check_epsilon_rank_indexed_with_work (packet_counts packet) (packet_ranks packet) in
  let projection := check_count_flow_indexed_with_work (packet_counts packet)
    (packet_flow packet) (packet_projection packet) in
  let flow := check_flow_indexed_with_work (packet_flow packet) (packet_flow_witness packet) in
  {| lr_valid := lr_contract_valid (packet_theta packet) (packet_rho packet);
     counts_valid := fst counts; progress_valid := fst progress;
     count_flow_valid := fst projection;
     flow_valid := component_capacity_link packet && fst flow;
     count_visits := snd counts; control_visits := snd progress;
     count_flow_visits := snd projection; flow_edge_visits := snd flow |}.

Definition components_valid (r : component_result) : bool :=
  lr_valid r && counts_valid r && progress_valid r && count_flow_valid r && flow_valid r.

Definition check_component_bytes (input : string) : option component_result :=
  option_map check_components (decode_component_packet input).

(* No hypothesis identifies this packet with output from a particular
   producer.  The consumer establishes each premise for arbitrary evidence. *)
Theorem accepted_component_checks packet :
  components_valid (check_components packet) = true ->
  lr_contract_valid (packet_theta packet) (packet_rho packet) = true /\
  check_count (packet_counts packet) (packet_count_witness packet) = true /\
  check_epsilon_rank (packet_counts packet) (packet_ranks packet) = true /\
  check_count_flow (packet_counts packet) (packet_flow packet) (packet_projection packet) = true /\
  check_flow_indexed (packet_flow packet) (packet_flow_witness packet) = true /\
  component_capacity_link packet = true.
Proof.
  unfold components_valid, check_components; simpl.
  rewrite check_count_indexed_with_work_refines,
    check_epsilon_rank_indexed_with_work_refines,
    check_count_flow_indexed_with_work_refines,
    check_flow_indexed_with_work_refines.
  repeat rewrite andb_true_iff.
  intros [[[[Hlr Hcount] Hrank] Hprojection] [Hlink Hflow]].
  repeat split; auto using check_count_indexed_refines,
    check_epsilon_rank_indexed_refines, check_count_flow_indexed_refines.
Qed.

Theorem component_bytes_checked input result :
  check_component_bytes input = Some result -> components_valid result = true ->
  exists packet,
    decode_component_packet input = Some packet /\
    lr_contract_valid (packet_theta packet) (packet_rho packet) = true /\
    check_count (packet_counts packet) (packet_count_witness packet) = true /\
    check_epsilon_rank (packet_counts packet) (packet_ranks packet) = true /\
    check_count_flow (packet_counts packet) (packet_flow packet) (packet_projection packet) = true /\
    check_flow_indexed (packet_flow packet) (packet_flow_witness packet) = true /\
    component_capacity_link packet = true.
Proof.
  unfold check_component_bytes.
  destruct (decode_component_packet input) as [packet|] eqn:Hdecode;
    simpl; try discriminate.
  intros H Hvalid; inversion H; subst.
  exists packet; split; [reflexivity|].
  now apply accepted_component_checks.
Qed.

Theorem accepted_component_capacities packet : components_valid (check_components packet) = true ->
  count_dimensions (packet_counts packet) = flow_size (packet_flow packet) /\
  count_upper (packet_count_witness packet) = map flow_capacity (flow_edges (packet_flow packet)).
Proof.
  intro Haccept.
  destruct (accepted_component_checks _ Haccept) as [_ [_ [_ [_ [_ Hlink]]]]].
  now apply component_capacity_link_spec.
Qed.

Theorem accepted_component_prefix_capacities packet :
  components_valid (check_components packet) = true ->
  forall v counters steps, count_prefix (packet_counts packet) v counters steps ->
  forall dimension, (dimension < flow_size (packet_flow packet))%nat ->
  counters dimension <= flow_capacity (flow_edge_at (packet_flow packet) dimension).
Proof.
  intros Haccept v counters steps Hprefix dimension Hdimension.
  destruct (accepted_component_capacities _ Haccept) as [Hdimensions Hcapacities].
  destruct (accepted_component_checks _ Haccept) as [_ [Hcount _]].
  pose proof (checked_prefix_bound _ _ Hcount _ _ _ Hprefix dimension
    ltac:(rewrite Hdimensions; exact Hdimension)) as Hbound.
  unfold count_bound in Hbound; rewrite Hcapacities in Hbound.
  change (counters dimension <= nth dimension
    (map flow_capacity (flow_edges (packet_flow packet))) (flow_capacity (FlowEdge 0 0 0 0))) in Hbound.
  rewrite map_nth in Hbound; exact Hbound.
Qed.

Theorem accepted_component_prefix_progress packet :
  components_valid (check_components packet) = true ->
  ~ (forall steps, exists v counters, count_prefix (packet_counts packet) v counters steps).
Proof.
  intro Haccept.
  destruct (accepted_component_checks _ Haccept) as [_ [Hcount [Hrank _]]].
  eapply checked_no_arbitrarily_long_prefix; eauto.
Qed.

(* The graph path and its traversal vector are now connected by a checked
   projection.  They are no longer two unrelated semantic premises.  The
   machine instantiation must still derive the count prefix and its terminal
   identity from the admitted program, and justify timing domination. *)
Theorem accepted_component_completed_count_bound packet node counters steps :
  components_valid (check_components packet) = true ->
  count_prefix (packet_counts packet) node counters steps ->
  count_flow_project (packet_projection packet) node = flow_exit (packet_flow packet) ->
  (count_flow_charge (packet_flow packet) counters <=
    flow_claimed (packet_flow_witness packet))%Q.
Proof.
  intros Haccept Hprefix Hexit.
  destruct (accepted_component_checks _ Haccept)
    as [_ [_ [_ [Hprojection [Hflow _]]]]].
  destruct (checked_count_prefix_projects _ _ _ Hprojection _ _ _ Hprefix)
    as [flow_counts [charge [Hpath [Hcounts Hcharge]]]].
  rewrite Hexit in Hpath. rewrite <- Hcharge.
  eapply checked_flow_indexed_bounds_completed_path; [exact Hflow|exact Hpath|].
  intros i Hi. rewrite Hcounts, <- Zle_Qle.
  eapply accepted_component_prefix_capacities; eauto.
Qed.

Theorem component_visits_bound packet :
  (count_visits (check_components packet) <= count_array_obligations (packet_counts packet))%nat /\
  (control_visits (check_components packet) <= List.length (count_edges (packet_counts packet)))%nat /\
  (count_flow_visits (check_components packet) <= CountFlowArray.count_flow_visits (packet_counts packet))%nat /\
  (flow_edge_visits (check_components packet) <= flow_size (packet_flow packet))%nat.
Proof.
  unfold check_components; simpl. repeat split.
  - apply check_count_indexed_with_work_visit_bound.
  - apply check_epsilon_rank_indexed_with_work_visit_bound.
  - apply check_count_flow_indexed_with_work_visit_bound.
  - apply check_flow_indexed_with_work_visit_bound.
Qed.

Theorem read_q_exact numerator denominator input q rest :
  read_q (numerator :: denominator :: input) = Some (q, rest) ->
  (0 < denominator)%Z /\ Qnum q = numerator /\
  Z.pos (Qden q) = denominator /\ rest = input.
Proof.
  unfold read_q, pbind, read_z.
  destruct (Z.ltb 0 denominator) eqn:Hden; try discriminate.
  apply Z.ltb_lt in Hden. intro H; inversion H; subst; simpl.
  repeat split; try assumption; try reflexivity.
  apply Z2Pos.id; lia.
Qed.

Example wire_negative_denominator : read_q [3; -2] = None.
Proof. reflexivity. Qed.
Example wire_zero_denominator : read_q [3; 0] = None.
Proof. reflexivity. Qed.
Example wire_negative_size : read_size [-1; 0] = None.
Proof. reflexivity. Qed.
Example wire_oversized_size : read_size [1000000; 0] = None.
Proof. reflexivity. Qed.
