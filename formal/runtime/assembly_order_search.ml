(* SPDX-License-Identifier: BSD-3-Clause
   Untrusted production: threshold stabilization and finite difference constraints.
   Every result still passes the independent extracted source checker. *)
open Assembly_order_source
open Big_int_Z
let z = big_int_of_int
let same_z = eq_big_int
let pc a = a.order_value_core.value_pc
let freeze a =
  let regs = Array.init 15 (fun i -> a.order_value_core.value_registers (z i)) in
  {a with order_value_core={a.order_value_core with value_registers=(fun k ->
    if sign_big_int k >= 0 && lt_big_int k (z 15) then regs.(int_of_big_int k) else value_top)}}
let same_row a b =
  order_value_same a b &&
  List.for_all (fun i ->
    let x=a.order_value_core.value_registers (z i) and y=b.order_value_core.value_registers (z i) in
    same_z x.interval_lower y.interval_lower && same_z x.interval_upper y.interval_upper)
    (List.init 15 Fun.id)
let rec same_rows xs ys = match xs,ys with
  | [],[] -> true | a::xs,b::ys -> same_row a b && same_rows xs ys | _ -> false
let values thresholds program terminal initial =
  let rec loop rows =
    if order_check program terminal initial rows then Some rows else
    let next=List.map freeze (order_value_expand thresholds program rows) in
    if same_rows rows next then None else loop next in
  loop [freeze initial]

(* x(src) >= x(dst)+weight, with initial lower bounds. Synchronous
   Bellman-Ford: after |V|-1 passes all simple paths are accounted for;
   a further improvement witnesses a positive cycle, hence infeasibility. *)
let solve vertices seeds edges =
  let vertices=List.sort_uniq compare_big_int vertices in
  let current=List.map (fun v -> v,potential_offset seeds v) vertices in
  let pass old = List.fold_left (fun acc (src,dst,weight) ->
    potential_raise acc src (add_big_int (potential_offset old dst) weight)) old edges in
  let same a b=List.for_all (fun v -> same_z (potential_offset a v) (potential_offset b v)) vertices in
  let rec relax n old =
    let next=pass old in
    if same old next then Some old else if n=0 then None else relax (n-1) next in
  relax (max 0 (List.length vertices-1)) current
(* Source-derived coefficient proposals for constant inner-loop resets. These
   are search hints only: the checker still checks every local inequality. *)
let reset_candidates program rows =
  let weights=List.concat_map (fun a -> match program (pc a) with
    | Some (OrderBase (LoopAdd (rd,rn,k))) | Some (OrderBase (LoopSub (rd,rn,k))) ->
      let constants=[abs_big_int k] in
      if eq_big_int (register_key rd) (register_key rn) then constants else
      let v=a.order_value_core.value_registers (register_key rn) in
      constants @ [abs_big_int v.interval_lower;abs_big_int v.interval_upper]
    | _ -> []) rows |> List.filter (fun k -> gt_big_int k (z 2) && le_big_int k value_top.interval_upper)
      |> List.sort_uniq compare_big_int in
  let registers=List.concat_map (fun a -> match program (pc a) with
    | Some (OrderBase (LoopAdd (rd,rn,_))) | Some (OrderBase (LoopSub (rd,rn,_))) -> [rd;rn]
    | _ -> []) rows |> List.sort_uniq (fun a b -> compare_big_int (register_key a) (register_key b)) in
  List.concat_map (fun k -> List.concat_map (fun r ->
    List.concat_map (fun s -> if eq_big_int (register_key r) (register_key s) then [] else
      [[r,k;s,unit_big_int];[r,k;s,minus_big_int unit_big_int]]) registers) registers) weights
let potential ?(scale=unit_big_int) program terminal initial rows sites budget =
  let rec candidates remaining = function
    | [] -> None
    | _ when sign_big_int remaining <= 0 -> None
    | raw::rest ->
      let terms=affine_normalize raw in
      let edges=List.concat_map (fun a -> match program (pc a) with
        | None -> []
        | Some ins -> (match order_effects terms a ins with
          | None -> []
          | Some effects -> List.map (fun (delta,dst) ->
              pc a,dst,add_big_int delta (potential_charge sites (pc a))) effects)) rows in
      let vertices=List.map pc rows @ List.map (fun (_,dst,_) -> dst) edges in
      let result=match solve vertices (affine_seed terms (List.map (fun a -> a.order_value_core) rows)) edges with
        | None -> None
        | Some offsets ->
          let witness={affine_witness_terms=terms;affine_witness_offsets=offsets;
            affine_witness_upper=max_big_int zero_big_int
              (add_big_int (affine_upper terms initial.order_value_core.value_registers)
                (potential_offset offsets (pc initial)))} in
          if order_witness_check program terminal initial rows sites witness then Some witness else None in
      match result with Some _ -> result | None -> candidates (pred_big_int remaining) rest in
  let singles,pairs=List.partition (fun terms -> List.length terms=1) affine_candidates in
  let scaled=if le_big_int scale (z 2) then [] else
    List.map (List.map(fun(r,c)->r,mult_big_int scale c)) singles in
  candidates budget ([] :: singles @ scaled @ reset_candidates program rows @ pairs)
let progress program terminal rows sites =
  let edges=List.concat_map (fun a ->
    if List.exists (same_z (pc a)) sites then [] else
    match order_successors program a with None -> [] | Some outputs ->
      List.map (fun b -> pc a,pc b,unit_big_int) outputs) rows in
  match solve (List.map pc rows @ List.map (fun (_,dst,_) -> dst) edges) [] edges with
  | None -> None
  | Some ranks ->
    let cap=List.fold_left (fun cap (_,r) -> max_big_int cap r) zero_big_int ranks in
    if order_progress_check program terminal rows sites ranks cap then Some (ranks,cap) else None


(* Location proposals remove a register's coefficient immediately before a
   cross-register assignment that overwrites it. Post-state coefficient changes
   and every local edge are checked by the new extracted checker. *)
let location_potential program terminal initial rows sites budget =
  let vertices=List.map pc rows |> List.sort_uniq compare_big_int in
  let singles,pairs=List.partition (fun terms -> List.length terms=1) affine_candidates in
  let rec candidates remaining = function
    | [] -> None
    | _ when sign_big_int remaining<=0 -> None
    | raw::rest ->
      let forms=List.map (fun p -> let terms=match program p with
        | Some (OrderBase (LoopAdd (rd,rn,_))) | Some (OrderBase (LoopSub (rd,rn,_)))
          when not (eq_big_int (register_key rd) (register_key rn)) ->
            List.filter (fun (r,_) -> not (eq_big_int (register_key r) (register_key rd))) raw
        | _ -> raw in p,affine_normalize terms) vertices in
      let seeds=List.fold_left (fun acc a -> let p=pc a in
        let lower=minus_big_int (affine_lower (location_terms forms p) a.order_value_core.value_registers) in
        if List.exists (fun (q,_) -> eq_big_int p q) acc then potential_raise acc p lower else (p,lower)::acc) [] rows in
      let edges=List.concat_map (fun a -> match program (pc a) with None -> [] | Some ins ->
        match location_effects forms a ins with None -> [] | Some effects ->
          List.map (fun (d,n) -> pc a,n,add_big_int d (potential_charge sites (pc a))) effects) rows in
      let result=match solve (vertices @ List.map (fun (_,n,_) -> n) edges) seeds edges with
        | None -> None
        | Some offsets ->
          let witness={location_witness_forms=forms;location_witness_offsets=offsets;
            location_witness_upper=max_big_int zero_big_int (add_big_int
              (affine_upper (location_terms forms (pc initial)) initial.order_value_core.value_registers)
              (potential_offset offsets (pc initial)))} in
          if location_witness_check program terminal initial rows sites witness then Some witness else None in
      match result with Some _ -> result | None -> candidates (pred_big_int remaining) rest in
  candidates budget ([] :: singles @ reset_candidates program rows @ pairs)
