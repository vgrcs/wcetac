(* SPDX-License-Identifier: BSD-3-Clause *)
open Assembly_order_checker
open Big_int_Z
let z = big_int_of_int
let top = {interval_lower=z (-2147483648); interval_upper=z 2147483647}
let row pc lo hi zero sl ul = {
  order_value_core={value_pc=z pc; value_zero=zero; value_registers=(fun k ->
    if eq_big_int k (z 0) then {interval_lower=z lo; interval_upper=z hi} else top)};
  order_value_signed=sl; order_value_unsigned=ul}
let follow ins a = match order_successors (fun _ -> Some ins) a with
  | Some xs -> xs | None -> failwith "unsupported instruction"
let observe xs = List.map (fun a -> let v=a.order_value_core in let i=v.value_registers (z 0) in
  (int_of_big_int v.value_pc,int_of_big_int i.interval_lower,int_of_big_int i.interval_upper,
   a.order_value_signed,a.order_value_unsigned)) xs
let checks=ref 0
let check b = incr checks; if not b then failwith ("check " ^ string_of_int !checks)
let () =
  let cmp=follow (OrderBase (LoopCompareImmediate (R0,z 5))) (row 0 (-2) 7 false None None) in
  check (observe cmp = [(4,5,5,Some false,Some false);(4,-2,-1,Some true,Some false);
    (4,0,4,Some true,Some true);(4,6,7,Some false,Some false)]);
  let changed=List.concat_map (follow (OrderBase (LoopAdd (R0,R0,z 10)))) cmp in
  let branched=List.concat_map (follow (OrderBranch (SignedLT,z 20))) changed in
  check (observe branched = [(12,15,15,Some false,Some false);(20,8,9,Some true,Some false);
    (20,10,14,Some true,Some true);(12,16,17,Some false,Some false)]);
  let program pc=if eq_big_int pc (z 0) then Some (OrderBase (LoopAdd (R0,R0,z 1))) else
    if eq_big_int pc (z 4) then Some (OrderBase (LoopCompareImmediate (R0,z 5))) else
    if eq_big_int pc (z 8) then Some (OrderBranch (SignedLT,z 0)) else None in
  let initial=row 0 0 0 false None None in
  let rows=[row 0 0 4 false None None;row 4 1 5 false None None;
    row 8 1 4 false (Some true) (Some true);row 8 5 5 true (Some false) (Some false);
    row 12 5 5 true (Some false) (Some false)] in
  let offsets=List.map (fun pc -> z pc,z 5) [0;4;8;12] in
  let validate rows coeff bound=order_potential_check program (z 12) initial rows [z 0] [(R0,z coeff)] offsets (z bound) in
  check (order_check program (z 12) initial rows);
  check (validate rows (-1) 5);
  check (not (validate rows (-1) 4));
  check (not (validate rows 1 5));
  check (not (validate [initial] (-1) 5));
  check (validate rows (-1) 10);
  Printf.printf "ordering backward checker: %d checks passed\n" !checks
