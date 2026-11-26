(* SPDX-License-Identifier: BSD-3-Clause
   Supplied evidence is independent of the producer. *)
open Assembly_order_source_checker
open Big_int_Z
let z = big_int_of_int
let text s=List.init (String.length s) (String.get s)
let top={interval_lower=z (-2147483648); interval_upper=z 2147483647}
let row pc lo hi zero sl ul={order_value_core={value_pc=z pc; value_zero=zero;
  value_registers=(fun k -> if eq_big_int k (z 0) then {interval_lower=z lo;interval_upper=z hi} else top)};
  order_value_signed=sl;order_value_unsigned=ul}
let source=text "loop:;add r0,r0,#1;cmp r0,#5;blt loop"
let initial=row 0 0 0 false None None
let rows=[row 0 0 4 false None None;row 4 1 5 false None None;
  row 8 1 4 false (Some true) (Some true);row 8 5 5 true (Some false) (Some false);
  row 12 5 5 true (Some false) (Some false)]
let witness={affine_witness_terms=[R0,z (-1)];affine_witness_offsets=List.map(fun p->z p,z 5)[0;4;8;12];affine_witness_upper=z 5}
let checks=ref 0
let check b=incr checks;if not b then failwith ("check "^string_of_int !checks)
let validate source initial rows witness=order_source_count_check source initial [z 0]
  {order_count_rows=rows;order_count_witness=witness}
let ()=
 check(validate source initial rows witness);
 check(not(validate source initial rows {witness with affine_witness_upper=z 4}));
 check(not(validate source initial [initial] witness));
 check(not(validate source initial rows {witness with affine_witness_terms=[R0,z 1]}));
 check(validate source initial rows {witness with affine_witness_upper=z 99});
 check(not(validate (text "loop:;add r0,r0,#1;cmp r0,#6;blt loop") initial rows witness));
 check(not(validate (text "loop:;add r0,r0,#1;cmp r0,#5;ble loop") initial rows witness));
 check(not(validate (text "blt absent") initial rows witness));
 check(not(validate (text "loop:;loop:;blt loop") initial rows witness));
 check(not(validate source (row 4 0 0 false None None) rows witness));
 check(not(validate (text "cmp r0,r1;blt end;end:") initial rows witness));
 check(not(validate (text "cmp r0,#4294967296;blt end;end:") initial rows witness));
 check(not(validate (text "loop:;add r0,r0,#1;cmp r0,#5;blt loop;]") initial rows witness));
 let total source initial rows ranks cap=order_source_total_check source initial [z 0]
   {order_total_rows=rows;order_total_witness=witness;order_total_ranks=ranks;order_total_cap=z cap} in
 let ranks=[z 4,z 2;z 8,z 1] in
 check(total source initial rows ranks 2);
 check(not(total source initial rows [] 2));
 check(not(total source initial rows ranks 1));
 check(not(total source initial rows ranks (-1)));
 check(total source initial rows [z 0,z 3;z 4,z 7;z 8,z 5;z 12,z 2] 7);
 check(not(total source initial [initial] ranks 2));
 check(not(total (text "loop:;add r0,r0,#1;cmp r0,#5;ble loop") initial rows ranks 2));
 let uncounted=text "loop:;cmp r0,#0;bge loop;add r1,r1,#0" in
 let uncounted_rows=[initial;row 0 0 0 true (Some false) (Some false);row 4 0 0 true (Some false) (Some false)] in
 let zero={affine_witness_terms=[];affine_witness_offsets=[];affine_witness_upper=z 0} in
 check(order_source_count_check uncounted initial [z 8] {order_count_rows=uncounted_rows;order_count_witness=zero});
 check(not(order_source_total_check uncounted initial [z 8] {order_total_rows=uncounted_rows;
   order_total_witness=zero;order_total_ranks=[z 0,z 1;z 4,z 0];order_total_cap=z 1}));
 check(not(total source initial rows [z 4,z (-1);z 8,z (-2)] 2));
 Printf.printf "ordering source checker: %d checks passed\n" !checks
