(* SPDX-License-Identifier: BSD-3-Clause
   Independent fixtures supplied to the extracted polynomial checker. *)
open Big_int_Z
open Assembly_polynomial
let z = big_int_of_int
let text s = List.init (String.length s) (String.get s)
let interval l h = {interval_lower=z l;interval_upper=z h}
let row pc lo hi = {
 order_value_core={value_pc=z pc;value_registers=register_write
  (register_write (fun _ -> value_top) R3 (interval lo hi)) R4 (interval 2 3);value_zero=false};
 order_value_signed=None;order_value_unsigned=None}
let product=PolyMultiply (PolyRegister R3,PolyRegister R4)
let forms=[z 0,product;z 4,product]
let evidence={polynomial_total_rows=[row 0 2 2;row 4 1 1];polynomial_total_forms=forms;
 polynomial_total_upper=z 6;polynomial_total_ranks=[z 0,z 0;z 4,z 0];polynomial_total_cap=z 0}
let checks=ref 0
let check name expected source initial evidence =
 let actual=polynomial_source_total_check (text source) initial [z 0] evidence in
 if actual<>expected then failwith name;
 incr checks;Printf.printf "PASS: %s\n" name
let () =
 check "product on nonleast box" true "sub r3,r3,#1" (row 0 2 2) evidence;
 check "understated initial bound" false "sub r3,r3,#1" (row 0 2 2)
 {evidence with polynomial_total_upper=z 5};
 check "missing successor" false "sub r3,r3,#1" (row 0 2 2)
 {evidence with polynomial_total_rows=[row 0 2 2]};
 check "increasing potential" false "add r3,r3,#1" (row 0 2 2)
 {evidence with polynomial_total_rows=[row 0 2 2;row 4 3 3]};
 check "PC operand unsupported in potential" false "sub r3,r3,#1" (row 0 2 2)
 {evidence with polynomial_total_forms=[z 0,PolyRegister PC]};
 check "parse failure" false "sub r3,r3,#1;]" (row 0 2 2) evidence;
 check "unsupported memory" false "ldr r3,[r4]" (row 0 2 2) evidence;
 check "missed wraparound" false "sub r3,r3,#1" (row 0 (-2147483648) (-2147483648))
 {evidence with polynomial_total_rows=[row 0 (-2147483648) (-2147483648);row 4 (-2147483649) (-2147483649)];
 polynomial_total_forms=[z 0,PolyConstant(z 1);z 4,PolyConstant(z 0)];polynomial_total_upper=z 1};
 check "conservative loss of correlation" false "sub r3,r3,#1" (row 0 2 3)
 {evidence with polynomial_total_rows=[row 0 2 3;row 4 1 2];polynomial_total_upper=z 9};
 check "independent constant evidence" true "add r3,r3,#1" (row 0 2 2)
 {evidence with polynomial_total_rows=[row 0 2 2;row 4 3 3];
 polynomial_total_forms=[z 0,PolyConstant(z 1);z 4,PolyConstant(z 0)];polynomial_total_upper=z 1};
 let no_progress={evidence with polynomial_total_ranks=[];polynomial_total_cap=z (-1)} in
 if not (polynomial_source_count_check (text "sub r3,r3,#1") (row 0 2 2) [z 0] no_progress)
 then failwith "count must not depend on progress";
 incr checks;
 check "termination requires progress" false "sub r3,r3,#1" (row 0 2 2) no_progress;
 let core=(row 0 2 2).order_value_core in
 let remainder=RewriteInterval (PolyAdd (PolyRegister R4,PolyConstant(z (-1)))) in
 let expect name wanted actual = if wanted<>actual then failwith name else incr checks in
 expect "rewrite remainder" true (polynomial_rewrite_check core remainder);
 expect "rewrite product" true (polynomial_rewrite_check core
   (RewriteProduct (RewriteInterval (PolyRegister R3),RewriteInterval (PolyRegister R4))));
 expect "negative rewrite weight" false (polynomial_rewrite_check core (RewriteScale(z (-1),RewriteOne)));
 expect "nonwrap update" true (affine_nonwrap core R3 (z (-1)));
 let wrapping={(row 0 (-2147483648) (-2147483648)).order_value_core with value_pc=z 0} in
 expect "wrapping update" false (affine_nonwrap wrapping R3 (z (-1)));
 Printf.printf "%d polynomial extraction checks passed\n" !checks
