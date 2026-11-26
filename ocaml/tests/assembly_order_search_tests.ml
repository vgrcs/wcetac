(* SPDX-License-Identifier: BSD-3-Clause *)
open Assembly_order_source
open Assembly_order_search
open Big_int_Z
let require label b = if not b then failwith label
let () =
  let vertices=List.init 101 z in
  let edges=List.init 100 (fun i -> z i,z (i+1),unit_big_int) in
  (match solve vertices [] edges with
  | None -> failwith "long acyclic constraints"
  | Some ranks -> require "long path rank" (eq_big_int (potential_offset ranks (z 0)) (z 100)));
  require "positive cycle" (solve [z 0;z 1] [] [z 0,z 1,z 1;z 1,z 0,z 0]=None);
  require "positive self-cycle" (solve [z 0] [] [z 0,z 0,z 1]=None);
  require "disconnected positive cycle" (solve [z 0;z 1;z 2] [] [z 1,z 2,z 1;z 2,z 1,z 0]=None);
  (match solve [z 0;z 1] [z 0,z (-7);z 1,z (-5)] [z 0,z 1,z (-2);z 1,z 0,z 2] with
  | None -> failwith "zero cycle is feasible"
  | Some offsets -> require "negative exact offsets" (eq_big_int (potential_offset offsets (z 0)) (z (-7))));
  require "empty constraints" (solve [] [] []=Some []);
  print_endline "unbudgeted constraint solver: 6 checks passed"
