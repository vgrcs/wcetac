(* SPDX-License-Identifier: BSD-3-Clause
   Independently supplied evidence. No producer/invariant search is linked. *)
open Assembly_potential_checker
open Big_int_Z
let z = big_int_of_int
let interval lo hi = {interval_lower=z lo; interval_upper=z hi}
let top = interval (-2147483648) 2147483647
let row pc flag lo hi = {value_pc=z pc; value_zero=flag;
  value_registers=(fun k -> if eq_big_int k (z 0) then interval lo hi else top)}
let initial = row 0 false 1 3
let rows = [initial; row 4 false 1 3; row 8 false 0 2;
            row 12 false 1 2; row 12 true 0 0; row 16 true 0 0]
let program pc = if eq_big_int pc (z 0) then Some (LoopAdd (R1,R1,z 1)) else
  if eq_big_int pc (z 4) then Some (LoopSub (R0,R0,z 1)) else
  if eq_big_int pc (z 8) then Some (LoopCompareZero R0) else
  if eq_big_int pc (z 12) then Some (LoopBranchNE (z 0)) else None
let witness = {witness_register=R0; witness_offsets=[z 8,z 1; z 12,z 1]; witness_upper=z 3}
let check rows witness = potential_witness_check program (z 16) initial rows [z 12] witness
let () =
  assert (check rows witness);
  assert (not (check rows {witness with witness_upper=z 2}));
  assert (not (check rows {witness with witness_offsets=[]}));
  assert (not (check [initial] witness));
  assert (not (check rows {witness with witness_register=PC}));
  assert (not (check (List.filter (fun a -> not (eq_big_int a.value_pc (z 16))) rows) witness));
  assert (check rows {witness with witness_upper=z 100});
  print_endline "independent potential checker: 7 checks passed";
  let ranks = [z 0,z 3; z 4,z 2; z 8,z 1; z 12,z 0; z 16,z 0] in
  let total ranks cap = assembly_total_check program (z 16) initial rows [z 12]
    witness.witness_register witness.witness_offsets witness.witness_upper ranks cap in
  assert (total ranks (z 3));
  assert (not (total [] (z 3)));
  assert (not (total ranks (z 2)));
  assert (not (total ranks (z (-1))));
  assert (not (total ((z 4,z (-1))::ranks) (z 3)));
  assert (not (total ((z 0,z 2)::ranks) (z 3)));
  let spin pc = if eq_big_int pc (z 0) then Some (LoopBranchNE (z 0)) else None in
  let count_only = {witness_register=R0; witness_offsets=[]; witness_upper=z 3} in
  assert (potential_witness_check spin (z 4) initial [initial] [z 4] count_only);
  assert (not (assembly_total_check spin (z 4) initial [initial] [z 4] R0 [] (z 3) [] (z 0)));
  assert (not (progress_check spin (z 0) [initial] [z 0] [] (z 0)));
  print_endline "independent progress checker: 9 checks passed";
  let chars s = List.init (String.length s) (String.get s) in
  let source = chars "loop:\nadd r1,r1,#1\nsub r0,r0,#1\ncmp r0,#0\nbne loop\n" in
  let evidence = {total_value_rows=rows; total_count_witness=witness;
    total_progress_ranks=ranks; total_progress_cap=z 3} in
  assert (assembly_source_count_check source initial rows [z 12] witness);
  assert (assembly_source_total_check source initial [z 12] evidence);
  assert (not (assembly_source_total_check source {initial with value_pc=z 4} [z 12] evidence));
  assert (not (assembly_source_total_check (chars "bne absent") initial [z 12] evidence));
  assert (not (assembly_source_total_check (chars "loop:;loop:;bne loop") initial [z 12] evidence));
  assert (not (assembly_source_total_check (chars "loop:;add r1,r1,#1;sub r0,r0,#2;cmp r0,#0;bne loop") initial [z 12] evidence));
  assert (not (assembly_source_total_check (chars "loop:;add r1,r1,#1;sub r0,r0,#1;cmp r0,#0;bne loop;?") initial [z 12] evidence));
  assert (assembly_source_total_check (chars "renamed:;add r1,r1,#1;sub r0,r0,#1;cmp r0,#0;bne renamed") initial [z 12] evidence);
  assert (not (assembly_source_total_check source initial [z 12]
    {evidence with total_count_witness={witness with witness_upper=z 2}}));
  print_endline "independent source checker: 9 checks passed"
;
  (* Explicit evidence for initialization from another register. The value
     abstraction intentionally supplies only intervals, not a copy relation. *)
  let assignment_row pc flag lo hi =
    {value_pc=z pc; value_zero=flag; value_registers=(fun k ->
      if eq_big_int k (z 0) then interval lo hi else
      if eq_big_int k (z 1) then interval 1 3 else top)} in
  let ai = assignment_row 0 false 10 10 in
  let ar = [ai; assignment_row 4 false 1 3; assignment_row 8 false 0 2;
    assignment_row 12 false 1 2; assignment_row 12 true 0 0;
    assignment_row 16 true 0 0] in
  let aw = {witness_register=R0; witness_offsets=[z 0,z (-7)]; witness_upper=z 3} in
  let ae = {total_value_rows=ar; total_count_witness=aw;
    total_progress_ranks=[z 0,z 1; z 4,z 0; z 8,z 2; z 12,z 1; z 16,z 0];
    total_progress_cap=z 2} in
  let source = chars "add r0,r1,#0;loop:;sub r0,r0,#1;cmp r0,#0;bne loop" in
  assert (assembly_source_count_check source ai ar [z 4] aw);
  assert (assembly_source_total_check source ai [z 4] ae);
  assert (not (assembly_source_count_check source ai ar [z 4]
    {aw with witness_offsets=[z 0,z (-8)]; witness_upper=z 2}));
  assert (not (assembly_source_total_check
    (chars "add r0,r2,#0;loop:;sub r0,r0,#1;cmp r0,#0;bne loop") ai [z 4] ae));
  assert (not (assembly_source_total_check source ai [z 4]
    {ae with total_value_rows=List.tl ar}));
  assert (assembly_source_total_check source ai [z 4]
    {ae with total_count_witness={aw with witness_upper=z 100}});
  print_endline "independent assignment checker: 6 checks passed"
;
  let fw = {affine_witness_terms=[R0,z 2]; affine_witness_offsets=[z 8,z 1; z 12,z 1];
    affine_witness_upper=z 6} in
  let fs = chars "loop:;add r1,r1,#1;sub r0,r0,#1;cmp r0,#0;bne loop" in
  let fc rows w = affine_source_count_check fs initial rows [z 4;z 12] w in
  assert (fc rows fw);
  assert (not (fc rows {fw with affine_witness_upper=z 5}));
  assert (not (fc rows {fw with affine_witness_terms=[R0,z (-2)]}));
  assert (not (fc [initial] fw));
  assert (fc rows {fw with affine_witness_terms=[R0,z 3;R0,z (-1)]});
  assert (fc rows {fw with affine_witness_terms=[R0,z 7]; affine_witness_upper=z 21});
  assert (not (fc rows {fw with affine_witness_terms=[PC,z 1;R0,z 2]}));
  let wider = [row 0 false 1 100;row 4 false 1 100;row 8 false 0 99;
               row 12 false 1 99;row 12 true 0 0;row 16 true 0 0] in
  assert (fc wider fw);
  let fe = {affine_total_rows=rows; affine_total_witness=fw;
    affine_total_ranks=[z 0,z 1;z 4,z 0;z 8,z 1;z 12,z 0;z 16,z 0]; affine_total_cap=z 1} in
  assert (affine_source_total_check fs initial [z 4;z 12] fe);
  assert (not (affine_source_total_check fs initial [z 4;z 12] {fe with affine_total_cap=z 0}));
  let ni = row 0 false (-3) (-1) in
  let nr = [ni;row 4 false (-2) 0;row 8 false (-2) (-1);row 8 true 0 0;row 12 true 0 0] in
  let ns = chars "loop:;add r0,r0,#1;cmp r0,#0;bne loop" in
  let nw = {affine_witness_terms=[R0,z (-1)];affine_witness_offsets=[];affine_witness_upper=z 3} in
  assert (affine_source_count_check ns ni nr [z 0] nw);
  assert (affine_source_total_check ns ni [z 0] {affine_total_rows=nr;affine_total_witness=nw;
    affine_total_ranks=[z 0,z 0;z 4,z 2;z 8,z 1;z 12,z 0];affine_total_cap=z 2});
  assert (not (affine_source_count_check ns ni nr [z 0] {nw with affine_witness_terms=[R0,z 1]}));
  assert (not (affine_source_count_check
    (chars "loop:;sub r0,r0,#1;cmp r0,#0;bne loop") ni nr [z 0] nw));
  print_endline "independent affine checker: 14 checks passed"
;
  let ci = row 0 false 0 0 in
  let cr = [row 0 false 0 4;row 4 false 1 5;row 8 false 1 4;
            row 8 true 5 5;row 12 true 5 5] in
  let cw = {affine_witness_terms=[R0,z (-1)];
    affine_witness_offsets=[z 0,z 5;z 4,z 5;z 8,z 5;z 12,z 5]; affine_witness_upper=z 5} in
  let cs = chars "loop:;add r0,r0,#1;cmp r0,#5;bne loop" in
  let ce = {affine_total_rows=cr;affine_total_witness=cw;
    affine_total_ranks=[z 0,z 0;z 4,z 2;z 8,z 1;z 12,z 0];affine_total_cap=z 2} in
  assert (affine_source_count_check cs ci cr [z 0] cw);
  assert (affine_source_total_check cs ci [z 0] ce);
  assert (not (affine_source_count_check cs ci cr [z 0] {cw with affine_witness_upper=z 4}));
  assert (not (affine_source_total_check
    (chars "loop:;add r0,r0,#1;cmp r0,#6;bne loop") ci [z 0] ce));
  assert (not (affine_source_total_check
    (chars "loop:;add r0,r0,#1;cmp r0,#5;beq loop") ci [z 0] ce));
  assert (not (affine_source_count_check cs ci
    (List.filter (fun a -> not (eq_big_int a.value_pc (z 8) && not a.value_zero)) cr) [z 0] cw));
  assert (not (affine_source_total_check cs ci [z 0] {ce with affine_total_cap=z 1}));
  let bs = chars "loop:;add r0,r0,#1;cmp r0,#5;beq done;bne loop;done:" in
  let br = [row 0 false 0 4;row 4 false 1 5;row 8 false 1 4;
            row 8 true 5 5;row 12 false 1 4;row 16 true 5 5] in
  let bw = {cw with affine_witness_offsets=(z 16,z 5)::cw.affine_witness_offsets} in
  let be = {affine_total_rows=br;affine_total_witness=bw;
    affine_total_ranks=[z 0,z 0;z 4,z 3;z 8,z 2;z 12,z 1;z 16,z 0];affine_total_cap=z 3} in
  assert (affine_source_total_check bs ci [z 0] be);
  assert (not (affine_source_total_check
    (chars "loop:;add r0,r0,#1;cmp r0,#5;beq loop;bne loop;done:") ci [z 0] be));
  assert (not (affine_source_count_check (chars "cmp r0,r1") ci cr [z 0] cw));
  print_endline "independent comparison checker: 10 checks passed"
