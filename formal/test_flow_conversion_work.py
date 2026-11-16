#!/usr/bin/env python3
"""Extract LP conversion and test its counted initialization work."""
import argparse
from pathlib import Path
import subprocess
import tempfile


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('proofs', type=Path)
    args = parser.parse_args()
    with tempfile.TemporaryDirectory(prefix='wcetac-flow-work-') as directory:
        out = Path(directory)
        (out/'Extract.v').write_text('''
From Stdlib Require Import ZArith Extraction ExtrOcamlBasic ExtrOcamlNatBigInt
 ExtrOcamlZBigInt ExtrOCamlInt63 ExtrOCamlPArray.
From WcetProof Require Import FlowConversionWork FlowConversionWorkTests FlowArray FlowCheckWork.
Extraction Language OCaml.
Extract Constant PrimArray.array "'a" => "'a Parray.t".
Extraction NoInline PrimArray.array.
Extract Constant Z.of_nat => "(fun n -> n)".
Extract Constant Z.to_nat => "(fun z -> Big_int_Z.max_big_int Big_int_Z.zero_big_int z)".
Extraction "flow_work.ml" flow_array_witness_of_list_work flow_conversion_units
 check_flow_indexed flow_complete_check_work flow_check_units conversion_graph conversion_fractional conversion_missing_potential.
''')
        (out/'test.ml').write_text('''
open Flow_work
open Big_int_Z
let z = big_int_of_int
let q n = {qnum=z n;qden=unit_big_int}
let check graph witness m n =
 let result,work=flow_array_witness_of_list_work graph witness in
 assert(Stdlib.Option.is_some result);
 assert(eq_big_int (flow_conversion_units work) (z (23*m+5*n+18)));
 assert(check_flow_indexed graph witness);
 let verdict,total=flow_complete_check_work graph witness in
 assert(verdict=FlowCheckedValid);
 assert(eq_big_int (flow_check_units total) (z (32*m+9*n+29)))
let () =
 check conversion_graph conversion_fractional 3 3;
 let result,work=flow_array_witness_of_list_work conversion_graph conversion_missing_potential in
 assert(Stdlib.Option.is_none result);
 let verdict,total=flow_complete_check_work conversion_graph conversion_missing_potential in
 assert(verdict=FlowCheckedInvalid && eq_big_int (flow_check_units total) (z 27));
 assert(eq_big_int work.flow_shape_nodes (z 27));
 assert(eq_big_int work.flow_array_construction.construction_writes zero_big_int);
 assert(eq_big_int work.flow_array_construction.construction_requested_slots zero_big_int);
 List.iter(fun m ->
   let graph={flow_vertices=z(m+1);flow_entry=z 0;flow_exit=z m;
     flow_edges=List.init m (fun i->{flow_source=z i;flow_target=z(i+1);flow_capacity=z 1;flow_cost=z 1})} in
   let witness={flow_columns=List.init m z;flow_primal=List.init m(fun _->q 1);
     flow_potential=List.init(m+1)(fun i->q(m-i));flow_lower=List.init m(fun _->q 0);
     flow_upper=List.init m(fun _->q 0);flow_claimed=q m} in
   check graph witness m (m+1);
   let bad={witness with flow_columns=List.init m(fun _->z m)} in
   assert(Stdlib.Option.is_none(fst(flow_array_witness_of_list_work graph bad)))) [1;16;257];
 print_endline "LP conversion and complete scan: fractional witness, growing graphs, exact work and invalid shapes passed."
''')
        subprocess.run(['rocq','c','-Q',str(args.proofs.resolve()),'WcetProof','Extract.v'],cwd=out,check=True)
        subprocess.run(['ocamlfind','ocamlopt','-thread','-package','zarith,rocq-runtime.kernel',
                        '-linkpkg','flow_work.mli','flow_work.ml','test.ml','-o','test'],cwd=out,check=True)
        subprocess.run([str(out/'test')],cwd=out,check=True)


if __name__ == '__main__':
    main()
