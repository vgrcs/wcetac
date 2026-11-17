#!/usr/bin/env python3
"""Extract checker table preparation and check measured construction."""
import argparse
from pathlib import Path
import subprocess
import tempfile


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('proofs', type=Path)
    args = parser.parse_args()
    with tempfile.TemporaryDirectory(prefix='wcetac-table-work-') as directory:
        out = Path(directory)
        (out/'Extract.v').write_text('''
From Stdlib Require Import ZArith Extraction ExtrOcamlBasic ExtrOcamlNatBigInt
 ExtrOcamlZBigInt ExtrOCamlInt63 ExtrOCamlPArray.
From WcetProof Require Import TableConstructionWork FiniteTable InvariantArray Invariant.
Extraction Language OCaml.
Extract Constant PrimArray.array "'a" => "'a Parray.t".
Extraction NoInline PrimArray.array.
Extract Constant Z.of_nat => "(fun n -> n)".
Extract Constant Z.to_nat => "(fun z -> Big_int_Z.max_big_int Big_int_Z.zero_big_int z)".
Extraction "flow_work.ml" finite_table_build_work finite_table_lookup invariant_array_of_lists_work invariant_array_evidence bounded_annotation translated_invariant_array_work.
''')
        (out/'test.ml').write_text('''
open Flow_work
open Big_int_Z
let z = big_int_of_int
let () =
 List.iter(fun n ->
   let values=List.init n z in
   let built,work=finite_table_build_work values in
   let table=Stdlib.Option.get built in
   assert(eq_big_int work(z(5*n+3)));
   List.iteri(fun i value->assert(finite_table_lookup table(z i)=Some value))values;
   assert(finite_table_lookup table(z n)=None);
   let refs=List.init n(fun _->[Some(z 0)]) in
   let built,work=invariant_array_of_lists_work (z 0) values refs in
   let table=Stdlib.Option.get built in
   assert(eq_big_int work(z(12*n+9)));
   List.iteri(fun i value->assert(bounded_annotation(invariant_array_evidence table)(z i)=Some value))values;
   let built,work=translated_invariant_array_work (fun x->add_big_int x(z 1)) (z 0) values refs in
   assert(Stdlib.Option.is_some built && eq_big_int work(z(13*n+10)));
   let built,work=invariant_array_of_lists_work (z 0) values ([]::refs) in
   assert(built=None && eq_big_int work(z(2*n+4)))) [0;1;16;257];
 print_endline "Table preparation: exact successful construction, immutable lookup, translation and shape failure checked."
''')
        subprocess.run(['rocq','c','-Q',str(args.proofs.resolve()),'WcetProof','Extract.v'],cwd=out,check=True)
        subprocess.run(['ocamlfind','ocamlopt','-thread','-package','zarith,rocq-runtime.kernel',
                        '-linkpkg','flow_work.mli','flow_work.ml','test.ml','-o','test'],cwd=out,check=True)
        subprocess.run([str(out/'test')],cwd=out,check=True)


if __name__ == '__main__':
    main()
