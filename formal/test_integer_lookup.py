#!/usr/bin/env python3
"""Extract sparse integer lookup and compare it with first-match list lookup."""
import argparse
from pathlib import Path
import subprocess
import tempfile


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('proofs', type=Path)
    args = parser.parse_args()
    with tempfile.TemporaryDirectory(prefix='wcetac-integer-lookup-') as directory:
        out = Path(directory)
        (out/'Extract.v').write_text('''
From Stdlib Require Import ZArith Extraction ExtrOcamlBasic ExtrOcamlNatBigInt ExtrOcamlZBigInt.
From WcetProof Require Import IntegerLookup.
Extraction Language OCaml.
Extraction "lookup.ml" integer_table integer_table_with_work integer_lookup_work integer_list_lookup.
''')
        (out/'test.ml').write_text('''
open Big_int_Z
let z = big_int_of_int
let same a b = match a,b with
 | None,None -> true | Some a,Some b -> eq_big_int a b | _ -> false
let bindings = (zero_big_int,z 7)::
 (big_int_of_string "4294967292",z 8)::
 (big_int_of_string "1000000000000000000000000",z 9)::
 List.init 2001 (fun i -> (z (i-1000),z i))
let table,build_work = Lookup.integer_table_with_work bindings
let expected_build_work = List.fold_left (fun work (key,_) ->
 add_big_int work (z (1 + if eq_big_int key zero_big_int then 1
                        else 1 + Z.numbits(abs_big_int key)))) unit_big_int bindings
let queries = List.map fst bindings @ [z 2000;z (-2000)]
let () =
 assert(eq_big_int build_work expected_build_work);
 List.iter (fun key ->
   let result,work = Lookup.integer_lookup_work table key in
   assert(same result (Lookup.integer_list_lookup bindings key));
   let limit = if eq_big_int key zero_big_int then 1
               else 1 + Z.numbits (abs_big_int key) in
   assert(le_big_int work (z limit))) queries;
 let value,work = Lookup.integer_lookup_work table zero_big_int in
 assert(same value (Some(z 7)) && eq_big_int work unit_big_int);
 Printf.printf "Extracted sparse lookup: %d queries and exact construction work passed.\\n" (List.length queries)
''')
        subprocess.run(['rocq','c','-Q',str(args.proofs.resolve()),'WcetProof',
                        'Extract.v'], cwd=out, check=True)
        subprocess.run(['ocamlfind','ocamlopt','-package','zarith','-linkpkg',
                        'lookup.mli','lookup.ml','test.ml','-o','test'], cwd=out, check=True)
        subprocess.run([str(out/'test')], cwd=out, check=True)


if __name__ == '__main__':
    main()
