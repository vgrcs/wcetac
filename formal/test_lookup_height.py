#!/usr/bin/env python3
"""Check extracted lookup work for missing/huge keys and duplicate bindings."""
import argparse
from pathlib import Path
import subprocess
import tempfile


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('proofs', type=Path)
    args = parser.parse_args()
    with tempfile.TemporaryDirectory(prefix='wcetac-lookup-height-') as directory:
        out = Path(directory)
        (out / 'Extract.v').write_text('''
From Stdlib Require Import Extraction ExtrOcamlBasic ExtrOcamlNatBigInt ExtrOcamlZBigInt.
From WcetProof Require Import IntegerLookup IntegerLookupHeight CountQueryWork.
Extraction Language OCaml.
Extraction "lookup.ml" integer_table integer_lookup_work lookup_height indexed_offset_queries indexed_site_queries count_query_list.
''')
        (out / 'test.ml').write_text('''
open Big_int_Z
open Lookup
let z=big_int_of_int
let () =
 let huge=power_int_positive_int 2 4096 in
 let table=integer_table [z 0,z 10;z 4,z 20;z 4,z 99;z (-4),z 30;big_int_of_string "4294967295",z 40] in
 let queries=[z 0,Some(z 10);z 4,Some(z 20);z (-4),Some(z 30);z 8,None;huge,None;minus_big_int huge,None] in
 List.iter(fun (query,expected)->
  let result,work=integer_lookup_work table query in
  assert(result=expected);
  assert(le_big_int work(z 34));
  assert(le_big_int work(lookup_height table)))queries;
 let _,empty_work=integer_lookup_work(integer_table [])huge in
 assert(eq_big_int empty_work(z 1));
 let wide=integer_table [huge,z 1] in
 let result,work=integer_lookup_work wide huge in
 assert(result=Some(z 1));
 assert(gt_big_int work(z 34));
 assert(le_big_int work(lookup_height wide));
 let offset,_=indexed_offset_queries [z 4,z 7;z 4,z 99;huge,z 5] in
 assert(fst(offset(z 4))=z 7 && fst(offset(z 8))=z 0);
 let _,wide_work=offset huge in assert(gt_big_int wide_work(z 34));
 let site,_=indexed_site_queries [z 4;z 4] in
 assert(fst(site(z 4)) && not(fst(site huge)));
 let visits=ref [] in
 let checked=count_query_list(fun i->visits:=i::!visits;
   ((i<>2,z 1),z(i+3)))[1;2;3] in
 assert(checked=((false,z 4),z 9) && List.rev !visits=[1;2]);
 print_endline "Lookup height: hits, misses, huge queries, duplicate first-match and non-Word32 tables passed."
''')
        subprocess.run(['rocq', 'c', '-Q', str(args.proofs.resolve()), 'WcetProof', 'Extract.v'], cwd=out, check=True)
        subprocess.run(['ocamlfind', 'ocamlopt', '-package', 'zarith', '-linkpkg',
                        'lookup.mli', 'lookup.ml', 'test.ml', '-o', 'test'], cwd=out, check=True)
        subprocess.run([str(out / 'test')], cwd=out, check=True)


if __name__ == '__main__':
    main()
