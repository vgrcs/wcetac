#!/usr/bin/env python3
"""Check measured affine-row extraction and counted successor inequalities."""
import argparse
from pathlib import Path
import subprocess
import tempfile


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("proofs", type=Path)
    args = parser.parse_args()
    with tempfile.TemporaryDirectory(prefix="wcetac-order-count-") as directory:
        out = Path(directory)
        (out / "Extract.v").write_text('''
From Stdlib Require Import Extraction ExtrOcamlBasic ExtrOcamlNatBigInt ExtrOcamlZBigInt ExtrOCamlInt63 ExtrOCamlPArray.
From WcetProof Require Import OrderCountWorkTests OrderCountWork CfgComponentResult.
Extraction Language OCaml.
Extract Constant PrimArray.array "'a" => "'a Parray.t".
Extraction NoInline PrimArray.array.
Extraction "count_list.ml" order_potential_rows_work order_potential_work order_progress_work work_branch work_row work_offset work_exit_program cfg_count_result_work.
''')
        (out / "test.ml").write_text('''
open Big_int_Z
let z = big_int_of_int
let () =
 let rows = [Count_list.work_row;Count_list.work_row] in
 let run offset = Count_list.order_potential_rows_work
   Count_list.work_branch (fun _ -> true) [] offset rows in
 let (ok,work) = run Count_list.work_offset in
 assert (ok && eq_big_int work (z 23));
 let (ok,work) = run (fun _ -> z 0) in
 assert (not ok && eq_big_int work (z 4));
 let potential upper = Count_list.order_potential_work
   Count_list.work_branch Count_list.work_row rows (fun _ -> true) []
   Count_list.work_offset (z upper) in
 let (ok,work) = potential 1 in
 assert (ok && eq_big_int work (z 23));
 let (ok,work) = potential 0 in
 assert (not ok && eq_big_int work (z 23));
 let progress exit cap rank = Count_list.order_progress_work
   Count_list.work_exit_program (z exit) rows (fun _ -> false) rank (z cap) in
 let (ok,work) = progress 8 1 Count_list.work_offset in
 assert (ok && eq_big_int work (z 23));
 let (ok,work) = progress 8 1 (fun _ -> z 0) in
 assert (not ok && eq_big_int work (z 4));
 let (ok,_) = progress 0 1 Count_list.work_offset in
 assert (not ok);
 let (ok,_) = progress 8 (-1) Count_list.work_offset in
 assert (not ok);
 let component refs upper = Count_list.cfg_count_result_work
   (fun _ -> None) (z 0) Count_list.work_row [Count_list.work_row] (z 0)
   refs [] [] [] (z upper) [] (z 0) in
 let (result,work) = component [[]] 0 in
 assert (result = Count_list.CfgComponentValid && eq_big_int work (z 6));
 let (result,work) = component [[]] (-1) in
 assert (result = Count_list.CfgComponentInvalid Count_list.CfgPotential
         && eq_big_int work (z 3));
 let (result,work) = component [] 0 in
 assert (result = Count_list.CfgComponentInvalid Count_list.CfgValueInvariant
         && eq_big_int work (z 0));
 print_endline "Affine and progress rows: successor inequalities counted; failing row stops traversal."
''')
        subprocess.run(["rocq", "c", "-Q", str(args.proofs.resolve()),
                        "WcetProof", "Extract.v"], cwd=out, check=True)
        subprocess.run(["ocamlfind", "ocamlopt", "-thread", "-package", "zarith,rocq-runtime.kernel", "-linkpkg",
                        "count_list.mli", "count_list.ml", "test.ml", "-o", "check"],
                       cwd=out, check=True)
        subprocess.run([str(out / "check")], check=True)


if __name__ == "__main__":
    main()
