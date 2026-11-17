#!/usr/bin/env python3
"""Check priced count-calculation extraction and actual callback short-circuiting."""
import argparse
from pathlib import Path
import subprocess
import tempfile


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("proofs", type=Path)
    args = parser.parse_args()
    with tempfile.TemporaryDirectory(prefix="wcetac-count-calculation-") as directory:
        out = Path(directory)
        (out / "Extract.v").write_text('''
From Stdlib Require Import Extraction ExtrOcamlBasic ExtrOcamlNatBigInt.
From WcetProof Require Import CountCalculationWork.
Extraction Language OCaml.
Extraction "count_calculation.ml" count_calculation_list count_calculation_wrap.
''')
        (out / "test.ml").write_text('''
open Big_int_Z
let z = big_int_of_int
let () =
 let calls = ref [] in
 let check n =
   calls := n :: !calls;
   if n = 100 then failwith "evaluated a rejected suffix";
   Count_calculation.count_calculation_wrap (z 7) (z 3)
     ((n <> 3,z n),z (2*n)) in
 let ((ok,work),queries),cost =
   Count_calculation.count_calculation_list check [1;2] in
 assert (ok && eq_big_int work (z 6) && eq_big_int queries (z 6));
 assert (eq_big_int cost (z 23) && List.rev !calls = [1;2]);
 calls := [];
 let ((ok,work),queries),cost =
   Count_calculation.count_calculation_list check [2;3;100] in
 assert (not ok && eq_big_int work (z 7) && eq_big_int queries (z 10));
 assert (eq_big_int cost (z 29) && List.rev !calls = [2;3]);
 let ((ok,work),queries),cost =
   Count_calculation.count_calculation_list check [] in
 assert (ok && eq_big_int work (z 1) && eq_big_int queries (z 0));
 assert (eq_big_int cost (z 0));
 print_endline "Calculation accounting: one call per reached row; failed suffix skipped."
''')
        subprocess.run(["rocq", "c", "-Q", str(args.proofs.resolve()),
                        "WcetProof", "Extract.v"], cwd=out, check=True)
        subprocess.run(["ocamlfind", "ocamlopt", "-package", "zarith", "-linkpkg",
                        "count_calculation.mli", "count_calculation.ml", "test.ml", "-o", "check"],
                       cwd=out, check=True)
        subprocess.run([str(out / "check")], check=True)


if __name__ == "__main__":
    main()
