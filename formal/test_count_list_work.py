#!/usr/bin/env python3
"""Check measured count-list extraction and actual callback short-circuiting."""
import argparse
from pathlib import Path
import subprocess
import tempfile


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("proofs", type=Path)
    args = parser.parse_args()
    with tempfile.TemporaryDirectory(prefix="wcetac-count-list-") as directory:
        out = Path(directory)
        (out / "Extract.v").write_text('''
From Stdlib Require Import Extraction ExtrOcamlBasic ExtrOcamlNatBigInt.
From WcetProof Require Import CountListWork.
Extraction Language OCaml.
Extraction "count_list.ml" count_list_check_work.
''')
        (out / "test.ml").write_text('''
open Big_int_Z
let z = big_int_of_int
let () =
 let calls = ref 0 in
 let check n = incr calls; (true, n) in
 let (ok,work) = Count_list.count_list_check_work check [z 2;z 3;z 4] in
 assert (ok && eq_big_int work (z 13) && !calls = 3);
 calls := 0;
 let fail n = incr calls;
   if eq_big_int n (z 100) then failwith "evaluated a rejected suffix";
   (eq_big_int n (z 2),n) in
 let (ok,work) = Count_list.count_list_check_work fail [z 2;z 3;z 100] in
 assert (not ok && eq_big_int work (z 7) && !calls = 2);
 print_endline "Count-list extraction: exact successful work and rejected suffix skipped."
''')
        subprocess.run(["rocq", "c", "-Q", str(args.proofs.resolve()),
                        "WcetProof", "Extract.v"], cwd=out, check=True)
        subprocess.run(["ocamlfind", "ocamlopt", "-package", "zarith", "-linkpkg",
                        "count_list.mli", "count_list.ml", "test.ml", "-o", "check"],
                       cwd=out, check=True)
        subprocess.run([str(out / "check")], check=True)


if __name__ == "__main__":
    main()
