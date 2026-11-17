#!/usr/bin/env python3
"""Check byte-budget limits, short-circuiting and nested-row traversal."""
import argparse
from pathlib import Path
import subprocess
import tempfile


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("proofs", type=Path)
    args = parser.parse_args()
    with tempfile.TemporaryDirectory(prefix="wcetac-budget-") as directory:
        out = Path(directory)
        (out / "Extract.v").write_text('''
From Stdlib Require Import Extraction ExtrOcamlBasic ExtrOcamlNatBigInt ExtrOcamlZBigInt ExtrOcamlString.
From WcetProof Require Import BudgetScanWork.
Extraction Language OCaml.
Extraction "count_list.ml" budget_string_work budget_documents_work budget_nested_work.
''')
        (out / "test.ml").write_text('''
open Big_int_Z
open Count_list
let z = big_int_of_int
let () =
 let large=List.init 600000 (fun _->'x') in
 let ok,work=budget_string_work(z 600000)large in
 assert(ok && eq_big_int work(z 600001));
 let ok,work=budget_string_work(z 0)large in
 assert(not ok && eq_big_int work(z 1));
 let limits={collecting_document_limit=z 2; collecting_obligation_limit=z 0} in
 let ok,work=budget_documents_work limits ['a';'b';'c'] large large in
 assert(not ok && eq_big_int work(z 4));
 let ok,work=budget_documents_work limits ['a';'b'] ['c'] [] in
 assert(ok && eq_big_int work(z 8));
 let visits=ref 0 in
 let size,work=budget_nested_work (fun xs->incr visits; xs) [[z 1;z 2];[];[z 3]] in
 assert(!visits=3 && eq_big_int size(z 3) && eq_big_int work(z 10));
 print_endline "Budget scans: exact limit, early rejection, nested rows, large document."
''')
        subprocess.run(["rocq", "c", "-Q", str(args.proofs.resolve()),
                        "WcetProof", "Extract.v"], cwd=out, check=True)
        subprocess.run(["ocamlfind", "ocamlopt", "-package", "zarith", "-linkpkg",
                        "count_list.mli", "count_list.ml", "test.ml", "-o", "check"],
                       cwd=out, check=True)
        subprocess.run([str(out / "check")], check=True)


if __name__ == "__main__":
    main()
