#!/usr/bin/env python3
"""Check natural and rational parser structural work."""
import argparse
from pathlib import Path
import subprocess
import tempfile


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("proofs", type=Path)
    args = parser.parse_args()
    with tempfile.TemporaryDirectory(prefix="wcetac-wire-scalars-") as directory:
        out = Path(directory)
        (out / "Extract.v").write_text('''
From Stdlib Require Import Extraction ExtrOcamlBasic ExtrOcamlNatBigInt ExtrOcamlZBigInt ExtrOcamlString.
From WcetProof Require Import WireScalarWork WireParserWork.
Extraction Language OCaml.
Extraction "count_list.ml" read_list_work read_nat_work read_q_work.
''')
        (out / "test.ml").write_text('''
open Big_int_Z
let z = big_int_of_int
let () =
 let (result,work) = Count_list.read_nat_work [z (-1);z 4] in
 assert (result = None && eq_big_int work (z 2));
 let (result,work) = Count_list.read_nat_work [z 7;z 4] in
 assert (result = Some(z 7,[z 4]) && eq_big_int work (z 2));
 List.iter (fun d ->
   let (result,work) = Count_list.read_q_work [z 3;z d;z 4] in
   assert (result = None && eq_big_int work (z 3))) [0;-2];
 let (result,work) = Count_list.read_list_work Count_list.read_q_work [z 2;z 1;z 2;z 3;z 4;z 8] in
 (match result with Some(qs,rest) -> assert(List.length qs = 2 && rest = [z 8]) | None -> assert false);
 assert (eq_big_int work (z 13));
 print_endline "Scalar parsing: signed naturals, denominators and rational lists checked."
''')
        subprocess.run(["rocq", "c", "-Q", str(args.proofs.resolve()),
                        "WcetProof", "Extract.v"], cwd=out, check=True)
        subprocess.run(["ocamlfind", "ocamlopt", "-package", "zarith", "-linkpkg",
                        "count_list.mli", "count_list.ml", "test.ml", "-o", "check"],
                       cwd=out, check=True)
        subprocess.run([str(out / "check")], check=True)


if __name__ == "__main__":
    main()
