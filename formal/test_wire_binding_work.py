#!/usr/bin/env python3
"""Check independent input token identity accounting."""
import argparse
from pathlib import Path
import subprocess
import tempfile


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("proofs", type=Path)
    args = parser.parse_args()
    with tempfile.TemporaryDirectory(prefix="wcetac-wire-binding-") as directory:
        out = Path(directory)
        (out / "Extract.v").write_text('''
From Stdlib Require Import Extraction ExtrOcamlBasic ExtrOcamlNatBigInt ExtrOcamlZBigInt.
From WcetProof Require Import WireBindingWork Wire.
Extraction Language OCaml.
Extraction "count_list.ml" wire_bind_tokens_work wire_integer_list_equal.
''')
        (out / "test.ml").write_text('''
open Big_int_Z
let z = big_int_of_int
let () =
 List.iter (fun (program,model,claimed_program,claimed_model) ->
   let result,work = Count_list.wire_bind_tokens_work program model claimed_program claimed_model in
   assert (result = (Count_list.wire_integer_list_equal program claimed_program && Count_list.wire_integer_list_equal model claimed_model));
   assert (le_big_int work (z (2*(List.length program+List.length model)+3))))
   [([],[],[],[]); ([z 1],[z 2],[z 1],[z 2]);
    ([z 1],[z 2],[z 9],[z 2]); ([z 1],[z 2],[z 1],[]);
    (List.init 4096 z,[],List.init 4096 z,[])];
 print_endline "Input binding: equality, unequal tokens, length mismatch and linear traversal checked."
''')
        subprocess.run(["rocq", "c", "-Q", str(args.proofs.resolve()),
                        "WcetProof", "Extract.v"], cwd=out, check=True)
        subprocess.run(["ocamlfind", "ocamlopt", "-package", "zarith", "-linkpkg",
                        "count_list.mli", "count_list.ml", "test.ml", "-o", "check"],
                       cwd=out, check=True)
        subprocess.run([str(out / "check")], check=True)


if __name__ == "__main__":
    main()
