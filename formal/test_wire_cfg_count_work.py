#!/usr/bin/env python3
"""Check current CFG affine-field parser work."""
import argparse
from pathlib import Path
import subprocess
import tempfile


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("proofs", type=Path)
    args = parser.parse_args()
    with tempfile.TemporaryDirectory(prefix="wcetac-wire-cfg-fields-") as directory:
        out = Path(directory)
        (out / "Extract.v").write_text('''
From Stdlib Require Import Extraction ExtrOcamlBasic ExtrOcamlNatBigInt ExtrOcamlZBigInt ExtrOcamlString.
From WcetProof Require Import WireCfgCountWork NumericInputWire RegisterIdentity CfgCertificateWire.
Extraction Language OCaml.
Extraction "count_list.ml" read_register_work cfg_read_term_work cfg_read_zpair_work numeric_register_table register_tag cfg_read_term cfg_read_zpair.
''')
        (out / "test.ml").write_text('''
open Big_int_Z
let z = big_int_of_int
let () =
 List.iter (fun name ->
   let tag = Count_list.register_tag name in
   let (result,work) = Count_list.read_register_work [tag] in
   assert (result = Some(name,[]) && le_big_int work (z 25));
   let input = [tag;z (-2);z 9] in
   let (term,_) = Count_list.cfg_read_term_work input in
   assert (term = Count_list.cfg_read_term input)) Count_list.numeric_register_table;
 let (result,work) = Count_list.read_register_work [z (-1)] in
 assert (result = None && eq_big_int work (z 25));
 let (result,work) = Count_list.cfg_read_zpair_work [z 4;z (-7);z 9] in
 assert (result = Some((z 4,z (-7)),[z 9]) && eq_big_int work (z 5));
 let (result,work) = Count_list.cfg_read_term_work [z 0] in
 assert (result = None && eq_big_int work (z 5));
 print_endline "CFG affine fields: all register tags, aliases, signed pairs and truncation checked."
''')
        subprocess.run(["rocq", "c", "-Q", str(args.proofs.resolve()),
                        "WcetProof", "Extract.v"], cwd=out, check=True)
        subprocess.run(["ocamlfind", "ocamlopt", "-package", "zarith", "-linkpkg",
                        "count_list.mli", "count_list.ml", "test.ml", "-o", "check"],
                       cwd=out, check=True)
        subprocess.run([str(out / "check")], check=True)


if __name__ == "__main__":
    main()
