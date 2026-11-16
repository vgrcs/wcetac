#!/usr/bin/env python3
"""Extract and test the counted container guard (not total decoder cost).

Run inside the pinned switch, with the compiled proof directory as argument.
All generated files stay in a temporary directory.
"""
import argparse
from pathlib import Path
import subprocess
import tempfile


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('proofs', type=Path)
    args = parser.parse_args()
    with tempfile.TemporaryDirectory(prefix='wcetac-wire-size-') as directory:
        out = Path(directory)
        (out/'Extract.v').write_text('''
From Stdlib Require Import ZArith Extraction ExtrOcamlBasic ExtrOcamlNatBigInt ExtrOcamlZBigInt.
From WcetProof Require Import Wire.
Extraction Language OCaml.
Extract Constant Z.to_nat => "(fun z -> Big_int_Z.max_big_int Big_int_Z.zero_big_int z)".
Extraction "guard.ml" read_size_with_work.
''')
        (out/'test.ml').write_text('''
open Big_int_Z
let z = big_int_of_int
let check tokens expected_count expected_work =
  let result, work = Guard.read_size_with_work tokens in
  assert (eq_big_int work (z expected_work));
  match result, expected_count with
  | None, None -> ()
  | Some (count, rest), Some expected ->
      assert (eq_big_int count (z expected));
      assert (rest == List.tl tokens)
  | _ -> failwith "wrong guard result"
let () =
  check [] None 1;
  check [z (-1);z 42] None 2;
  check [z 0;z 42] (Some 0) 2;
  check [z 3;z 42;z 99] None 4;
  check [big_int_of_string "1000000000000000000000000000000";z 42;z 99] None 4;
  List.iter (fun n ->
    let suffix = List.init n (fun _ -> z 99) in
    check (z 1::z 42::suffix) (Some 1) 3;
    check (z 0::suffix) (Some 0) 2) [0;1;1000;100000];
  print_endline "Extracted guard: 13 cases passed; suffix-independent work."
''')
        subprocess.run(['rocq','c','-Q',str(args.proofs.resolve()),'WcetProof',
                        'Extract.v'], cwd=out, check=True)
        subprocess.run(['ocamlfind','ocamlopt','-package','zarith','-linkpkg',
                        'guard.mli','guard.ml','test.ml','-o','test'], cwd=out, check=True)
        subprocess.run([str(out/'test')], cwd=out, check=True)


if __name__ == '__main__':
    main()
