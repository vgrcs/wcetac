# Menhir's verified parser library

These eleven Rocq source files and `LICENSE` are unchanged copies from Menhir
20260209, commit `0c6d021629bafa2fa32302d01d9594d2a026ec75`. The archive and
individual file hashes are recorded in `provenance.json`. The source archive
was recovered from the existing isolated opam cache and checked against the
checksum already present in `formal/dependencies.lock`.

The library is **LGPL-3.0-or-later**, separately from this repository's BSD
project sources. Preserve its copyright headers and complete license when
redistributing sources or an extracted parser. The generator is an existing
locked build dependency; it does not execute in the certificate consumer.

## Reproducing the library build

Do not install into the user's global proof environment. With the locked
Rocq 9.1.1, Stdlib 9.0.0 and OCaml 4.14.2 tools on `PATH`, copy the eleven
`.v` files to an empty build directory and run there:

```sh
rocq makefile -R . MenhirLib \
  Alphabet.v Automaton.v Grammar.v Interpreter.v Interpreter_complete.v \
  Interpreter_correct.v Main.v Validator_classes.v Validator_complete.v \
  Validator_safe.v Version.v -o RocqMakefile
make -f RocqMakefile -j2
rocq check -R . MenhirLib MenhirLib.Main MenhirLib.Version
```

Use `-R /path/to/that/build MenhirLib` when compiling project parsers. The
upstream makefile uses the legacy `coq_makefile` command; using `rocq makefile`
avoids installing additional compatibility packages. No library source
adaptation is needed on the selected stack. Deprecated `From Coq` warnings
are expected. The project build performs the same compilation in its own
scratch directory.

## Generated parser interface

Generate a parser with the matching, already locked generator:

```sh
menhir --coq Parser.vy
rocq c -R /path/to/that/build MenhirLib Parser.v
```

On Rocq 9.1.1, the generated module alias
`Module MenhirLibParser := MenhirLib.Main.Make Aut.` compiles but fails the
standalone checker's module signature check. Expand only this boundary to:

```coq
Module MenhirLibParser.
Include MenhirLib.Main.Make Aut.
End MenhirLibParser.
```

The expanded form passes standalone checking without weakening its options.
No automaton, semantic action or theorem statement changes. `check.py`
reproduces the library build, generates the small grammar in `smoke/`, applies
this exact compatibility rewrite, audits its four generated theorems and runs
full recursive kernel checking. Run it with the pinned tools on `PATH`:

```sh
python3 formal/vendor/coq-menhirlib/check.py --build-dir /tmp/wcetac-menhir-check
```

Its `validation.json` records both generated source hashes and every command.

The project's assembly parser uses `menhir --coq --coq-no-complete`. This
retains `safe` and `document_correct` but omits unused completeness tables and
the generated completeness theorem. Those tables cause expensive standalone
checking when the generic completeness functor is instantiated by the larger
assembly grammar. Parser soundness suffices for the consumer; complete byte
consumption is still proved separately in `AssemblyParse`. All eleven
unchanged generic library modules, including their completeness proofs, remain
in the independent kernel check. The smaller library smoke grammar continues
to test all four generated theorems.

Leave the generated version check enabled. For a start symbol `document`,
the generated file contains `safe`, `complete`, `document_correct` and
`document_complete`. Successful parsing implies the existence of a grammar
parse tree whose semantic value is the returned result; it also records the
consumed token prefix and remaining buffer. Completeness is a separate
theorem. The interpreter takes logarithmic fuel and can return `Timeout_pr`;
the consumer must classify exhaustion as `Unknown`.

**Token correctness and complete byte consumption are project obligations.**
The library does not provide an assembly lexer. A verified lexer must relate
every token and payload to the input bytes. The grammar must require an
explicit end token, and that token must occur only at the actual input end.
Merely ignoring the returned buffer would not establish whole-input parsing.
The generated grammar's semantic actions also require a project proof that
their result is the intended typed program, including layout and entry.

## Proof and extraction boundary

There are no global `Axiom` declarations in these sources. `Parameter`
declarations occur in module signatures (`Grammar`, `Automaton`, and
`Alphabet`), and section hypotheses become theorem premises. Generated
grammar/automaton definitions instantiate these interfaces. On the pinned
stack, a generated two-production smoke grammar's `safe`, `complete`,
`document_correct`, and `document_complete` are closed under the global
context; independent kernel checking also checks their library dependencies.
Audit each project parser's instantiated theorems rather than treating an
uninstantiated functor signature as a global semantic assumption.

Generated extraction directives erase validator-only tables using
`assert false`. These tables are construction-time proof machinery, not
runtime parser inputs. The executable root must be the validated parser;
do not expose the validator tables as executable consumer operations. Test
the actual extracted parser and retain the existing extraction/runtime
assumption inventory.
