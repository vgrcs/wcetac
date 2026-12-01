# WCETAC

WCETAC provides mechanized worst-case execution-time certificate checking,
OCaml evidence producers, and examples for supported assembly programs.

Based on V. Rodrigues, B. Akesson, M. Florido, S. Melo de Sousa, J. P. Pedroso
and P. Vasconcelos, *Certifying execution time in multicores*, Science of
Computer Programming 111, 505–534 (2015),
[doi:10.1016/j.scico.2015.06.006](https://doi.org/10.1016/j.scico.2015.06.006).
The original Haskell prototype and complete original experimental dataset are
not included in the current source tree. This repository provides the later
Rocq/OCaml development and its supported examples.

## Read the paper

- [Reviewed journal manuscript](paper/journal/article.pdf), with
  [LaTeX sources and reproduction instructions](paper/journal/README.md).
- [Mathematical companion notes](paper/companions/README.md): fixed-point
  calculation and validation, and capacitated-flow optimization.

## Build and use

Start with the [proof build instructions](formal/README.md) to install the pinned
Rocq/OCaml environment. Then follow the [executable build and usage guide](ocaml/README.md)
to generate certificates and run the independent checkers.

- `formal/`: semantics, proofs, extraction, regression tests and model inputs.
- `ocaml/`: maintained producers, checker wrappers and supporting code.
- `examples/assembly-counts/`: standalone value/count examples.
- `paper/journal/evidence/`: the paper's countdown certificate and numerical data.

The producer uses GLPK to propose optimization witnesses. The consumer checks
exact evidence independently and does not invoke an optimizer. Invariant
coverage, traversal bounds, service timing and LP validation are separate checks.

## Supported scope

The supported CFG profiles cover register/control operations and aligned Word32
loads/stores. Local service and LR service have separate model assumptions;
shared service currently concerns instruction fetch. Consult each theorem's
hypotheses and the [service documentation](formal/LR_RESOURCE_REFINEMENT.md).
Acceptance is relative to the declared machine model, not a physical-hardware
refinement or an assertion of exact concrete WCET.

The mathematical guarantees concern the proved definitions. Extracted execution
also depends on the OCaml compiler/runtime, numerical bindings and I/O wrappers.
See the [license](formal/LICENSE) and [dependency notices](formal/notices/index.json).
