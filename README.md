# WCETAC

WCETAC contains a Rocq development for supported WCET certificate profiles,
OCaml evidence producers and independent checking executables, and the existing
Haskell application. Their roles and guarantees are distinct.

## Source map

- [Rocq development](formal/README.md): semantics, abstract operations,
  invariant/count/timing/LP proofs and profile-specific acceptance theorems.
  This document also retains historical milestone descriptions; use exact
  theorem/profile records when assessing present scope.
- [Maintained OCaml sources and build map](formal/runtime/README.md): producers,
  CLI wrappers, tests and their generated-kernel dependencies.
- [Extraction definitions](formal/extraction): generate OCaml kernels into build
  directories. Generated copies are not the source to edit.
- `app/`, `src/`, `tests/`, `wcetac.cabal`: existing Haskell application and tests;
  see the [original application README](README). Haskell is not the extracted
  consumer kernel.
- [Current journal](paper/journal/CURRENT-STATUS.txt): authoritative
  working manuscript, with its editorial provenance and rebuilt PDF.
- [Selected companion sources](paper/companions/README.md): fixpoint and flow
  notes, scope covers and build instructions.
- [Auxiliary reading guide](paper/auxiliary/READING-GUIDE.txt): selected companions
  versus historical reports and superseded reconstructions.
- [Reorganization proposal](docs/REPOSITORY-REORGANIZATION-PROPOSAL.txt): staged
  migration; the source paths above remain in force.

## Scope and evidence

Invariant coverage, traversal bounds, service timing and exact LP validation
are separate obligations. Local and LR services have different assumptions;
shared service currently concerns instruction fetch. The register/control and
aligned Word32 memory profiles must not be conflated with every earlier numeric
profile or with the scope of constructive LR/RR execution-existence theorems.

Handwritten producer search and GLPK generate untrusted evidence. The extracted
consumer checks independently; its CLI wrapper, extraction/runtime and input
handling have their documented trust boundaries. Acceptance does not certify
physical hardware correspondence or exact concrete WCET.

Dated `audit/` records describe their own source checkpoints and validation
scope. Build logs, document hashes and theorem locators are not substitutes for
kernel validation. A reports-only archive or reader supplement does not contain
the complete proof evidence unless its own manifest explicitly says so.

## Journal build

Run `python3 scripts/build_journal.py`. Generated output goes to
`build/paper/journal/`; the retained reviewed PDF remains in `paper/journal/`.
Historical paths are mapped in `releases/manifests/path-map.json`.
