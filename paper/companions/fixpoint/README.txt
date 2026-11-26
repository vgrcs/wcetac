FIXPOINT CALCULATION AND FIXPOINT VALIDATION IN ABSTRACT INTERPRETATION
Version 1.2 -- 19 November 2026

Main document
  fixpoint-calculation-validation.tex
  compiled/fixpoint-calculation-validation.pdf (included in the release ZIP)

Version 1.2 revision
  The address carrier is now identified explicitly as a modeling choice.
  The modular-shift soundness argument displays the unit of its Galois
  connection. Normalized successor coverage, freshness/coherence preservation
  and sound finite reification are listed separately. The generator discussion
  distinguishes a total monotone semantic specification from an executable
  realization and includes a counterexample to automatic monotonicity of a
  top-on-failure extension. Validation continues to reject unsupported cases.

  REVISION-NOTES-v1.2.txt records the dispositions of the external review.
  consensus-review-prompt-v1.2.txt contains the new review prompt, below the
  10,000-character limit. Review-process details remain outside the paper.

This is a standalone mathematical note for a reviewer of the invariant
calculation and validation part of the WCET project. It preserves those two
terms and the thesis's semantics-first, calculational approach. The proofs
in the PDF are complete under their stated hypotheses; the reviewer does
not need to follow declarations in a proof assistant to read them.

CONTENTS
  1. Purpose and scope; assumptions/objective box first in Section 1.
  2. Related work, definitions and common notation, including the Galois
     connection, soundness, widening, intervals, semantic completion,
     finite rows and contracts.
  3. Explicit value, cache, pipeline and coherent boundary domains:
     elements, orders, meanings, operations and Galois connections.
  4. Collecting semantics and complete-lattice/continuous fixpoint results.
  5. Abstract semantics, soundness, location equations and block prefixes.
  6. Fixpoint calculation: exact worklists, widening, fixed thresholds,
     finite narrowing.
  7. Fixpoint validation: initial coverage, transition closure, accepted
     inductive enclosure, coverage-format limits and one-pass work counts.
  8. Integer interval example, nonleast accepted candidate and counterexamples.
  9. Exported guarantees and dependencies in the wider WCET argument.
 10. Precise source versions and locators, followed by the bibliography.
  Appendix A. Plain-text transcription of every numbered display.

BUILD
  Requirements: Python 3, latexmk, a normal TeX Live or MiKTeX installation,
  pdfLaTeX, Latin Modern fonts, AMS packages, mathtools, tcolorbox, PGF/TikZ,
  microtype, fancyhdr, fancyvrb, hyperref, and Poppler pdfinfo/pdftotext.

  From this directory:
    python build.py

  The script regenerates formula-ledger.tex and formula-ledger.txt from
  formula-ledger.json, then writes the PDF and extracted text to build/.
  It checks that every numbered display has exactly one ledger entry and
  flags compilation/reference/overflow problems. These are document checks,
  not proofs of the mathematics or of an implementation.

  Figures are original vector drawings embedded in the LaTeX source.
  No external figure file is required. Figure captions explicitly identify
  literature/thesis adaptations and new worked instances.

MATHEMATICAL SCOPE
  Acceptance proves initial inclusion and inductive coverage of every finite
  prefix of the specified transition relation. It need not establish a least
  annotation or exact fixpoint equality. The validator checks immutable
  candidate rows against independently defined program/model operations;
  successor obligations depend on the source rows, but coverage references
  cannot select which obligations are generated.

  Abstract-domain completeness, representation bestness, transformer soundness,
  finite calculation, evidence acceptance and concrete progress remain distinct.
  The finite-threshold bound concerns fixed finite components, not unrestricted
  dynamic-row producers. Section 3 defines the machine-word domain separately
  from the mathematical integers used in the worked loop. Cache information
  uses must promises and an exact fully associative LRU universe (or one LRU
  set); missing promises mean unknown. Whole pipeline alternatives retain
  captured operands, buffered results, global caches and saved cache states.
  The CFG meaning includes common-register agreement and explicit occurrence
  normalization/freshness. Timed and clock-free interpretations are distinct.

  Invariant analysis is not limited to loop-bound inference. Its exported
  state properties may support separate traversal and timing arguments.
  Finite invariant calculation and validation do not establish program
  termination, traversal bounds or WCET. A sound partial row generator alone
  does not supply a total monotone domain transformer for calculation.

SOURCE AND RESEARCH RECORD
  FORMAL-CORRESPONDENCE.txt maps the mathematical interfaces to declarations
  inspected in the current supplied formal sources, recording differences.
  It is separate from the PDF's self-contained proofs.

  provenance/primary-sources.md and provenance/thesis-background.md record
  the primary-source and historical-manuscript checks. They are research
  evidence, not instructions or additional assumptions for the PDF.

  The version 1.1 domain audit is recorded in provenance/value-domains.md,
  provenance/cache-pipeline-domains.md, provenance/thesis-domains.md and
  provenance/domains-source-locators.md. The mathematical presentation makes
  finite representation boundaries explicit without changing the model.

  The Consensus literature report is supplied separately, unchanged, at:
  https://consensus.app/search/research-the-published-mathematical-conventions-ne/LsUTzFdlTFSsEJ5EPY6w1g/

  The subsequent domain-terminology research report is reproduced unchanged
  as provenance/consensus-domains-research.md, from:
  https://consensus.app/search/check-published-mathematical-terminology-and-prese/kIGpqCf2RhK0PH02m1v-hA/
  It is literature research, not an independent review of this revised PDF.

  Exact definitions, statement types and locators in the note were checked
  against primary texts. The note's proofs do not rely on the Consensus
  report as a mathematical authority. Third-party papers and the original
  thesis PDF are not redistributed in this source package; the bibliography
  and provenance record identify them.

REVIEW RECORD
  REVIEW-AND-VALIDATION.txt records the current scope of mathematical review,
  source-locator checking, formula transcription checking and visual QA.
  Historical measurements and examples are not current implementation evidence.
