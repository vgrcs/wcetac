WCETAC multicore rewrite: independent technical reports
======================================================

Status: substantive first drafts for author review, 18 November 2026.
Proof baseline: 65c4a17. Proof sources and historical papers are unchanged.

Build from this directory:
  python3 audit.py
  python3 build.py

Requirements: Python 3, latexmk, pdfLaTeX with the packages in shared/preamble.tex,
and Poppler pdfinfo. The scripts do not rebuild the Rocq project or run GLPK.

Read build/00-alignment.pdf first. Reports 01 through 06 are independently
readable PDFs. Their TeX lives in reports/; shared/ defines common notation and
bibliography. Builds, locator/source identity checks and hashes are recorded
under build/. The locator audit is not a proof of the English paraphrases.

Documents:
  00 Editorial alignment, section structure, review disposition and remaining work
  01 Architecture, foundations and focused related work
  02 Value analysis, potentials, architectural counts and progress
  03 Collecting cache/pipeline coverage and local/LR timing
  04 Flow LP, exact primal/dual certificates and scoped integrality
  05 One-pass checking, acceptance composition and operation cost
  06 LR service, pending completion, representation and round-robin instance

Author-review topics are stated in 00-alignment. The integrated draft includes
measurements of the retained examples, not a representative or comparative
performance study. No submission-readiness claim is made. No modifications to the proof system are proposed by the writing work.

The first integrated synthesis is manuscript/multicore-revision.tex, built as
build/multicore-revision.pdf. It complements the standalone reports and is not
yet a submission-ready paper: broader evaluation and author review remain.

Fresh illustrative witnesses (not performance benchmarks) are retained under
examples/countdown. Regenerate with:
  python3 reproduce_example.py /path/to/producer-build
The build must contain wcetac-cfg-producer, wcetac-cfg-source-verify and cfg_glpk.py.
Production needs Python/GLPK; the separate consumer runs without external tools
on PATH. The example also checks rejection of a cross-model certificate.

Broader illustrative suite (six programs, local and LR profiles):
  python3 reproduce_suite.py /path/to/producer-build
This additionally needs wcetac-memory-producer and wcetac-memory-source-verify.
The suite uses the repository example models, not the modified LR countdown
model above. Results and exact inputs are retained under examples/suite.

Measurements of the retained suite:
  python3 measure_suite.py
Requires GNU /usr/bin/time and the exact executable paths/hashes recorded by
reproduce_suite.py. One warm-up and seven measured pairs per case. Raw samples
and environment are in examples/suite/measurements.json. These small-example
measurements do not establish comparative performance or asymptotic scaling.

Delivery map: DELIVERY.txt.
Regenerate and byte-check the review archive with:
  python3 package.py
This validates the retained records and rebuilds the PDFs; it does not rerun
production, measurements or the Rocq kernel.
