CAPACITATED NETWORK FLOWS
LP Relaxation, Duality, and Exact Certificates
Mathematical technical note, version 1.1, 19 November 2026

CONTENTS

capacitated-flows.tex       Complete, self-contained LaTeX main text.
figures/feasible-sets.pdf   Vector illustration included by the main text.
plot_feasible_sets.py      Optional figure regeneration script.
review-transcript.json     Plain-text formulas, tables, figure data and locators.
build_appendix.py          Creates and appends the extractable Appendix B.
build.py                   Portable build script for the complete PDF.
fonts/                    Embedded transcript fonts and their license.
consensus-review-prompt-10000.txt  Exactly 10,000-character PDF review prompt.
README.txt                 This file.

SCOPE

The note treats linear optimization over finite directed multigraphs with
prescribed integer balances, finite nonnegative integer edge capacities,
signed rational objective coefficients, and a nonempty feasible set.
It proves integral-vertex and integral-optimum results, equality of the
integer/rational/real primal optima, rational dual attainment, and sufficiency
of exact matching primal and dual witnesses.

The generic bounded rational LP proofs do not assume total unimodularity.
The incidence/TU proof supplies the separate integrality conclusion.
All common definitions and notation are in Section 2. Framed source
attributions identify precise theorem/definition locators and conventions.
Appendix A records source versions and direct historical page links.
Appendix B provides a plain-text transcription for reliable equation access.

VERSION 1.1

The mathematical theorem statements and proof arguments are unchanged.
This version makes the universal bound quantifier in Hoffman-Kruskal's
condition (1.5) explicit, distinguishes it from condition (1.7), and adds
direct links to physical pages in the 28-page facsimile. Heller-Tompkins is
credited as stated in Hoffman-Kruskal's Theorem 3, with that numbering
explicitly attached to the Hoffman-Kruskal article. Appendix B locations
are resolved from the new main text; the new review prompt is PDF-only.

BUILD

Install Python 3, pypdf, reportlab, and a standard TeX distribution with
pdflatex and these packages: fontenc, lmodern, amsmath, amssymb, amsthm,
geometry, xcolor, booktabs, longtable, array, framed, fancyhdr, needspace,
graphicx, placeins, hyperref, and microtype. Standard Computer Modern,
Latin Modern, and AMS font maps are used. The supplied Liberation Sans
fonts are embedded in Appendix B; their license is in fonts/LICENSE.txt.

Run:
    python3 build.py

The complete output is capacitated-network-flows-v1.1.pdf in this directory.
The intermediate capacitated-flows.pdf contains the LaTeX main text only.
Appendix files and resolved transcript data are written to build/.

The vector figure is supplied, so no plotting packages are needed to build
the note. To regenerate it, install Matplotlib and NumPy, then run:
    python3 plot_feasible_sets.py

For a review, supply the complete PDF and paste the prompt file's contents.
The prompt has exactly 10,000 ASCII characters including spaces and LF line
breaks, with no trailing newline. No source ZIP is needed by the reviewer.

The PDF contains the complete mathematical argument. No proof assistant,
executable checker or supplementary code is required to read it. Appendix B
is an access aid and does not replace or extend the proofs in the main text.
