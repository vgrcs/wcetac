#!/bin/sh
set -eu
cd "$(dirname "$0")"
(cd 01-fixpoint-calculation-validation-v1.2 && pdflatex -interaction=nonstopmode -halt-on-error fixpoint-calculation-validation.tex >/dev/null && pdflatex -interaction=nonstopmode -halt-on-error fixpoint-calculation-validation.tex >/dev/null)
(cd 02-capacitated-network-flows-v1.1 && pdflatex -interaction=nonstopmode -halt-on-error capacitated-flows.tex >/dev/null && pdflatex -interaction=nonstopmode -halt-on-error capacitated-flows.tex >/dev/null)
(cd 03-semantic-foundations-execution-to-flow-2026-11-25 && lualatex -interaction=nonstopmode -halt-on-error WCETAC-semantic-foundations-execution-to-flow-2026-11-25.tex >/dev/null && lualatex -interaction=nonstopmode -halt-on-error WCETAC-semantic-foundations-execution-to-flow-2026-11-25.tex >/dev/null)
(cd 04-operational-semantics-mathematical-foundations-2026-11-25 && lualatex -interaction=nonstopmode -halt-on-error WCETAC-operational-semantics-mathematical-foundations-2026-11-25.tex >/dev/null && lualatex -interaction=nonstopmode -halt-on-error WCETAC-operational-semantics-mathematical-foundations-2026-11-25.tex >/dev/null)
echo "Compiled four standalone LaTeX technical notes."
