"""Build a plain-text mathematical ledger and check display-label coverage.

This checks coverage of numbered displays, not mathematical truth.
"""
import json
from pathlib import Path
import re

ROOT = Path(__file__).resolve().parent
MAIN = ROOT / "fixpoint-calculation-validation.tex"


def expanded_source(path):
    content = path.read_text()
    def include(match):
        name = match.group(1)
        if name == "formula-ledger":
            return ""
        return expanded_source(ROOT / (name + ".tex"))
    return re.sub(r"\\input\{([^}]+)\}", include, content)


source = expanded_source(MAIN)
labels = re.findall(r"\\label\{(eq:[^}]+)\}", source)
assert len(labels) == len(set(labels)), "Duplicate equation labels"
displays = re.findall(r"\\begin\{equation\}(.*?)\\end\{equation\}", source, re.S)
assert len(displays) == len(labels), "Each numbered display needs one label"
for display in displays:
    assert len(re.findall(r"\\label\{eq:[^}]+\}", display)) == 1
ledger = json.loads((ROOT / "formula-ledger.json").read_text())
assert set(ledger) == set(labels), {
    "missing": sorted(set(labels) - set(ledger)),
    "extra": sorted(set(ledger) - set(labels)),
}
tex = [r"\section{Plain-text formula ledger}", r"\label{sec:formula-ledger}",
       "Every numbered display has a plain-text transcription below. "
       "This ledger is a reading aid; hypotheses and proofs remain in the body. "
       r"In abstract formulas, \texttt{<=} denotes the precision order. "
       "For endpoints and indices it denotes ordinary numerical order. "
       r"\texttt{subset} denotes inclusion (allowing equality); "
       r"\texttt{join} and \texttt{meet} denote least upper and greatest lower bounds. "
       r"\texttt{bottom}, \texttt{top}, \texttt{widen}, and \texttt{narrow} "
       "transcribe their mathematical symbols. "
       r"\texttt{[N]} means the indices from zero up to, but excluding, N." + "\n"]
plain = ["PLAIN-TEXT FORMULA LEDGER", "See the PDF for equation numbers and hypotheses.", ""]
for label in labels:
    title, body = ledger[label]
    assert body.isascii(), f"Non-ASCII ledger formula: {label}"
    assert max(map(len, body.splitlines())) <= 86, f"Long ledger line: {label}"
    tex.extend([r"\par\medskip\noindent\begin{minipage}{\linewidth}",
                r"\textbf{Equation~\eqref{" + label + "}: " + title + ".}",
                r"\begin{Verbatim}[fontsize=\footnotesize]", body, r"\end{Verbatim}",
                r"\end{minipage}"])
    plain.extend([label + " -- " + title, body, ""])
(ROOT / "formula-ledger.tex").write_text("\n".join(tex) + "\n")
(ROOT / "formula-ledger.txt").write_text("\n".join(plain))
print(f"Ledger covers {len(labels)} numbered displays.")
