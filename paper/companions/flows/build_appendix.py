"""Append an extractable mathematical transcript to the compiled note.

Requires pypdf and reportlab. Run build.py to build the whole document.
Page references are resolved from the LaTeX auxiliary file after compilation.
"""
from pathlib import Path
import json
import re
from xml.sax.saxutils import escape

from pypdf import PdfReader, PdfWriter
from reportlab.lib import colors
from reportlab.lib.enums import TA_LEFT
from reportlab.lib.pagesizes import A4
from reportlab.lib.styles import ParagraphStyle
from reportlab.platypus import SimpleDocTemplate, Paragraph, KeepTogether
from reportlab.pdfbase import pdfmetrics

root = Path(__file__).resolve().parent
main_pdf = root / "capacitated-flows.pdf"
main_pages = len(PdfReader(main_pdf).pages)
aux = (root / "capacitated-flows.aux").read_text(encoding="utf-8")
data = json.loads((root / "mathematical-transcript.json").read_text(encoding="utf-8"))
build = root / "build"
build.mkdir(exist_ok=True)


def page_of(label):
    pattern = r"\\newlabel\{" + re.escape(label) + r"\}\{\{[^}]*\}\{(\d+)\}"
    match = re.search(pattern, aux)
    if match is None:
        raise ValueError(f"Missing page label: {label}; compile LaTeX first.")
    return int(match.group(1))


for item in data["formulas"]:
    page = page_of("transcript:" + item["id"])
    item["location"] = re.sub(r"^Page \d+,", f"Page {page},", item["location"])

for section, label in zip(data["tables"],
                          ["sec:symbols", "sec:dependencies", "fig:feasible-sets", "app:sources"]):
    section["title"] = re.sub(r"\([^)]*page \d+\)",
                              f"(main text page {page_of(label)})", section["title"])


body = ParagraphStyle("Body", fontName="Helvetica", fontSize=10.3,
                      leading=13.5, spaceAfter=6, textColor=colors.HexColor("#172b38"),
                      alignment=TA_LEFT)
title = ParagraphStyle("Title", parent=body, fontName="Helvetica-Bold",
                       fontSize=19, leading=24, spaceAfter=14)
heading = ParagraphStyle("Heading", parent=body, fontName="Helvetica-Bold",
                         fontSize=13, leading=17, spaceBefore=12,
                         spaceAfter=8, keepWithNext=True)
label_style = ParagraphStyle("Label", parent=body, fontName="Helvetica-Bold",
                             fontSize=10, leading=13, spaceBefore=5,
                             spaceAfter=4, keepWithNext=True)


def para(text, style=body):
    return Paragraph(escape(text), style)


def page_furniture(canvas, doc):
    canvas.saveState()
    width, height = A4
    canvas.setStrokeColor(colors.HexColor("#658194"))
    canvas.setLineWidth(.35)
    canvas.line(50, height-44, width-50, height-44)
    canvas.setFont("Helvetica", 9)
    canvas.setFillColor(colors.HexColor("#18384c"))
    canvas.drawString(50, height-35, "Capacitated network flows")
    canvas.drawRightString(width-50, height-35, "Plain-text mathematical transcript")
    canvas.drawString(50, 31, "19 November 2026 | Version 1.1")
    canvas.drawRightString(width-50, 31, str(main_pages+doc.page))
    canvas.restoreState()


story = [para("Appendix B. Plain-text mathematical transcript", title)]
for paragraph in data["intro"]:
    story.append(para(paragraph))
story.append(para("B.1 Displayed mathematics", heading))
for item in data["formulas"]:
    story.append(KeepTogether([
        para(f'{item["id"]} - {item["location"]}', label_style),
        para("Formula text: " + item["text"]),
    ]))
for section in data["tables"]:
    story.append(para(section["title"], heading))
    for paragraph in section["items"]:
        story.append(KeepTogether([para(paragraph)]))

appendix = build / "mathematical-transcript-appendix.pdf"
doc = SimpleDocTemplate(str(appendix), pagesize=A4,
                        leftMargin=50, rightMargin=50, topMargin=62,
                        bottomMargin=55, title="Plain-text mathematical transcript")
doc.build(story, onFirstPage=page_furniture, onLaterPages=page_furniture)

output = root / "capacitated-network-flows-v1.1.pdf"
writer = PdfWriter()
writer.append(main_pdf, import_outline=True)
writer.append(appendix, import_outline=False)
writer.add_outline_item("Appendix B. Plain-text mathematical transcript", main_pages)
writer.add_metadata({
    "/Title": "Capacitated Network Flows: LP Relaxation, Duality, and Exact Certificates",
    "/Subject": "Version 1.1; complete mathematical note with plain-text transcript",
})
with output.open("wb") as stream:
    writer.write(stream)

text_parts = ["APPENDIX B. PLAIN-TEXT MATHEMATICAL TRANSCRIPT", *data["intro"],
              "B.1 DISPLAYED MATHEMATICS"]
for item in data["formulas"]:
    text_parts.extend([f'{item["id"]} - {item["location"]}',
                       "Formula text: " + item["text"]])
for section in data["tables"]:
    text_parts.append(section["title"])
    text_parts.extend(section["items"])
(build / "mathematical-transcript.txt").write_text("\n\n".join(text_parts)+"\n", encoding="utf-8")
(build / "resolved-transcript.json").write_text(json.dumps(data, indent=2)+"\n", encoding="utf-8")

reader = PdfReader(output)
recovered = " ".join((p.extract_text() or "") for p in reader.pages[main_pages:])
compact = re.sub(r"\s+", "", recovered)
for item in data["formulas"]:
    assert item["id"] + " - " in recovered, item["id"]
    assert re.sub(r"\s+", "", item["text"]) in compact, item["id"]
assert "formula-not-decoded" not in recovered
print(f"Complete note: {len(reader.pages)} pages ({main_pages} main + {len(reader.pages)-main_pages} transcript)")
print(output)
