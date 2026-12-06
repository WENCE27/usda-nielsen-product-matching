"""Make the repository comment on page one clickable after the R build."""

import re
from pathlib import Path

from pypdf import PdfWriter
from pypdf.annotations import Link


folder = Path(__file__).resolve().parent
pdf = folder / "UChicago_MSADS_Programming_Supplement.pdf"
comment = (folder / "supplement.R").read_text(encoding="utf-8").splitlines()[0]
match = re.fullmatch(r"# (https://github\.com/[A-Za-z0-9-]+/[A-Za-z0-9_.-]+)", comment)
if match is None:
    raise ValueError("The first line of supplement.R must contain the GitHub URL.")
url = match[1]

writer = PdfWriter(clone_from=pdf)
if len(writer.pages) != 2 or comment not in writer.pages[0].extract_text():
    raise ValueError("Build the two-page supplement with the repository comment first.")

# The builder places the first code line at x = 58 and y = 637 grid points.
links = [a.get_object() for a in writer.pages[0].get("/Annots", [])]
if not any(a.get("/A", {}).get("/URI") == url for a in links):
    writer.add_annotation(0, Link(rect=(56, 628, 385, 642), url=url))
    annotated = pdf.with_suffix(".pdf.tmp")
    writer.write(annotated)
    annotated.replace(pdf)
