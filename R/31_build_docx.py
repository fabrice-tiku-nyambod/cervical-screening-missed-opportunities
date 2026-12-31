#!/usr/bin/env python3
"""Build the manuscript as a Word document.

House rules applied: Times New Roman 12 pt, line spacing 1.5, justified body
text, portrait with 1 inch margins, a page break before every top-level
heading, numbered main headings with unnumbered subheadings, and tables with
explicit widths, set font size, a centered header row and left-aligned body
cells with no default borders.
"""
import csv, os, re
from docx import Document
from docx.shared import Pt, Inches, RGBColor
from docx.enum.text import WD_ALIGN_PARAGRAPH, WD_BREAK
from docx.enum.table import WD_TABLE_ALIGNMENT
from docx.enum.section import WD_ORIENT
from docx.oxml.ns import qn
from docx.oxml import OxmlElement

B = r"C:/Users/tikuf/Desktop/DHS/papers/02_cervical-screening"
MS, TB, OUT = B + "/manuscript/src", B + "/out/tables", B + "/manuscript"
FONT, SIZE = "Times New Roman", Pt(12)


def style_doc(doc):
    for sec in doc.sections:
        sec.orientation = WD_ORIENT.PORTRAIT
        sec.top_margin = sec.bottom_margin = Inches(1)
        sec.left_margin = sec.right_margin = Inches(1)
    n = doc.styles["Normal"]
    n.font.name = FONT
    n.font.size = SIZE
    n.element.rPr.rFonts.set(qn("w:eastAsia"), FONT)
    pf = n.paragraph_format
    pf.line_spacing = 1.5
    pf.space_after = Pt(0)
    pf.alignment = WD_ALIGN_PARAGRAPH.JUSTIFY


def run(p, text, bold=False, italic=False, size=SIZE):
    r = p.add_run(text)
    r.font.name, r.font.size = FONT, size
    r.bold, r.italic = bold, italic
    r._element.rPr.rFonts.set(qn("w:eastAsia"), FONT)
    return r


def heading(doc, text, level=1, page_break=True):
    """Top-level headings start a new page and are numbered by the caller."""
    p = doc.add_paragraph()
    if page_break:
        run(p, "").add_break(WD_BREAK.PAGE)
    p.paragraph_format.alignment = WD_ALIGN_PARAGRAPH.LEFT
    p.paragraph_format.space_before = Pt(0)
    p.paragraph_format.space_after = Pt(6)
    run(p, text, bold=True, size=Pt(14) if level == 1 else Pt(12))
    return p


def sub(doc, text):
    p = doc.add_paragraph()
    p.paragraph_format.alignment = WD_ALIGN_PARAGRAPH.LEFT
    p.paragraph_format.space_before = Pt(10)
    p.paragraph_format.space_after = Pt(4)
    run(p, text, bold=True)
    return p


def body(doc, text):
    """Render a paragraph, turning **inline bold** into bold runs."""
    p = doc.add_paragraph()
    p.paragraph_format.space_after = Pt(8)
    for i, part in enumerate(re.split(r"\*\*([^*]+)\*\*", text)):
        if part:
            run(p, part, bold=(i % 2 == 1))
    return p


def no_borders(tbl):
    el = tbl._tbl.tblPr
    borders = OxmlElement("w:tblBorders")
    for edge in ("top", "left", "bottom", "right", "insideH", "insideV"):
        e = OxmlElement("w:" + edge)
        e.set(qn("w:val"), "none")
        borders.append(e)
    el.append(borders)


def rule(cell, position="bottom", sz=6):
    tcPr = cell._tc.get_or_add_tcPr()
    b = OxmlElement("w:tcBorders")
    e = OxmlElement("w:" + position)
    e.set(qn("w:val"), "single")
    e.set(qn("w:sz"), str(sz))
    e.set(qn("w:color"), "000000")
    b.append(e)
    tcPr.append(b)


def add_table(doc, rows, widths, fontsize=Pt(10)):
    tbl = doc.add_table(rows=len(rows), cols=len(rows[0]))
    tbl.alignment = WD_TABLE_ALIGNMENT.LEFT
    tbl.autofit = False
    no_borders(tbl)
    for i, r in enumerate(rows):
        for j, val in enumerate(r):
            c = tbl.cell(i, j)
            c.width = Inches(widths[j])
            p = c.paragraphs[0]
            p.paragraph_format.line_spacing = 1.0
            p.paragraph_format.space_after = Pt(2)
            p.paragraph_format.space_before = Pt(2)
            p.alignment = (WD_ALIGN_PARAGRAPH.CENTER if i == 0
                           else WD_ALIGN_PARAGRAPH.LEFT)
            run(p, str(val), bold=(i == 0), size=fontsize)
            if i == 0:
                rule(c, "bottom")
            if i == len(rows) - 1:
                rule(c, "bottom")
    # rule above the header
    for j in range(len(rows[0])):
        rule(tbl.cell(0, j), "top")
    return tbl


def read_csv(name):
    with open(os.path.join(TB, name), encoding="utf-8-sig") as f:
        return [r for r in csv.reader(f)]


def read_md(name):
    """Return [(kind, text)]: kind in h1, h2, p.

    A blank line ends a paragraph. Wrapped lines inside one paragraph are
    rejoined. Without this, every paragraph in a section merges into one.
    """
    out, buf = [], []
    def flush():
        if buf:
            out.append(("p", " ".join(buf)))
            buf.clear()
    for raw in open(os.path.join(MS, name), encoding="utf-8").read().split("\n"):
        t = raw.rstrip()
        if not t.strip():
            flush(); continue
        if t.startswith("## "):
            flush(); out.append(("h2", t[3:].strip()))
        elif t.startswith("# "):
            flush(); out.append(("h1", t[2:].strip()))
        elif t.startswith("---"):
            flush()
        elif re.fullmatch(r"\*\*[^*]+\*\*", t.strip()):
            flush(); out.append(("h2", t.strip().strip("*")))
        else:
            buf.append(t.strip())
    flush()
    return out


def emit(doc, items, number, first=False):
    n = 0
    for kind, text in items:
        if kind == "h1":
            heading(doc, f"{number}. {text}", 1, page_break=not first)
            first = False
        elif kind == "h2":
            sub(doc, text)
        else:
            body(doc, text)
    return n


def main():
    doc = Document()
    style_doc(doc)

    # ---- title page -------------------------------------------------
    p = doc.add_paragraph(); p.paragraph_format.space_after = Pt(18)
    p.alignment = WD_ALIGN_PARAGRAPH.CENTER
    run(p, "Missed opportunities for cervical cancer screening: an analysis of "
           "16 Demographic and Health Surveys from 15 sub-Saharan African "
           "countries", bold=True, size=Pt(14))
    AUTHORS = [("Fabrice T. Nyambod", "1"),
               ("Asongazie Collins Akendung", "2"),
               ("Sunday Eze", "3"),
               ("January G. Msemakweli", "4")]
    AFFIL = [("1", "Johns Hopkins Bloomberg School of Public Health, "
                   "Baltimore, MD, United States of America"),
             ("2", "Department for Health Sciences, St Mary's University, "
                   "Twickenham, London, United Kingdom"),
             ("3", "School-wide MPH, Johns Hopkins Bloomberg School of "
                   "Public Health, Baltimore, MD, United States of America"),
             ("4", "Department of Epidemiology, Johns Hopkins Bloomberg "
                   "School of Public Health, Baltimore, MD, "
                   "United States of America")]
    ORCIDS = [("Fabrice T. Nyambod", "0009-0006-6592-2673"),
              ("January G. Msemakweli", "0009-0007-6743-8479")]

    q = doc.add_paragraph(); q.alignment = WD_ALIGN_PARAGRAPH.CENTER
    q.paragraph_format.space_after = Pt(12)
    for i, (name, mark) in enumerate(AUTHORS):
        if i:
            run(q, "; ")
        run(q, name)
        run(q, mark).font.superscript = True

    for mark, aff in AFFIL:
        q = doc.add_paragraph(); q.alignment = WD_ALIGN_PARAGRAPH.CENTER
        q.paragraph_format.space_after = Pt(4)
        run(q, mark).font.superscript = True
        run(q, aff)

    for line in ["", "Correspondence: Fabrice T. Nyambod, ntiku2@jh.edu",
                 "615 N. Wolfe Street, Baltimore, MD 21205, United States of America",
                 "", "ORCID: " + "; ".join(f"{n} {o}" for n, o in ORCIDS)]:
        q = doc.add_paragraph(); q.alignment = WD_ALIGN_PARAGRAPH.CENTER
        q.paragraph_format.space_after = Pt(4)
        run(q, line)

    # ---- prose sections ---------------------------------------------
    emit(doc, read_md("00a_abstract.md"), 1)
    intro = []
    for kind, text in read_md("00_title_intro.md"):
        if kind == "h1" and "Missed opportunities" in text:
            continue                      # the title is already on the title page
        if kind == "h2" and text == "Introduction":
            kind = "h1"                   # Introduction is a numbered section
        intro.append((kind, text))
    emit(doc, intro, 2)
    emit(doc, read_md("01_methods.md"), 3)
    emit(doc, read_md("02_results.md"), 4)
    emit(doc, read_md("03_discussion.md"), 5)
    emit(doc, read_md("04_declarations.md"), 6)
    emit(doc, read_md("05_references.md"), 7)

    # ---- tables, each on its own page -------------------------------
    specs = [
        ("table1_surveys.csv",
         "Table 1. Surveys analysed and cervical cancer screening coverage",
         [1.7, 1.0, 1.0, 1.6, 1.6]),
        ("table2_concentration.csv",
         "Table 2. Concentration and slope indices for ever being screened, "
         "women aged 30-49 years, by survey",
         [1.3, 0.7, 1.5, 1.5, 1.5, 1.5]),
        ("table3_contact_conversion.csv",
         "Table 3. Contact with health services, its conversion into screening, "
         "and coverage under conversion scenarios",
         [1.2, 0.9, 1.1, 1.2, 0.9, 1.0, 1.0, 1.2]),
        ("table4_models.csv",
         "Table 4. Prevalence ratios for ever being screened, pooled across 16 "
         "surveys, women aged 30-49 years",
         [2.0, 1.5, 0.8, 1.5, 0.8]),
        ("table5_reallocation.csv",
         "Table 5. Coverage among women aged 30-49 years after reallocating "
         "tests already performed to women in that age band",
         [1.6, 1.5, 1.4, 1.4, 1.0]),
    ]
    for fn, cap, widths in specs:
        rows = read_csv(fn)
        heading(doc, cap, 1)
        add_table(doc, rows, widths, fontsize=Pt(9))
        note = doc.add_paragraph(); note.paragraph_format.space_before = Pt(6)
        run(note, "PR = prevalence ratio. CI = confidence interval. "
                  "C = concentration index. SII = slope index of inequality, "
                  "in percentage points.", size=Pt(9), italic=True)

    # ---- figure ------------------------------------------------------
    heading(doc, "Figure 1", 1)
    fig_png = os.path.join(B, "figures", "Figure1.png")
    if os.path.exists(fig_png):
        pf = doc.add_paragraph(); pf.alignment = WD_ALIGN_PARAGRAPH.CENTER
        pf.add_run().add_picture(fig_png, width=Inches(6.5))
    else:
        body(doc, "[Figure 1 image not found]")

    heading(doc, "Figure legend", 1)
    p = doc.add_paragraph(); p.paragraph_format.space_after = Pt(10)
    run(p, "Figure 1. ", bold=True)
    run(p, "Cervical cancer screening across 16 Demographic and Health Surveys "
           "from 15 sub-Saharan African countries. "
           "(A) All women aged 15-49 years by whether they reported contact with "
           "health services and whether they had been screened, by country. "
           "(B) Concentration indices for ever being screened among women aged "
           "30-49 years, ranked by household wealth (circles) and by cervical "
           "cancer risk score (triangles); positive values indicate screening "
           "concentrated among women ranked higher. "
           "(C) Proportion ever screened by the number of types of health-system "
           "contact reported, pooled across surveys, with 95% confidence "
           "intervals. "
           "(D) Mean number of cervical cancer risk factors and proportion ever "
           "screened across household wealth quintiles, pooled, women aged 30-49 "
           "years.")

    out = os.path.join(OUT, "Manuscript_cervical_screening.docx")
    try:
        doc.save(out)
    except PermissionError:
        from datetime import datetime
        out = os.path.join(OUT, "Manuscript_cervical_screening_%s.docx"
                           % datetime.now().strftime("%Y%m%d_%H%M"))
        doc.save(out)
        print("NOTE: main file locked (open in Word); wrote a dated copy.")
    print("written:", out)


if __name__ == "__main__":
    main()
