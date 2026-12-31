#!/usr/bin/env python3
"""Build the STROBE checklist for cross-sectional studies as a Word table.

The Bulletin requires EQUATOR compliance for observational studies. Items are
the 22 STROBE items for cross-sectional designs; the third column records where
each is addressed, so a reviewer can check rather than take it on trust.
"""
import os
from docx import Document
from docx.shared import Pt, Inches
from docx.enum.text import WD_ALIGN_PARAGRAPH
from docx.enum.table import WD_TABLE_ALIGNMENT
from docx.oxml.ns import qn
from docx.oxml import OxmlElement

B = r"C:/Users/tikuf/Desktop/DHS/papers/02_cervical-screening"
FONT = "Times New Roman"

# (item number, section, recommendation, where addressed)
ITEMS = [
 ("1a","Title and abstract","Indicate the study design with a commonly used term in the title or the abstract",
  "Title and Abstract: 'an analysis of 16 Demographic and Health Surveys'"),
 ("1b","Title and abstract","Provide in the abstract an informative and balanced summary of what was done and what was found",
  "Abstract, structured as Objective, Methods, Findings, Conclusion"),
 ("2","Introduction: background","Explain the scientific background and rationale for the investigation",
  "Introduction, paragraphs 1-2"),
 ("3","Introduction: objectives","State specific objectives, including any prespecified hypotheses",
  "Introduction, final paragraph"),
 ("4","Methods: study design","Present key elements of study design early in the paper",
  "Methods, paragraph 1: cross-sectional analysis of nationally representative surveys"),
 ("5","Methods: setting","Describe the setting, locations, and relevant dates",
  "Methods, paragraph 1: 15 countries, surveys fielded 2013-2023, all named"),
 ("6a","Methods: participants","Give the eligibility criteria, and the sources and methods of selection",
  "Methods, paragraphs 1-2: women aged 15-49 answering the module; DHS two-stage cluster sample"),
 ("7","Methods: variables","Clearly define all outcomes, exposures, predictors, potential confounders, effect modifiers",
  "Methods, paragraphs 2-4: outcome, contact indicators, targeting criteria"),
 ("8","Methods: data sources","For each variable give sources of data and details of methods of assessment. "
  "Describe comparability of assessment methods if there is more than one group",
  "Methods, paragraph 2: wording of the screening item differs across surveys and is itemised"),
 ("9","Methods: bias","Describe any efforts to address potential sources of bias",
  "Methods, paragraph 2: analyses repeated in the eight surveys with the longer module"),
 ("10","Methods: study size","Explain how the study size was arrived at",
  "Methods, paragraph 1: all surveys containing the item were retained; no sampling of surveys"),
 ("11","Methods: quantitative variables","Explain how quantitative variables were handled in the analyses, "
  "and which groupings were chosen and why",
  "Methods, paragraphs 3-4: contact as binary and as a count; age in five-year bands; risk factors reported individually"),
 ("12a","Methods: statistical methods","Describe all statistical methods, including those used to control for confounding",
  "Methods, paragraph 5: survey-weighted estimation, Poisson regression with survey fixed effects"),
 ("12b","Methods: statistical methods","Describe any methods used to examine subgroups and interactions",
  "Methods, paragraph 4: targeting criteria examined separately; age-stratified estimates"),
 ("12c","Methods: statistical methods","Explain how missing data were addressed",
  "Methods, paragraph 2: 'don't know' responses treated as missing; denominators reported"),
 ("12d","Methods: statistical methods","If applicable, describe analytical methods taking account of sampling strategy",
  "Methods, paragraph 5: stratified cluster design, strata crossed with survey when pooling"),
 ("12e","Methods: statistical methods","Describe any sensitivity analyses",
  "Methods, paragraph 2 and Results: restriction to the eight full-module surveys"),
 ("13","Results: participants","Report numbers of individuals at each stage of the study",
  "Results, paragraph 1: 258,422 women, 183,385 with recorded screening status; Table 1"),
 ("14","Results: descriptive data","Give characteristics of study participants and information on exposures and potential confounders",
  "Results and Table 1; contact coverage by country in Table 3"),
 ("15","Results: outcome data","Report numbers of outcome events or summary measures",
  "Results: screening coverage by country, age band and contact; Tables 1-3"),
 ("16a","Results: main results","Give unadjusted estimates and, if applicable, confounder-adjusted estimates and their precision",
  "Table 4: unadjusted and adjusted prevalence ratios with 95% confidence intervals"),
 ("16b","Results: main results","Report category boundaries when continuous variables were categorized",
  "Methods, paragraph 4 and Results: age bands, wealth quintiles, contact count 0-3"),
 ("17","Results: other analyses","Report other analyses done",
  "Results, final section: reallocation and conversion counterfactuals; Tables 3 and 5"),
 ("18","Discussion: key results","Summarise key results with reference to study objectives",
  "Discussion, paragraph 1"),
 ("19","Discussion: limitations","Discuss limitations, taking into account sources of potential bias or imprecision",
  "Discussion, limitations paragraph: self-report, risk factors, wording, cross-sectional design"),
 ("20","Discussion: interpretation","Give a cautious overall interpretation considering objectives, limitations, "
  "multiplicity, and other relevant evidence",
  "Discussion, paragraphs 2-4, positioned against prior pooled analyses"),
 ("21","Discussion: generalisability","Discuss the generalisability of the results",
  "Discussion: 15 countries spanning coverage from under 1% to over 60%"),
 ("22","Other: funding","Give the source of funding and the role of the funders",
  "Declarations: Funding. No specific funding; authors had full control of all primary data"),
]


def style(doc):
    for s in doc.sections:
        s.top_margin = s.bottom_margin = Inches(0.8)
        s.left_margin = s.right_margin = Inches(0.7)
    n = doc.styles["Normal"]
    n.font.name = FONT; n.font.size = Pt(9)
    n.element.rPr.rFonts.set(qn("w:eastAsia"), FONT)
    n.paragraph_format.line_spacing = 1.0
    n.paragraph_format.space_after = Pt(0)


def run(p, t, bold=False, size=Pt(9)):
    r = p.add_run(t); r.font.name = FONT; r.font.size = size; r.bold = bold
    r._element.rPr.rFonts.set(qn("w:eastAsia"), FONT); return r


def rule(cell, pos="bottom"):
    tcPr = cell._tc.get_or_add_tcPr(); b = OxmlElement("w:tcBorders")
    e = OxmlElement("w:" + pos); e.set(qn("w:val"), "single"); e.set(qn("w:sz"), "6")
    e.set(qn("w:color"), "000000"); b.append(e); tcPr.append(b)


def main():
    doc = Document(); style(doc)
    p = doc.add_paragraph(); p.alignment = WD_ALIGN_PARAGRAPH.LEFT
    p.paragraph_format.space_after = Pt(6)
    run(p, "STROBE checklist: cross-sectional studies", bold=True, size=Pt(12))
    p2 = doc.add_paragraph(); p2.paragraph_format.space_after = Pt(10)
    run(p2, "Missed opportunities for cervical cancer screening: an analysis of 16 "
            "Demographic and Health Surveys from 15 sub-Saharan African countries. "
            "Page numbers refer to the submitted manuscript.", size=Pt(9))

    t = doc.add_table(rows=len(ITEMS) + 1, cols=4)
    t.alignment = WD_TABLE_ALIGNMENT.LEFT; t.autofit = False
    widths = [0.5, 1.4, 3.3, 2.6]
    hdr = ["Item", "Section", "Recommendation", "Where addressed"]
    for j, h in enumerate(hdr):
        c = t.cell(0, j); c.width = Inches(widths[j])
        pp = c.paragraphs[0]; pp.alignment = WD_ALIGN_PARAGRAPH.CENTER
        run(pp, h, bold=True); rule(c, "top"); rule(c, "bottom")
    for i, (num, sec, rec, where) in enumerate(ITEMS, start=1):
        for j, val in enumerate((num, sec, rec, where)):
            c = t.cell(i, j); c.width = Inches(widths[j])
            pp = c.paragraphs[0]
            pp.paragraph_format.space_before = Pt(2)
            pp.paragraph_format.space_after = Pt(2)
            run(pp, val)
            if i == len(ITEMS): rule(c, "bottom")

    note = doc.add_paragraph(); note.paragraph_format.space_before = Pt(8)
    run(note, "STROBE items are reproduced from the STROBE Statement checklist for "
              "cross-sectional studies (https://www.strobe-statement.org). This "
              "study is a secondary analysis of existing, de-identified survey "
              "data; items concerning recruitment, follow-up and matching are not "
              "applicable.", size=Pt(8))

    out = os.path.join(B, "manuscript", "STROBE_checklist.docx")
    doc.save(out); print("written:", out, "|", len(ITEMS), "items")


if __name__ == "__main__":
    main()
