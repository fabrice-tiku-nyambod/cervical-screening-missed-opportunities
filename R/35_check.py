#!/usr/bin/env python3
"""Pre-submission checks on the built Word manuscript.

Run after 31_build_docx.py. Every line must read PASS before submission.

Bulletin counts the main text excluding the abstract, tables, boxes, figures
and references, so the "What this paper adds" box is left out of the count.
"""
import re
import sys
from pathlib import Path

from docx import Document

DOCX = Path(__file__).resolve().parents[1] / "manuscript" / \
    "Manuscript_cervical_screening.docx"

AUTHORS = ["Fabrice T. Nyambod", "Asongazie Collins Akendung",
           "Sunday Eze", "January G. Msemakweli"]
AFFIL = ["Johns Hopkins Bloomberg School of Public Health",
         "Department for Health Sciences, St Mary's University",
         "School-wide MPH, Johns Hopkins Bloomberg",
         "Department of Epidemiology, Johns Hopkins Bloomberg"]

NUM_HEAD = re.compile(r"^\d+\.\s+(abstract|introduction|methods|results|"
                      r"discussion|declarations|references)$", re.I)
BOX = "what this paper adds"


def sections(paras):
    """Split the document into numbered top-level sections."""
    out, cur = {}, None
    for t in paras:
        m = NUM_HEAD.match(t)
        if m:
            cur = m.group(1).lower()
            out[cur] = []
        elif cur:
            out[cur].append(t)
    return out


def main():
    doc = Document(str(DOCX))
    paras = [p.text.strip() for p in doc.paragraphs]
    joined = "\n".join(paras)
    sec = sections(paras)

    def words(lines):
        return len(re.findall(r"\S+", " ".join(lines)))

    # main text: Introduction through Discussion. The box sits at the end
    # of the Introduction and runs to the Methods heading, so truncating the
    # Introduction at its marker drops it.
    intro = sec.get("introduction", [])
    cut = next((i for i, t in enumerate(intro) if t.lower() == BOX), len(intro))
    main_lines = intro[:cut]
    for name in ("methods", "results", "discussion"):
        main_lines += sec.get(name, [])
    n_main = words(main_lines)
    n_abs = words(sec.get("abstract", []))

    # --- references --------------------------------------------------
    refs = [t for t in sec.get("references", [])
            if re.match(r"^\d+\.\s+[A-Z]", t)]
    body = joined.split("7. References")[0]

    cited, seen, order_ok = set(), 0, True
    for m in re.finditer(r"\((\d+(?:\s*[,\u2013-]\s*\d+)*)\)", body):
        nums = [int(x) for x in re.findall(r"\d+", m.group(1))]
        if "-" in m.group(1) or "\u2013" in m.group(1):
            nums = list(range(min(nums), max(nums) + 1))
        if min(nums) > seen + 1:
            order_ok = False
        cited.update(nums)
        seen = max(seen, max(nums))

    uncited = sorted(set(range(1, len(refs) + 1)) - cited)

    checks = [
        ("main text <= 3000", n_main <= 3000, n_main),
        ("abstract <= 250", n_abs <= 250, n_abs),
        ("references <= 50", len(refs) <= 50, len(refs)),
        ("every reference cited", not uncited, uncited or "all"),
        ("citations ascending", order_ok, f"1-{seen}"),
        ("every author on title page",
         all(a in joined for a in AUTHORS), len(AUTHORS)),
        ("every affiliation present",
         all(a in joined for a in AFFIL), len(AFFIL)),
        ("no affiliation outstanding", "PENDING" not in joined,
         "affiliation 3" if "PENDING" in joined else ""),
        ("no singular 'the author'",
         not re.search(r"\b[Tt]he author\b(?!s)", joined), ""),
        ("no markdown artifacts", "**" not in joined, ""),
        ("no em dashes", "\u2014" not in joined, ""),
        ("Cote accented",
         "Cote d'Ivoire" not in joined.replace("\n", " "), ""),
        ("tables present", len(doc.tables) == 5, len(doc.tables)),
    ]

    bad = 0
    for name, ok, detail in checks:
        print(f"{name:<30} {'PASS' if ok else 'FAIL'}"
              f"{f'  ({detail})' if detail != '' else ''}")
        bad += not ok
    sys.exit(1 if bad else 0)


if __name__ == "__main__":
    main()
