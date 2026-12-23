# -*- coding: utf-8 -*-
"""生成《修改说明与操作清单》Word 文档。"""
import docx
from docx.shared import Pt
from docx.enum.text import WD_ALIGN_PARAGRAPH

OUT = r"D:\MIMIC\IJMS_revision_20261223\Revision_Notes_and_Checklist.docx"
d = docx.Document()
st = d.styles["Normal"]
st.font.name = "Times New Roman"; st.font.size = Pt(10.5)


def h(text, level=1):
    p = d.add_heading(text, level=level)
    return p


def para(text):
    return d.add_paragraph(text)


h("Revision Notes and Operational Checklist", 0)
para("Manuscript (revised title): Systemic Immune Ratios and Neutrophil-Driven Transcriptomic "
     "Inflammation in Aneurysmal Subarachnoid Hemorrhage: An Exploratory Landmark Analysis of "
     "Shunt Dependence.")

h("1. Overall repositioning", 1)
para("The manuscript is re-framed from a predictive \"framework\" claim to an exploratory, "
     "hypothesis-generating study. The wording throughout now reflects the evidence actually "
     "in the data: a weak and statistically uncertain incremental signal, no independent "
     "prognostic effect, and effect directions that are inconsistent and partly opposite to "
     "the hypothesis.")

h("2. Itemized changes in the manuscript", 1)
changes = [
    ("Title", "Removed \"Landmark Framework\"; replaced with \"Exploratory Landmark Analysis\"."),
    ("Abstract", "Added exploratory framing; stated percentage-based NLR construct; reported "
                 "inconsistent/opposite hazard directions and non-significant pooled coefficients."),
    ("Introduction", "Aims now explicitly exploratory; states no prognostic effect was presupposed."),
    ("Table 1 note / 2.1", "Resolved the 94.3% vs ~70% puzzle: 94.3% = any differential "
                 "measurement at full-cohort level; 32.6-48.1% = complete contemporaneous "
                 "pair available before a landmark; 51.9-67.4% missing within risk sets."),
    ("2.2", "Added low events-per-variable (as few as 5 shunt events); AUC framed as "
                 "imprecise in-sample ranking, not validated discrimination."),
    ("2.4", "Added that pooled coefficients lack a coherent direction (most NLR estimates negative)."),
    ("3.1", "Added a three-point argument; explains the reverse direction as illness-severity "
                 "confounding plus the competing-event structure."),
    ("3.4 / 4.3", "Clarified percentage NLR vs conventional absolute-count NLR; corrected the "
                 "AUC methodology statement (binary AUC is valid here; time-dependent ROC is "
                 "not estimable at the window end)."),
    ("4.5", "Distinguished cause-specific Cox (effects) from Fine-Gray subdistribution (incidence)."),
    ("Figure 6", "Replaced the incorrect plot (only the 20 most negative NES) with a corrected "
                 "two-direction bar chart of all FDR<0.05 pathways; legend updated."),
    ("Data availability", "Committed to depositing full code in a public GitHub repository."),
]
t = d.add_table(rows=1, cols=2); t.style = "Light Grid Accent 1"
t.rows[0].cells[0].text = "Section"; t.rows[0].cells[1].text = "Change"
for a, b in changes:
    r = t.add_row().cells; r[0].text = a; r[1].text = b

h("3. New sensitivity analyses (run on the real data)", 1)
para("Fine-Gray subdistribution hazard ratios for the percentage-based NLR (all non-significant; "
     "five of six are below 1, confirming the reverse/weak direction):")
hr = [("3 / 7d", "0.922", "0.28"), ("3 / 14d", "0.980", "0.55"),
      ("7 / 7d", "0.939", "0.18"), ("7 / 14d", "0.967", "0.29"),
      ("10 / 7d", "0.988", "0.72"), ("10 / 14d", "1.012", "0.13")]
t2 = d.add_table(rows=1, cols=3); t2.style = "Light Grid Accent 1"
hdr = t2.rows[0].cells
hdr[0].text = "Landmark / horizon"; hdr[1].text = "sHR (NLR)"; hdr[2].text = "p"
for a, b, c in hr:
    rr = t2.add_row().cells; rr[0].text = a; rr[1].text = b; rr[2].text = c
para("Additional outputs: binary AUC for base/percentage-NLR/absolute-count-NLR; within-window "
     "time-dependent AUC at w-1 (the window end is not estimable). Absolute-count NLR was "
     "unstable (AUC as low as 0.46), which supports keeping the percentage construct as primary "
     "and reporting absolute-count results only as a sensitivity analysis.")

h("4. Items that require your action (cannot be done for you)", 1)
for item in [
    "Create the public GitHub repository and push the R scripts; replace the commitment wording "
    "with the actual URL once it exists (the manuscript currently does not contain a fabricated link).",
    "Decide whether the new AUC comparison and Fine-Gray tables go into the main text or a "
    "supplementary file; the underlying CSV/PDF outputs are already generated.",
    "Confirm the exact percentage values used in the Table 1 note against your final cohort if "
    "any cohort definition changes are made later.",
    "Journal submission itself (target selection, account login, final approval and signature) "
    "remains a manual step; suggested non-MDPI/non-Frontiers, PubMed-indexed targets: World "
    "Neurosurgery, Clinical Neurology and Neurosurgery, BMC Neurology, Journal of Clinical Neuroscience.",
]:
    d.add_paragraph(item, style="List Bullet")

d.save(OUT)
print("saved:", OUT)
