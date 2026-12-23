# -*- coding: utf-8 -*-
"""生成投稿 Cover Letter（通用版 + 期刊定制要点）。"""
import docx
from docx.shared import Pt

OUT = r"D:\MIMIC\IJMS_revision_20261223\Cover_Letter.docx"
d = docx.Document()
st = d.styles["Normal"]
st.font.name = "Times New Roman"; st.font.size = Pt(11)

d.add_heading("Cover Letter", 0)
para = lambda t: d.add_paragraph(t)

para("[Date]")
para("To the Editors,")
para("[Journal Name]")
para("")
para("Dear Editor,")
para("We are pleased to submit our manuscript entitled \u201cSystemic Immune Ratios and "
     "Neutrophil-Driven Transcriptomic Inflammation in Aneurysmal Subarachnoid Hemorrhage: An "
     "Exploratory Landmark Analysis of Shunt Dependence\u201d for consideration as an original "
     "research article in [Journal Name].")
para("Using MIMIC-IV (317 adults with aneurysmal subarachnoid hemorrhage and external "
     "ventricular drainage) together with the independent GSE36791 peripheral-blood "
     "transcriptomic dataset, we performed a methodologically disciplined landmark, "
     "competing-risk analysis of whether bedside systemic immune ratios\u2014the neutrophil-to-"
     "lymphocyte and monocyte-to-lymphocyte ratios\u2014predict ventriculoperitoneal shunt "
     "dependence, with in-hospital death handled as a competing event.")
para("Rather than overclaim a prediction tool, the manuscript reports a rigorously derived "
     "exploratory result. Across all six landmark\u2013horizon settings, DeLong comparisons were "
     "non-significant (smallest p=0.071), no pooled immune coefficient reached significance, and "
     "Fine\u2013Gray subdistribution hazard ratios were all close to one (0.922\u20131.012), with "
     "five of six estimates below one. The independent transcriptomic data confirm a genuine "
     "neutrophil-driven inflammatory background (TNF\u2013NF\u03baB, IL6\u2013JAK\u2013STAT3, "
     "inflammatory response, complement) that nonetheless does not predict shunting. We believe "
     "this honest null finding is clinically useful: it cautions against using these readily "
     "available ratios for shunt risk stratification and clarifies the distinction between "
     "systemic inflammation and a prognostic biomarker.")
para("This manuscript is original, has not been published previously, and is not under "
     "consideration by any other journal. All authors have read and approved the final version "
     "and meet the authorship criteria. The study used de-identified, publicly available data and "
     "was exempt from institutional review board review; the informed consent requirement does not "
     "apply. The authors declare no competing interests. The use of a large language model for "
     "language editing is fully disclosed in the manuscript, and the authors take full "
     "responsibility for the content.")
para("Thank you for your consideration. We look forward to your response.")
para("")
para("Sincerely,")
para("Jian Yin, MD (corresponding author)")
para("Department of Neurosurgery, The Second Affiliated Hospital of Dalian Medical University")
para("467 Zhongshan Road, Shahekou District, Dalian 116023, Liaoning, China")
para("Email: jyin@dmu.edu.cn")

d.add_heading("Journal-specific tailoring points", 1)
points = [
    ("World Neurosurgery", "Emphasize practical bedside relevance and the clinical caution "
     "against using NLR/MLR for shunt decisions; broad neurosurgical readership."),
    ("Clinical Neurology and Neurosurgery", "Stress the competing-risk methodology and the "
     "mechanistic clinical\u2013transcriptomic integration."),
    ("BMC Neurology", "Highlight transparent reporting, code/data availability, and the "
     "well-characterized exploratory null result; check BMC house reference style."),
    ("Journal of Clinical Neuroscience", "Focus on the clinical question and the "
     "neurocritical-care setting; keep the letter concise."),
]
t = d.add_table(rows=1, cols=2); t.style = "Light Grid Accent 1"
t.rows[0].cells[0].text = "Target journal"; t.rows[0].cells[1].text = "Tailoring point"
for a, b in points:
    r = t.add_row().cells; r[0].text = a; r[1].text = b
para("")
para("Before submission, replace [Journal Name] (all occurrences), [Date], and confirm the "
     "reference/format style matches the chosen journal.")

d.save(OUT)
print("saved:", OUT)
