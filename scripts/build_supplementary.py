# -*- coding: utf-8 -*-
"""生成 Supplementary Materials（WGCNA + KEGG + Reactome）。"""
import docx
import pandas as pd
from docx.shared import Pt, Inches
from docx.enum.text import WD_ALIGN_PARAGRAPH

WD = r"D:\MIMIC\IJMS_revision_20261223\wgcna"
OUT = r"D:\MIMIC\IJMS_revision_20261223\Supplementary_Materials.docx"
d = docx.Document()
d.styles["Normal"].font.name = "Times New Roman"
d.styles["Normal"].font.size = Pt(10)

def add_table_from_df(df, max_rows=None, headers=None):
    if max_rows: df = df.head(max_rows)
    cols = headers or list(df.columns)
    t = d.add_table(rows=1, cols=len(cols)); t.style = "Light Grid Accent 1"
    for j, c in enumerate(cols):
        t.rows[0].cells[j].text = str(c)
    for _, row in df.iterrows():
        cells = t.add_row().cells
        for j, c in enumerate(df.columns):
            v = row[c]
            if isinstance(v, float):
                v = f"{v:.3g}"
            cells[j].text = str(v)
    return t

def add_fig(path, width=5.2, caption=None):
    p = d.add_paragraph(); p.alignment = WD_ALIGN_PARAGRAPH.CENTER
    p.add_run().add_picture(path, width=Inches(width))
    if caption:
        c = d.add_paragraph(caption); c.alignment = WD_ALIGN_PARAGRAPH.CENTER
        for r in c.runs: r.font.size = Pt(9); r.italic = True

d.add_heading("Supplementary Materials", 0)
d.add_paragraph("Systemic Immune Ratios and Neutrophil-Driven Transcriptomic Inflammation in "
    "Aneurysmal Subarachnoid Hemorrhage: An Exploratory Landmark Analysis of Shunt Dependence.")
d.add_paragraph("This file documents the weighted gene co-expression network analysis (WGCNA) and "
    "the independent KEGG and Reactome pathway enrichment that support the mechanistic findings "
    "reported in the main text. All analyses use the GSE36791 peripheral-blood dataset (43 "
    "ruptured-aneurysm SAH, 18 controls).")

# ---- S1 WGCNA ----
d.add_heading("S1. Weighted gene co-expression network analysis", 1)
d.add_paragraph("WGCNA was run on the 5,000 most variable genes using a signed network. A soft "
    "threshold of 20 was selected from the scale-free topology criterion.")
add_fig(WD + r"\WGCNA_soft_threshold.png", width=4.3,
        caption="Figure S1. Soft-threshold selection (scale-free topology fit).")
mt = pd.read_csv(WD + r"\wgcna_module_trait.csv")
d.add_paragraph("Module eigengene relationships with the SAH phenotype (Benjamini-Hochberg adjusted):")
add_table_from_df(mt)
add_fig(WD + r"\WGCNA_module_trait_heatmap.png", width=3.6,
        caption="Figure S2. Module-trait relationships.")
hub = pd.read_csv(WD + r"\wgcna_hub_genes.csv")
d.add_paragraph("Top 20 hub genes within the most significant module (turquoise), ranked by "
    "module membership (kME):")
add_table_from_df(hub, max_rows=20)

# ---- S2 KEGG ----
d.add_heading("S2. KEGG pathway enrichment", 1)
k = pd.read_csv(WD + r"\pathway_kegg.csv")
d.add_paragraph(f"Number of KEGG pathways significant at FDR<0.05: {len(k[k.padj<0.05])}. "
    "The top up- and down-regulated pathways are shown.")
add_fig(WD + r"\pathway_kegg_top.png", width=5.6,
        caption="Figure S3. Top KEGG pathways by normalized enrichment score.")
add_table_from_df(k, max_rows=25)

# ---- S3 Reactome ----
d.add_heading("S3. Reactome pathway enrichment", 1)
r = pd.read_csv(WD + r"\pathway_reactome.csv")
d.add_paragraph(f"Number of Reactome pathways significant at FDR<0.05: {len(r[r.padj<0.05])}.")
add_fig(WD + r"\pathway_reactome_top.png", width=5.6,
        caption="Figure S4. Top Reactome pathways by normalized enrichment score.")
add_table_from_df(r, max_rows=25)

d.save(OUT)
print("saved:", OUT)
