# -*- coding: utf-8 -*-
"""把 WGCNA 与 KEGG/Reactome 写入方法 4.6 与正文 2.7。"""
import docx

PATH = r"D:\MIMIC\IJMS_revision_20261223\IJMS_revised_manuscript.docx"
d = docx.Document(PATH)

def replace_in_paragraph(p, old, new):
    if old not in p.text:
        return False
    for r in p.runs:
        if old in r.text:
            r.text = r.text.replace(old, new); return True
    full = p.text.replace(old, new)
    for r in list(p.runs):
        r.text = ""
    p.runs[0].text = full
    return True

# 1) 方法 4.6 追加
method_add = (" Beyond single-gene and Hallmark analyses, weighted gene co-expression network "
    "analysis (WGCNA) was applied to the 5,000 most variable genes using a signed network to "
    "identify co-expression modules and relate module eigengenes to the SAH phenotype, and "
    "gene-set enrichment was extended to the KEGG and Reactome collections for independent "
    "pathway-level confirmation.")
m1 = False
for p in d.paragraphs:
    if p.text.strip().startswith("GSE36791 contains peripheral-blood profiles"):
        p.add_run(method_add); m1 = True; break
print("方法4.6追加:", m1)

# 2) 正文 2.7 在总结句前插入新发现
old_sum = ("Because this dataset lacks shunt outcomes, these findings explain the systemic "
    "inflammatory background of aSAH but cannot identify who will be shunted.")
new_block = ("Co-expression network analysis identified 13 modules; three remained associated with "
    "SAH after false-discovery correction, including a large negatively correlated module (1,680 "
    "genes, r=\u22120.55, p=4.7\u00d710\u207b\u2076) enriched for ribosomal and translation genes "
    "(hub genes RPL19, SAE1, IMP3) and a positively correlated module (1,319 genes, r=0.51, "
    "p=2.3\u00d710\u207b\u2075). Independent enrichment against KEGG and Reactome confirmed the "
    "same architecture: neutrophil degranulation (Reactome NES 2.75), Toll-like and NOD-like "
    "receptor signaling, complement\u2013coagulation, leukocyte transendothelial migration, and "
    "chemokine pathways were up-regulated, whereas ribosomal, translation, and "
    "oxidative-phosphorylation pathways were down-regulated, the suppression of protein synthesis "
    "matching the lymphocyte depletion. ") + old_sum
m2 = False
for p in d.paragraphs:
    if replace_in_paragraph(p, old_sum, new_block):
        m2 = True; break
print("正文2.7更新:", m2)

d.save(PATH)
print("已保存")
