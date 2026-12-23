# -*- coding: utf-8 -*-
import docx
d = docx.Document(r"D:\MIMIC\IJMS_revision_20261223\IJMS_revised_manuscript.docx")
for i, p in enumerate(d.paragraphs):
    t = p.text.strip()
    print(f"[{i}] style={p.style.name!r} len={len(p.text)} :: {t[:70]!r}")
print("TABLES:", len(d.tables))
