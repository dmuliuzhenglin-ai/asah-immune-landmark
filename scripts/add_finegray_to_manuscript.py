# -*- coding: utf-8 -*-
"""把 Fine-Gray 竞争风险敏感性分析正式写入稿件：方法措辞 + 新增结果小节 + 重编号。"""
import docx

PATH = r"D:\MIMIC\IJMS_revision_20261223\IJMS_revised_manuscript.docx"
d = docx.Document(PATH)

# 1) 方法段：把 Fine-Gray 明确为预设敏感性分析
old_method = ("cause-specific Cox models were used for covariate effects and Fine–Gray-type "
              "subdistribution estimates for incidence display, as the two answer different "
              "questions and are not interchanged.")
new_method = ("cause-specific Cox models were used for covariate effects and Fine–Gray "
              "subdistribution models for the incidence-scale interpretation, as the two answer "
              "different questions and are not interchanged; the Fine–Gray subdistribution hazard "
              "ratio for each immune ratio was additionally computed as a prespecified "
              "competing-risk sensitivity analysis.")
done_method = False
for p in d.paragraphs:
    if old_method in p.text:
        for r in p.runs:
            if old_method in r.text:
                r.text = r.text.replace(old_method, new_method)
                done_method = True
        if not done_method:  # 跨 run 时回退：整段重写
            full = p.text.replace(old_method, new_method)
            for r in list(p.runs):
                r.text = ""
            p.runs[0].text = full
            done_method = True
print("方法段更新:", done_method)

# 2) 定位原 2.5 转录组标题，在其前插入新小节
anchor = None
for p in d.paragraphs:
    if p.text.strip().startswith("2.5. Transcriptomic Inflammatory Context"):
        anchor = p
        break
assert anchor is not None, "未找到原 2.5 标题"
heading_style = anchor.style.name
body_style = "Normal"

heading_text = "2.5. Competing-Risk Subdistribution Sensitivity Analysis"
body_text = ("As a competing-risk sensitivity analysis, Fine–Gray subdistribution hazards models "
             "for shunt, with in-hospital death as the competing event, returned subdistribution "
             "hazard ratios for the percentage-based NLR close to one in every setting: 0.922 "
             "(p=0.28) and 0.980 (p=0.55) at the day-3 landmark over 7- and 14-day horizons; "
             "0.939 (p=0.18) and 0.967 (p=0.29) at day 7; and 0.988 (p=0.72) and 1.012 (p=0.13) "
             "at day 10. None reached significance, and five of six estimates were below one, "
             "mirroring the reversed cumulative-incidence pattern and confirming under the "
             "subdistribution parameterization that NLR adds no independent prognostic "
             "information for shunt incidence.")

new_heading = anchor.insert_paragraph_before(heading_text, style=heading_style)
anchor.insert_paragraph_before(body_text, style=body_style)

# 3) 原 2.5 标题重编号为 2.6
for r in anchor.runs:
    if "2.5." in r.text:
        r.text = r.text.replace("2.5. Transcriptomic", "2.6. Transcriptomic")
if anchor.text.strip().startswith("2.5."):  # 跨 run 回退
    for r in list(anchor.runs):
        r.text = ""
    anchor.runs[0].text = "2.6. Transcriptomic Inflammatory Context"

d.save(PATH)
print("已保存，新标题样式:", heading_style)
