# -*- coding: utf-8 -*-
"""把五项稳健性加固写入稿件：方法追加 + 新增结果 2.6 小节 + 重编号 + 局限性更新。"""
import docx

PATH = r"D:\MIMIC\IJMS_revision_20261223\IJMS_revised_manuscript.docx"
d = docx.Document(PATH)

def replace_in_paragraph(p, old, new):
    if old not in p.text:
        return False
    for r in p.runs:
        if old in r.text:
            r.text = r.text.replace(old, new)
            return True
    full = p.text.replace(old, new)  # 跨 run 回退
    for r in list(p.runs):
        r.text = ""
    p.runs[0].text = full
    return True

# 1) 方法段末尾追加稳健性方法
method_add = (" Proportional-hazards assumptions were checked with scaled Schoenfeld residuals "
    "(cox.zph). Nonlinearity in the NLR–shunt relationship was examined using three-knot "
    "restricted cubic splines. To address the multiplicity of six correlated landmark–horizon "
    "settings, DeLong and Fine–Gray p values were also adjusted by the Benjamini–Hochberg "
    "false-discovery rate. The NLR threshold used for descriptive stratification was selected "
    "within-sample by the Youden index and is treated as exploratory rather than a clinical "
    "cutpoint; a prespecified median split that does not optimize on the outcome was used as a "
    "confirmatory sensitivity analysis. Minimum detectable per-1-SD hazard ratios were derived "
    "from the Schoenfeld event-based formula at 80% and 90% power.")
method_done = False
for p in d.paragraphs:
    if p.text.strip().startswith("Two cause-specific Cox proportional hazards models"):
        p.add_run(method_add); method_done = True; break
print("方法追加:", method_done)

# 2) 在原 2.6 转录组标题前插入新小节
anchor = None
for p in d.paragraphs:
    if p.text.strip().startswith("2.6. Transcriptomic Inflammatory Context"):
        anchor = p; break
assert anchor is not None
hstyle = anchor.style.name
new_heading = "2.6. Robustness and Sensitivity Analyses"
new_body = ("Proportional-hazards assumptions held in every setting (global cox.zph p=0.20–0.99). "
    "Restricted cubic splines showed no significant nonlinear NLR component in the five "
    "estimable settings (p=0.51–0.99), arguing against a threshold or U-shaped relationship that "
    "a linear model could miss. Under a prespecified median split, the high-NLR group had a lower "
    "shunt rate than the low-NLR group in all six settings (e.g., day-7/14-day: 0.185 vs 0.245), "
    "confirming that the reversed direction is not an artifact of the Youden-optimized threshold. "
    "Benjamini–Hochberg adjustment left all comparisons non-significant (DeLong adjusted "
    "p=0.34–0.81; Fine–Gray adjusted p=0.44–0.72). Minimum detectable effect sizes indicate that "
    "the available events could exclude per-1-SD hazard ratios of approximately 1.79–2.88 at 80% "
    "power; the observed estimates, all near one and directionally inconsistent, exclude large "
    "harmful effects but cannot rule out modest effects, which would require larger samples.")
anchor.insert_paragraph_before(new_heading, style=hstyle)
anchor.insert_paragraph_before(new_body, style="Normal")

# 3) 原 2.6 重编号为 2.7
ok_renum = replace_in_paragraph(anchor, "2.6. Transcriptomic", "2.7. Transcriptomic")
print("转录组重编号:", ok_renum)

# 4) 局限性第三条：融入 MDE 量化与切点方法学
old_lim = ("Third, limited events and separation produced imprecise, sometimes non-convergent "
    "estimates, wide bootstrap intervals, and unstable cutpoints, so no causal or threshold "
    "conclusions are warranted.")
new_lim = ("Third, limited events and separation produced imprecise, sometimes non-convergent "
    "estimates, wide bootstrap intervals, and unstable cutpoints, so no causal or threshold "
    "conclusions are warranted; minimum detectable effect analysis shows that only per-1-SD "
    "hazard ratios of approximately 1.8–2.9 could be excluded at 80% power, so modest "
    "associations cannot be ruled out. The descriptive NLR threshold was selected within-sample "
    "(Youden) and is not a validated clinical cutpoint; a prespecified median split reproduced "
    "the same reversed direction, but an externally validated threshold remains to be established.")
lim_done = False
for p in d.paragraphs:
    if replace_in_paragraph(p, old_lim, new_lim):
        lim_done = True; break
print("局限性更新:", lim_done)

d.save(PATH)
print("已保存")
