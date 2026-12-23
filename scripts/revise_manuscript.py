# -*- coding: utf-8 -*-
"""IJMS 稿件系统性修改：重新定位为探索性研究，修正方法口径/方向矛盾/图6。"""
import docx

PATH = r"D:\MIMIC\IJMS_revision_20261223\IJMS_revised_manuscript.docx"
FIG6 = r"D:\MIMIC\IJMS_revision_20261223\figures\Figure6_hallmark_corrected.png"

d = docx.Document(PATH)


def set_text(p, text):
    """保留首个 run 的格式，整体替换段落文本。"""
    if not p.runs:
        p.add_run(text)
        return
    p.runs[0].text = text
    for r in p.runs[1:]:
        r._element.getparent().remove(r._element)


NEW = {}

NEW[0] = ("Systemic Immune Ratios and Neutrophil-Driven Transcriptomic Inflammation "
          "in Aneurysmal Subarachnoid Hemorrhage: An Exploratory Landmark Analysis of "
          "Shunt Dependence")

NEW[5] = ("Aneurysmal subarachnoid hemorrhage (aSAH) activates a systemic innate immune "
"response whose molecular architecture and bedside predictive value remain incompletely "
"defined. This exploratory study integrated a retrospective clinical cohort with "
"independent transcriptomic profiling. From MIMIC-IV v3.1, 317 adults with aSAH and "
"external ventricular drainage (EVD) were identified using validated procedure codes; "
"ventriculoperitoneal shunting (VPS; n=89, 28.1%) was defined by a narrow peritoneal-cavity "
"definition, with in-hospital death treated as a competing event. Landmark analyses at "
"post-EVD days 3, 7, and 10 over 7- and 14-day horizons compared a base model (age, "
"aneurysm treatment) with an immune model adding neutrophil- and monocyte-to-lymphocyte "
"ratios (NLR, MLR) derived from differential-count percentages, using AUC with DeLong "
"tests, Brier scores, calibration, bootstrap confidence intervals, decision-curve "
"analysis, and multiple imputation. The independent peripheral-blood dataset GSE36791 was "
"analyzed with limma and gene-set enrichment as mechanistic context. The immune model "
"showed higher point estimates of AUC at all six settings (e.g., day 3/7-day 0.822 vs "
"0.639), but no DeLong comparison was significant (smallest p=0.071), complete-case "
"samples were small (n=94\u2013111), no pooled NLR or MLR coefficient was significant, and "
"net benefit was limited. Estimated hazard directions were inconsistent and partly "
"opposite to the a priori hypothesis, with lower rather than higher NLR strata showing "
"greater cumulative shunt incidence. GSE36791 showed neutrophil enrichment (FDR=0.0019), "
"lymphocyte depletion, and TNF\u2013NF\u03baB, IL6\u2013JAK\u2013STAT3, and complement activation. "
"Transcriptomic evidence supports a neutrophil-driven inflammatory background that lends "
"biological plausibility to a weak, statistically uncertain bedside signal; it does not "
"establish prediction of shunting, and the findings should be treated as hypothesis-generating.")

NEW[11] = ("We therefore designed an exploratory, methodologically disciplined retrospective "
"cohort study with three aims: first, to construct an aSAH-EVD cohort using only validated "
"procedure codes and a narrow shunt definition; second, to evaluate whether NLR and MLR add "
"incremental discrimination, calibration, and net benefit for subsequent shunting within a "
"landmark competing-risk framework, with internal validation and multiple imputation; and "
"third, to characterize the systemic inflammatory background using an independent "
"peripheral-blood transcriptomic dataset, explicitly without treating it as an external "
"validation of shunt outcomes. We did not presuppose a prognostic effect; given the "
"anticipated missingness and limited number of events, effect direction, uncertainty, and "
"clinical utility were emphasized over isolated significance tests.")

NEW[16] = ("Values are n (%) unless otherwise indicated; continuous variables are mean (SD) "
"or median [IQR]. At the full-cohort level, 94.3% of subjects had at least one "
"differential-count measurement, whereas at the landmark time points only 32.6\u201348.1% had a "
"complete, contemporaneous neutrophil\u2013lymphocyte\u2013monocyte set available before the "
"landmark; NLR and MLR were therefore unavailable for 51.9\u201367.4% of each landmark risk set.")

NEW[18] = ("Complete-case immune samples were small, ranging from 94 to 111 across "
"landmarks, corresponding to 32.6\u201348.1% of the underlying risk sets (n=288, 260, and 231 "
"at days 3, 7, and 10). Within the short windows the number of shunt events was small "
"(19\u201355 across the full risk sets, and fewer within complete cases), yielding low "
"events-per-variable. The immune model produced higher point estimates of AUC than the base "
"model at all six landmark\u2013horizon combinations, with the largest separation at the day "
"3/7-day setting (0.822 vs 0.639). However, every DeLong comparison was non-significant "
"(p values 0.071\u20130.806), and lower-coverage absolute-count models, including the systemic "
"immune-inflammation index, were unstable and were not used for primary conclusions. The "
"higher AUC estimates should therefore be read as imprecise, in-sample rankings rather than "
"validated discrimination.")

NEW[23] = ("Decision-curve analysis showed a small net benefit of the immune model over the "
"base model only within a narrow low-to-moderate threshold range, with no benefit at higher "
"thresholds and substantial overlap of the curves. After multiple imputation, the immune "
"model retained higher discrimination than the base model across all six combinations "
"(immune above base in essentially all imputed datasets), indicating that the direction of "
"incremental discrimination is not an artifact of complete-case selection. Nevertheless, no "
"individual pooled NLR or MLR coefficient reached significance, and short-horizon degrees of "
"freedom were very low. Under the missing-at-random assumption, these results support a "
"consistent direction of incremental discrimination in AUC rather than an independent "
"prognostic effect. The pooled coefficients did not show a coherent direction: most NLR "
"estimates were negative (higher NLR associated with lower, not higher, shunt hazard), so "
"the AUC differences cannot be interpreted as a clinically meaningful inflammatory "
"dose\u2013response.")

NEW[27] = ("In a carefully reconstructed aSAH-EVD cohort, adding NLR and MLR to a simple "
"clinical model produced higher point estimates of short-horizon discrimination at every "
"landmark, and this directional pattern survived bootstrap and multiple-imputation "
"scrutiny. The apparent improvement was, however, modest and statistically uncertain: it "
"never reached significance on DeLong testing, was informative only within a narrow "
"low-probability range, offered limited clinical utility, and arose from small complete-case "
"samples with heavy missingness. The estimated hazard directions were inconsistent and "
"partly opposite to the hypothesis. An independent transcriptomic dataset displayed a "
"neutrophil-driven, lymphocyte-depleted inflammatory state with activated innate immune "
"pathways, providing biological plausibility for the existence of an NLR-related "
"inflammatory pattern but no ability to predict shunting.")

NEW[29] = ("The concordance across discrimination, calibration, imputation, and transcriptomic "
"composition is more informative than any single p value: a directionally consistent "
"neutrophil/lymphocyte imbalance appears to carry weak incremental information about early "
"shunt dependence, although the evidence is insufficient to establish a prognostic effect. "
"This broadly aligns with prior work exploring inflammatory markers after aSAH [2,3]. Three "
"observations argue firmly against treating NLR or MLR as independent risk factors or "
"management triggers. First, no DeLong comparison or pooled coefficient was significant, "
"Brier skills were small, and cutpoints were unstable. Second, the direction of association "
"was not biologically coherent: most cause-specific NLR coefficients were negative and the "
"competing-risk cumulative incidence was higher in the low-NLR stratum (Figure 3), opposite "
"to the prespecified direction. Because patients with the most extreme systemic inflammation "
"more often die before they can be shunted, this pattern is most plausibly explained by "
"illness-severity confounding and the competing-event structure rather than by a protective "
"or causal effect. Third, the counterintuitive cumulative-incidence findings and "
"direction-dependent hazard estimates indicate that under competing risks the relationship "
"is not simple and may be confounded by indication for prolonged drainage. Our negative MLR "
"finding diverges from a smaller single-center study in which the absolute monocyte count on "
"admission predicted shunt-dependent hydrocephalus [9]; the difference in construct (a "
"percentage ratio rather than an absolute count), the competing-risk design, and differing "
"patient mix may explain this discrepancy.")

NEW[35] = ("The study has several limitations. First, its retrospective single-database "
"design is subject to coding and documentation errors despite validated definitions, and "
"residual confounding by illness severity and indication cannot be excluded. Second, immune "
"measurements were missing for the majority of landmark patients (51.9\u201367.4%); multiple "
"imputation assumes data are missing at random, an assumption that cannot be verified, and "
"complete-case samples were small. Third, limited events and separation produced imprecise, "
"sometimes non-convergent estimates, wide bootstrap intervals, and unstable cutpoints, so no "
"causal or threshold conclusions are warranted. Fourth, important predictors such as imaging "
"grade, intraventricular hemorrhage volume, vasospasm, drainage volume, and weaning "
"protocols were not available. Fifth, no dataset with a shunt outcome was available for true "
"external validation; the transcriptomic dataset addresses mechanism only, and "
"generalizability to non-United States and pediatric settings is uncertain. Sixth, the "
"primary NLR and MLR were computed from differential-count percentages rather than absolute "
"cell counts; because leukocyte percentages sum to a fixed whole and are not independent, "
"these ratio constructs approximate but are not identical to the conventional absolute-count "
"NLR, which limits direct comparison with the published NLR literature. Finally, the AUC was "
"computed on fixed landmark risk sets with a static ROC approach rather than time-dependent "
"ROC methodology, and the small number of events precluded stable multivariable estimation.")

NEW[44] = ("Differential cell counts were extracted from laboratory events. At the full-cohort "
"level, neutrophil, lymphocyte, and monocyte percentages (itemids 51256, 51244, 51254) were "
"each recorded for 94.3% of subjects at least once, whereas absolute neutrophil and "
"lymphocyte counts (itemids 52075, 51133) and platelets (51265) had lower or comparable "
"coverage (67.1\u201399.4%). At each landmark, the most recent measurement on or before that "
"time was retained; because a complete contemporaneous neutrophil\u2013lymphocyte\u2013monocyte set "
"was required, landmark-level availability fell to 32.6\u201348.1%. The primary NLR was defined "
"as the neutrophil percentage divided by the lymphocyte percentage and MLR as the monocyte "
"percentage divided by the lymphocyte percentage; these are differential-percentage ratios "
"and are not identical to ratios of absolute cell counts. Ratios based on absolute counts "
"(including the systemic immune-inflammation index) were treated as secondary because of "
"lower coverage. The number and proportion of missing immune values were recorded at every "
"landmark.")

NEW[48] = ("Two cause-specific Cox proportional hazards models for the shunt event, treating "
"death as a competing event rather than a censoring observation, were fitted within each "
"risk set: a base model containing age and aneurysm treatment, and an immune model adding "
"NLR and MLR. Firth penalized Cox regression was used where separation was encountered. For "
"descriptive competing-risk incidence, non-parametric cumulative incidence functions were "
"estimated with death as the competing event; cause-specific Cox models were used for "
"covariate effects and Fine\u2013Gray-type subdistribution estimates for incidence display, as "
"the two answer different questions and are not interchanged. Discrimination was summarized "
"by ROC AUC computed on each fixed landmark risk set from the models' linear predictors, with "
"base versus immune models compared by DeLong tests; this is a static, within-risk-set AUC "
"rather than a time-dependent AUC and is reported with that limitation. Calibration used "
"Brier scores against null and base reference models and calibration curves, with prediction "
"skill summarized. Internal validation used 200 bootstrap resamples to derive AUC confidence "
"intervals. Decision-curve analysis computed net benefit across threshold probabilities "
"relative to treat-all and treat-none strategies. Because immune data were missing for the "
"majority of landmark patients, multiple imputation by predictive mean matching (m=20), "
"incorporating the outcome and follow-up, was used to re-estimate discrimination and to pool "
"Cox coefficients under Rubin's rules.")

NEW[54] = ("Within a validated landmark competing-risk framework, NLR and MLR yielded higher "
"but statistically uncertain point estimates of short-horizon discrimination for shunt "
"dependence after aSAH, with limited calibration and net benefit, no significant pooled "
"coefficients, and effect directions that were inconsistent and partly opposite to the "
"hypothesis; no independent prognostic effect is established. Transcriptomic data corroborate "
"a neutrophil-driven systemic inflammatory background that offers biological plausibility but "
"does not predict shunting. These are exploratory, hypothesis-generating findings that "
"require confirmation in larger prospective cohorts with complete serial measurements, "
"absolute-count immune indices, time-dependent validation, and an external shunt endpoint.")

NEW[60] = ("Data Availability Statement: MIMIC-IV is available through PhysioNet "
"(https://physionet.org/content/mimiciv/) subject to credentialing. GSE36791 is available "
"through the Gene Expression Omnibus. The full analysis code will be deposited in a public "
"GitHub repository at the time of publication and is available from the corresponding author "
"upon reasonable request.")

NEW[79] = ("Figure 3. Competing-risk cumulative incidence of shunt by NLR strata at the "
"day-7 landmark (cutoff 9.93), with death as the competing event. The low-NLR stratum shows "
"higher cumulative shunt incidence than the high-NLR stratum, illustrating the inconsistent, "
"hypothesis-opposite stratification.")

NEW[85] = ("Figure 6. GSE36791 Hallmark pathway enrichment. All pathways significant at "
"FDR<0.05 are shown, ordered by normalized enrichment score (SAH vs control), with positive "
"(up-regulated) and negative (down-regulated) directions displayed; inflammatory pathways "
"including TNF\u2013NF\u03baB, IL6\u2013JAK\u2013STAT3, inflammatory response, complement, and coagulation "
"are highlighted.")

for idx, txt in NEW.items():
    set_text(d.paragraphs[idx], txt)

# ---- 替换 Figure 6 图片（第 6 个 inline shape，对应最后一张图）----
shapes = d.inline_shapes
target = shapes[5]
blip = target._inline.graphic.graphicData.pic.blipFill.blip
rid = blip.embed
img_part = d.part.related_parts[rid]
with open(FIG6, "rb") as f:
    img_part._blob = f.read()
print("替换图片 rId:", rid)

d.save(PATH)
print("已保存:", PATH)
print("修改段落数:", len(NEW))
