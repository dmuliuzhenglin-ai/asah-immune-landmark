# -*- coding: utf-8 -*-
"""修正 [35] limitations 与 [48] methods 中关于 AUC 的方法学表述。"""
import docx
PATH = r"D:\MIMIC\IJMS_revision_20261223\IJMS_revised_manuscript.docx"
d = docx.Document(PATH)


def set_text(p, text):
    if not p.runs:
        p.add_run(text); return
    p.runs[0].text = text
    for r in p.runs[1:]:
        r._element.getparent().remove(r._element)


# [48] Statistical Models：AUC 方法表述
new48 = ("Two cause-specific Cox proportional hazards models for the shunt event, treating "
"death as a competing event rather than a censoring observation, were fitted within each "
"risk set: a base model containing age and aneurysm treatment, and an immune model adding "
"NLR and MLR. Firth penalized Cox regression was used where separation was encountered. For "
"descriptive competing-risk incidence, non-parametric cumulative incidence functions were "
"estimated with death as the competing event; cause-specific Cox models were used for "
"covariate effects and Fine\u2013Gray-type subdistribution estimates for incidence display, as "
"the two answer different questions and are not interchanged. Discrimination was summarized "
"by binary ROC AUC computed on each fixed landmark risk set from the models' linear "
"predictors, with base versus immune models compared by DeLong tests. Because no subject is "
"randomly censored within a window and every non-event subject is observed through the "
"window end, this within-risk-set binary AUC is a valid discrimination measure; a "
"time-dependent ROC is not estimable at the window end because administrative censoring "
"drives the inverse-probability weights to zero, and it is provided at an earlier "
"within-window time only as a sensitivity analysis. Calibration used Brier scores against "
"null and base reference models and calibration curves, with prediction skill summarized. "
"Internal validation used 200 bootstrap resamples to derive AUC confidence intervals. "
"Decision-curve analysis computed net benefit across threshold probabilities relative to "
"treat-all and treat-none strategies. Because immune data were missing for the majority of "
"landmark patients, multiple imputation by predictive mean matching (m=20), incorporating "
"the outcome and follow-up, was used to re-estimate discrimination and to pool Cox "
"coefficients under Rubin's rules.")

# [35] Limitations：最后一条 AUC 表述
new35 = ("The study has several limitations. First, its retrospective single-database design "
"is subject to coding and documentation errors despite validated definitions, and residual "
"confounding by illness severity and indication cannot be excluded. Second, immune "
"measurements were missing for the majority of landmark patients (51.9\u201367.4%); multiple "
"imputation assumes data are missing at random, an assumption that cannot be verified, and "
"complete-case samples were small. Third, limited events and separation produced imprecise, "
"sometimes non-convergent estimates, wide bootstrap intervals, and unstable cutpoints, so "
"no causal or threshold conclusions are warranted. Fourth, important predictors such as "
"imaging grade, intraventricular hemorrhage volume, vasospasm, drainage volume, and weaning "
"protocols were not available. Fifth, no dataset with a shunt outcome was available for true "
"external validation; the transcriptomic dataset addresses mechanism only, and "
"generalizability to non-United States and pediatric settings is uncertain. Sixth, the "
"primary NLR and MLR were computed from differential-count percentages rather than absolute "
"cell counts; because leukocyte percentages sum to a fixed whole and are not independent, "
"these ratio constructs approximate but are not identical to the conventional absolute-count "
"NLR, which limits direct comparison with the published NLR literature. Finally, because "
"every non-event subject is followed completely to the window end with no within-window "
"random censoring, the binary within-risk-set AUC is a valid discrimination measure, though "
"it does not distinguish earlier from later events; a time-dependent ROC cannot be evaluated "
"at the window end (the inverse-probability weights collapse to zero) and is reported only "
"at an earlier within-window time. The small number of events, as few as five, in any case "
"precluded stable multivariable estimation.")

set_text(d.paragraphs[48], new48)
set_text(d.paragraphs[35], new35)
d.save(PATH)
print("已修正 [35] 与 [48] AUC 方法学表述")
