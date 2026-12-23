# ============================================================
# 统计升级补丁（最终版，针对审稿人方法学意见）
#  数据结构：固定 landmark 窗口，窗口内无随机删失，非事件者全部在窗口末行政删失
#  1) 二分类 AUC（pROC）：该结构下原方法有效，base / 百分比NLR / 绝对计数NLR 对比
#  2) time-dependent AUC（timeROC）：窗口末点因行政删失 IPCW 权重退化为 0，
#     故在窗口内 w-1 时间点估计，作为敏感性分析
#  3) Fine-Gray 子分布模型（cmprsk::crr）：报告 NLR 的 subdistribution HR
# 运行：Rscript statistical_upgrade.R
# ============================================================
suppressMessages({
  library(data.table); library(survival); library(cmprsk)
  library(timeROC); library(pROC); library(ggplot2)
})
base    <- "D:/MIMIC/mimic-iv-3.1/mimic-iv-3.1"
outdir  <- "D:/MIMIC/EVD_results"
savedir <- "D:/MIMIC/IJMS_revision_20261223/figures"
dir.create(savedir, showWarnings = FALSE, recursive = TRUE)

cohort <- fread(file.path(outdir, "cohort_evd.csv"))
cm     <- readRDS(file.path(outdir, "code_map.rds"))
safe_posix <- function(x){ x <- as.character(x)
  x[!nzchar(trimws(x))] <- NA
  suppressWarnings(as.POSIXct(x)) }

# ---- EVD time0 + 窄口径 VPS（与 EVD_04 一致）----
pic <- fread(file.path(base, "hosp/procedures_icd.csv.gz"))
pic[, chartdate := as.Date(chartdate)]
evd_icd <- pic[icd_code %in% c(cm$evd9, cm$evd10),
               .(evd_icd_date = min(chartdate)), by = .(subject_id, hadm_id)]
vps_n   <- pic[icd_code %in% c("0234", cm$vps10_narrow),
               .(vps_n_date = min(chartdate)), by = .(subject_id, hadm_id)]
cohort <- merge(cohort, evd_icd, by = c("subject_id","hadm_id"), all.x = TRUE)
cohort <- merge(cohort, vps_n,   by = c("subject_id","hadm_id"), all.x = TRUE)
cohort[, evd_start := safe_posix(evd_start)]
cohort[, evd_icd_time := {
  t <- as.POSIXct(rep(NA_real_, .N), origin = "1970-01-01")
  i <- !is.na(evd_icd_date)
  t[i] <- as.POSIXct(paste(evd_icd_date[i], "12:00:00")); t }]
cohort[, evd_time0 := as.POSIXct(fifelse(!is.na(evd_start), evd_start, evd_icd_time),
                                 origin = "1970-01-01")]
cohort[, `:=`(dischtime = safe_posix(dischtime), deathtime = safe_posix(deathtime))]
cohort[, `:=`(vps_day   = as.numeric(vps_n_date - as.Date(evd_time0)),
              death_day = as.numeric(difftime(deathtime, evd_time0, units = "days")),
              disch_day = as.numeric(difftime(dischtime,  evd_time0, units = "days")))]

# ---- 免疫：landmark 前最近一次（百分比 + 绝对计数）----
ile <- fread(file.path(outdir, "immune_labevents.csv"))
ile[, charttime := as.POSIXct(charttime)]
items <- c(neut = 51256, lymph = 51244, mono = 51254,
           aneut = 52075, alymph = 51133)
getlast <- function(it, nm, rs, cut){
  z <- ile[itemid == it & !is.na(valuenum)]
  z <- merge(z, data.table(hadm_id = rs$hadm_id, cut = cut), by = "hadm_id")
  z <- z[charttime <= cut][order(charttime), .(v = valuenum[.N]), by = hadm_id]
  setnames(z, "v", nm); z
}
# timeROC 竞争风险对象取 cause=1 的 AUC（末点为指定时间）
get_auc <- function(r){ as.numeric(r$AUC_1[length(r$AUC_1)]) }

landmarks <- c(3, 7, 10); horizons <- c(7, 14)
auc_list <- list(); hr_list <- list()

for (s in landmarks){
  rs <- cohort[(is.na(vps_day) | vps_day > s) &
               (is.na(death_day) | death_day > s) & disch_day > s]
  cut <- rs$evd_time0 + s * 86400
  imm <- data.table(subject_id = rs$subject_id, hadm_id = rs$hadm_id)
  for (n in names(items)) imm <- merge(imm, getlast(items[[n]], n, rs, cut),
                                      by = "hadm_id", all.x = TRUE)
  imm[, `:=`(NLR = neut / lymph, NLR_abs = aneut / alymph)]
  d <- merge(rs, imm, by = c("subject_id","hadm_id"))

  for (w in horizons){
    dd <- copy(d)
    dd[, event := fifelse(!is.na(vps_day) & vps_day <= s + w, 1L,
                  fifelse(!is.na(death_day) & death_day <= s + w, 2L, 0L))]
    dd[, fu := pmin(fifelse(event == 1, vps_day,
                    fifelse(event == 2, death_day, s + w)) - s, w)]

    cc_pct <- dd[complete.cases(dd[, .(NLR, anchor_age, has_treat)])]
    cc_abs <- dd[complete.cases(dd[, .(NLR_abs, anchor_age, has_treat)])]
    marker <- function(dat, form) predict(coxph(form, data = dat, ties = "efron"), dat)
    mk_base <- marker(cc_pct, Surv(fu, event == 1) ~ anchor_age + has_treat)
    mk_pct  <- marker(cc_pct, Surv(fu, event == 1) ~ anchor_age + has_treat + NLR)
    mk_abs  <- marker(cc_abs, Surv(fu, event == 1) ~ anchor_age + has_treat + NLR_abs)

    # 1) 二分类 AUC（pROC；窗口内无随机删失，方法有效）
    bin_base <- as.numeric(auc(roc(cc_pct$event == 1, mk_base, quiet = TRUE)))
    bin_pct  <- as.numeric(auc(roc(cc_pct$event == 1, mk_pct,  quiet = TRUE)))
    bin_abs  <- as.numeric(auc(roc(cc_abs$event == 1, mk_abs,  quiet = TRUE)))

    # 2) time-dependent AUC 在 w-1（敏感性分析；末点行政删失不适用）
    ta <- w - 1
    r_base <- timeROC(cc_pct$fu, cc_pct$event, mk_base, cause = 1,
                      weighting = "marginal", times = ta, ROC = TRUE, iid = FALSE)
    r_pct  <- timeROC(cc_pct$fu, cc_pct$event, mk_pct,  cause = 1,
                      weighting = "marginal", times = ta, ROC = TRUE, iid = FALSE)
    r_abs  <- timeROC(cc_abs$fu, cc_abs$event, mk_abs,  cause = 1,
                      weighting = "marginal", times = ta, ROC = TRUE, iid = FALSE)

    auc_list[[paste0(s, "_", w)]] <- data.table(
      landmark = s, horizon = w, n_pct = nrow(cc_pct), n_abs = nrow(cc_abs),
      events_pct = sum(cc_pct$event == 1),
      bin_AUC_base = bin_base, bin_AUC_NLRpct = bin_pct, bin_AUC_NLRabs = bin_abs,
      td_time = ta, td_AUC_base = get_auc(r_base),
      td_AUC_NLRpct = get_auc(r_pct), td_AUC_NLRabs = get_auc(r_abs))

    # 3) Fine-Gray 子分布模型（百分比 NLR，主口径）
    cdat <- cc_pct[order(hadm_id)]
    cov <- model.matrix(~ anchor_age + has_treat + NLR, data = cdat)[, -1]
    fgfit <- crr(cdat$fu, cdat$event, cov1 = cov, failcode = 1, cencode = 0)
    sm <- summary(fgfit)$coef
    hr_list[[paste0(s, "_", w)]] <- data.table(
      landmark = s, horizon = w, term = rownames(sm),
      sHR = sm[, "exp(coef)"], se = sm[, "se(coef)"],
      z = sm[, "z"], p = sm[, "p-value"])
  }
}

auc_tab <- rbindlist(auc_list); hr_tab <- rbindlist(hr_list)
cat("\n== 二分类 AUC 与 窗口内 time-dependent AUC（w-1）==\n"); print(auc_tab)
cat("\n== Fine-Gray subdistribution HR（NLR 行）==\n")
print(hr_tab[grepl("NLR", term)])
fwrite(auc_tab, file.path(savedir, "upgrade_auc_summary.csv"))
fwrite(hr_tab,  file.path(savedir, "upgrade_finegray_hr.csv"))

# ---- 图：二分类 AUC 三模型对比 ----
long <- rbind(
  auc_tab[, .(landmark, horizon, model = "Base", AUC = bin_AUC_base)],
  auc_tab[, .(landmark, horizon, model = "NLR (percentage)", AUC = bin_AUC_NLRpct)],
  auc_tab[, .(landmark, horizon, model = "NLR (absolute count)", AUC = bin_AUC_NLRabs)])
long[, setting := paste0("Day ", landmark, " / ", horizon, "d")]
p <- ggplot(long, aes(setting, AUC, colour = model, group = model)) +
  geom_point(size = 2) + geom_line(linewidth = 0.5) +
  geom_hline(yintercept = 0.5, lty = 2, colour = "grey40") +
  scale_colour_manual(values = c("Base" = "#7f8c8d",
                                 "NLR (percentage)" = "#c0392b",
                                 "NLR (absolute count)" = "#2471a3")) +
  coord_cartesian(ylim = c(0.45, 0.9)) +
  labs(x = "Landmark / horizon", y = "AUC", colour = NULL) +
  theme_classic(base_size = 11) +
  theme(axis.text.x = element_text(angle = 35, hjust = 1),
        legend.position = "bottom")
ggsave(file.path(savedir, "Figure_AUC_comparison.pdf"), p, width = 7.2, height = 4.6)
ggsave(file.path(savedir, "Figure_AUC_comparison.png"), p, width = 7.2, height = 4.6, dpi = 300)
cat("\n[完成] 全部统计升级结果与对比图 ->", savedir, "\n")
